use rustc_hash::FxHashMap;
use smol_str::{SmolStr, format_smolstr};

use super::{INLINE_FUEL, INLINE_SIZE, Simplifier};
use crate::foreign::Foreign;
use crate::monomorphic::traversal::{
    collect_binders, for_each_binder_mut, for_each_child, for_each_child_mut,
    free_local_references, free_locals, mentions_local,
};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Local, LocalId,
};
use crate::monotype::MonotypeId;
use crate::naming::capitalise;
use crate::purity::{is_trivial, is_within_size, size};

const SPECIALIZATIONS_PER_FUNCTION: usize = 8;
const SPECIALIZED_SIZE: usize = 800;

#[derive(Default)]
pub(super) struct ArgumentSpecializations {
    made: FxHashMap<Specialization, (FunctionId, MonotypeId)>,
    counts: FxHashMap<FunctionId, usize>,
    originals: FxHashMap<FunctionId, FunctionId>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct Specialization {
    callee: FunctionId,
    arguments: Vec<Option<Expression>>,
}

enum KnownFunction {
    Defined,
    Built,
    Moved,
}

struct ParameterUses {
    occurs: bool,
    only_called: bool,
    passed_on_unchanged: bool,
    occurrences: usize,
}

impl Simplifier<'_> {
    pub(super) fn specialized_call(
        &mut self,
        callee: FunctionId,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        if self.keeps_calls(callee) {
            return Err(arguments);
        }
        let Some(templates) = self.known_arguments(callee, &arguments) else {
            return Err(arguments);
        };
        let specialization = Specialization { callee, arguments: templates };
        let Some((copy, copy_monotype)) = self.specialization(&specialization, &arguments) else {
            return Err(arguments);
        };
        let mut given = vec![];
        for (index, argument) in arguments.into_iter().enumerate() {
            match specialization.arguments.get(index) {
                Some(Some(_)) => given.extend(free_local_references(&argument)),
                _ => given.push(argument),
            }
        }
        let function = Expression::new(ExpressionKind::Function(copy), copy_monotype);
        if given.is_empty() {
            return Ok(function);
        }
        let kind = ExpressionKind::Apply { function: Box::new(function), arguments: given };
        Ok(Expression::new(kind, monotype))
    }

    fn known_arguments(
        &self,
        callee: FunctionId,
        arguments: &[Expression],
    ) -> Option<Vec<Option<Expression>>> {
        if callee == self.entry {
            return None;
        }
        let function = self.functions.get(callee)?;
        if !is_within_size(&function.body, SPECIALIZED_SIZE) {
            return None;
        }
        let called_function = Callee::Function(callee);
        let parameters = function.parameters.iter().zip(arguments).enumerate();
        let templates = parameters.map(|(index, (parameter, argument))| {
            let same_type =
                self.monotypes.same_without_causes(argument.monotype, parameter.monotype);
            if same_type && self.is_record_of_known_functions(argument) {
                let uses = parameter_uses(&function.body, called_function, index, parameter.id);
                return (uses.occurs && uses.passed_on_unchanged)
                    .then(|| template(argument, parameter.monotype));
            }
            let typed = self.monotypes.function_parts(parameter.monotype).is_some() && same_type;
            let known = typed.then(|| self.known_function(argument)).flatten()?;
            let uses = parameter_uses(&function.body, called_function, index, parameter.id);
            let used = match known {
                KnownFunction::Defined => uses.occurs,
                KnownFunction::Built => uses.occurs && uses.only_called,
                KnownFunction::Moved => uses.occurs && uses.only_called && uses.occurrences == 1,
            };
            (used && uses.passed_on_unchanged).then(|| template(argument, parameter.monotype))
        });
        let mut templates: Vec<Option<Expression>> = templates.collect();
        templates.resize(function.parameters.len(), None);
        let kept = function.parameters.len() - templates.iter().flatten().count();
        let passed: usize = templates
            .iter()
            .zip(arguments)
            .filter(|(template, _)| template.is_some())
            .map(|(_, argument)| free_locals(argument).len())
            .sum();
        let specializes = templates.iter().any(Option::is_some) && kept + passed > 0;
        specializes.then_some(templates)
    }

    fn is_record_of_known_functions(&self, argument: &Expression) -> bool {
        let record = match &argument.kind {
            ExpressionKind::Coerce(inner) => inner,
            _ => argument,
        };
        let ExpressionKind::Record(fields) = &record.kind else { return false };
        let known_function = |value: &Expression| {
            self.monotypes.function_parts(value.monotype).is_some()
                && matches!(self.known_function(value), Some(KnownFunction::Defined))
        };
        fields.iter().all(|(_, value)| is_trivial(value))
            && fields.iter().any(|(_, value)| known_function(value))
    }

    fn known_function(&self, argument: &Expression) -> Option<KnownFunction> {
        let takes_more = |id: FunctionId, given: usize| {
            self.functions.get(id).is_some_and(|function| function.parameters.len() > given)
        };
        match &argument.kind {
            ExpressionKind::Function(id) => takes_more(*id, 0).then_some(KnownFunction::Defined),
            ExpressionKind::Apply { function, arguments } => {
                let ExpressionKind::Function(id) = function.kind else { return None };
                let takes_more_arguments = takes_more(id, arguments.len());
                let built = takes_more_arguments && arguments.iter().all(is_constant_or_local);
                built.then_some(KnownFunction::Built)
            }
            ExpressionKind::Lambda { .. } if is_within_size(argument, INLINE_SIZE) => {
                Some(KnownFunction::Built)
            }
            ExpressionKind::Lambda { .. } => {
                is_within_size(argument, SPECIALIZED_SIZE).then_some(KnownFunction::Moved)
            }
            _ => None,
        }
    }

    fn specialization(
        &mut self,
        specialization: &Specialization,
        arguments: &[Expression],
    ) -> Option<(FunctionId, MonotypeId)> {
        let callee = specialization.callee;
        // A copy already made, or a callee out of copies, is what one thread would find; making a
        // copy waits for every earlier piece of work that could make it first.
        let mut waited = false;
        let original = loop {
            let original = {
                let mut remembered = self.remembered();
                let specializations = &mut remembered.argument_specializations;
                if let Some(&made) = specializations.made.get(specialization) {
                    if waited || self.whole.copy_settled(made.0, self.work) {
                        return Some(made);
                    }
                    None
                } else {
                    let original =
                        specializations.originals.get(&callee).copied().unwrap_or(callee);
                    let count = specializations.counts.entry(original).or_default();
                    if *count >= self.specializations_per_function() {
                        return None;
                    }
                    waited.then(|| {
                        *count += 1;
                        original
                    })
                }
            };
            match original {
                Some(original) => break original,
                None => {
                    self.turns.await_turn(callee);
                    waited = true;
                }
            }
        };
        let function = self.specialized_copy(specialization, arguments);
        let monotype = self.function_monotype(&function.parameters, function.result);
        let copy = self.make_copy(callee, size(&function.body), self.functions.recursive(callee));
        {
            let mut remembered = self.remembered();
            let specializations = &mut remembered.argument_specializations;
            specializations.made.insert(specialization.clone(), (copy, monotype));
            specializations.originals.insert(copy, original);
        }
        let function = self.simplified_copy(function);
        self.finish_copy(copy, function);
        Some((copy, monotype))
    }

    fn specialized_copy(
        &mut self,
        specialization: &Specialization,
        arguments: &[Expression],
    ) -> Function {
        let callee = self
            .functions
            .get(specialization.callee)
            .cloned()
            .expect("invariant violated: a specialized function is known");
        let mut renaming = FxHashMap::default();
        let parameters: Vec<Local> = callee
            .parameters
            .iter()
            .map(|parameter| self.rename_binder(parameter, &mut renaming))
            .collect();
        let mut body = callee.body;
        self.rename(&mut body, &mut renaming);
        let mut kept = vec![];
        let mut names = String::new();
        for (index, parameter) in parameters.into_iter().enumerate() {
            let known = specialization.arguments.get(index).is_some_and(Option::is_some);
            let (true, Some(argument)) = (known, arguments.get(index)) else {
                kept.push(parameter);
                continue;
            };
            let mut passed = FxHashMap::default();
            for free in free_local_references(argument) {
                let ExpressionKind::Local(id) = free.kind else { continue };
                let name = self.monotypes.value_name(free.monotype);
                let template = Local { id: LocalId(0), name, monotype: free.monotype };
                let extra = self.fresh(&template);
                passed.insert(id, extra.id);
                kept.push(extra);
            }
            let mut value = argument.clone();
            self.rename(&mut value, &mut passed);
            names.push_str(&capitalise(&self.argument_name(argument, &parameter)));
            self.substitute_copies(&mut body, parameter.id, &value);
        }
        let name = format_smolstr!("{}{names}", callee.name);
        let parent = callee.name.clone();
        let spelling = FunctionSpelling::Lifted { parent, local: names.into() };
        let made = self.made();
        self.whole.spell(name.clone(), spelling, made);
        Function {
            name,
            origin: callee.origin,
            parameters: kept,
            result: callee.result,
            body,
            position: callee.position,
            on_first_use: false,
        }
    }

    fn substitute_copies(
        &mut self,
        expression: &mut Expression,
        parameter: LocalId,
        value: &Expression,
    ) {
        if let ExpressionKind::Local(id) = expression.kind
            && id == parameter
        {
            let mut copy = value.clone();
            self.rename(&mut copy, &mut FxHashMap::default());
            *expression = copy;
            return;
        }
        for_each_child_mut(expression, &mut |child| {
            self.substitute_copies(child, parameter, value)
        });
    }

    pub(super) fn simplified_copy(&mut self, mut function: Function) -> Function {
        let fuel = std::mem::replace(&mut self.fuel, INLINE_FUEL);
        let names = std::mem::take(&mut self.names);
        let apart = std::mem::replace(&mut self.names_apart, true);
        function.body = self.expression(function.body);
        function = self.absorb_lambdas(function);
        self.adopt_names(&mut function);
        self.names = names;
        self.names_apart = apart;
        self.fuel = fuel;
        function
    }

    fn argument_name(&self, argument: &Expression, parameter: &Local) -> SmolStr {
        let applied = match &argument.kind {
            ExpressionKind::Apply { function, .. } => &function.kind,
            kind => kind,
        };
        let ExpressionKind::Function(id) = applied else { return parameter.name.clone() };
        let name = &self
            .functions
            .get(*id)
            .expect("invariant violated: a known argument's function is known")
            .name;
        match self.whole.spelling(name) {
            Some(FunctionSpelling::Specialized { name, .. }) => name,
            Some(FunctionSpelling::Lifted { local, .. }) => local,
            _ => name.clone(),
        }
    }

    /// How many copies of a function its calls with known arguments may make: none where calls
    /// are not specialized.
    fn specializations_per_function(&self) -> usize {
        match self.whole.specialize_calls {
            true => SPECIALIZATIONS_PER_FUNCTION,
            false => 0,
        }
    }

    fn function_monotype(&mut self, parameters: &[Local], result: MonotypeId) -> MonotypeId {
        parameters.iter().rev().fold(result, |result, parameter| {
            self.monotypes.function_shared(parameter.monotype, result)
        })
    }

    /// Local functions of a `where` clause or `let` take known function arguments the way
    /// top-level ones do: a copy of the local is made for each argument its calls pass.
    pub(super) fn specialize_local_calls(
        &mut self,
        mut bindings: Vec<Binding>,
        mut body: Expression,
    ) -> (Vec<Binding>, Expression) {
        for _ in 0..self.specializations_per_function() {
            let Some(known) = self.known_local_parameter(&bindings, &body) else { break };
            self.specialize_local(&mut bindings, &mut body, known);
        }
        (bindings, body)
    }

    fn known_local_parameter(
        &self,
        bindings: &[Binding],
        body: &Expression,
    ) -> Option<KnownLocalParameter> {
        let mut bound = FxHashMap::default();
        collect_binders(body, &mut bound);
        for (position, binding) in bindings.iter().enumerate() {
            let ExpressionKind::Lambda { parameters, body: lambda_body } = &binding.value.kind
            else {
                continue;
            };
            if parameters.len() < 2 || !is_within_size(lambda_body, SPECIALIZED_SIZE) {
                continue;
            }
            let local = binding.local.id;
            let mentioned_elsewhere = bindings
                .iter()
                .enumerate()
                .any(|(other, binding)| other != position && mentions_local(&binding.value, local));
            if mentioned_elsewhere {
                continue;
            }
            for (index, parameter) in parameters.iter().enumerate() {
                let takes_function = self.monotypes.function_parts(parameter.monotype).is_some();
                let mut arguments = vec![];
                if !local_call_arguments(body, local, index, &mut arguments) || arguments.is_empty()
                {
                    continue;
                }
                let uses = parameter_uses(lambda_body, Callee::Local(local), index, parameter.id);
                if !uses.occurs || !uses.passed_on_unchanged {
                    continue;
                }
                let specializable = arguments.iter().all(|argument| {
                    let same_type =
                        self.monotypes.same_without_causes(argument.monotype, parameter.monotype);
                    let known = (same_type && takes_function)
                        .then(|| self.known_function(argument))
                        .flatten();
                    let record =
                        !takes_function && same_type && self.is_record_of_known_functions(argument);
                    let used = record
                        || match known {
                            Some(KnownFunction::Defined) => true,
                            Some(KnownFunction::Built) => uses.only_called,
                            Some(KnownFunction::Moved) | None => false,
                        };
                    used && free_locals(argument).iter().all(|free| !bound.contains_key(free))
                });
                if specializable {
                    return Some(KnownLocalParameter { position, index, arguments });
                }
            }
        }
        None
    }

    fn specialize_local(
        &mut self,
        bindings: &mut Vec<Binding>,
        body: &mut Expression,
        known: KnownLocalParameter,
    ) {
        let KnownLocalParameter { position, index, arguments } = known;
        let original = bindings[position].clone();
        let mut copies: Vec<(LocalArgument, Local)> = vec![];
        for argument in arguments {
            let key = LocalArgument::of(&argument);
            if copies.iter().any(|(made, _)| *made == key) {
                continue;
            }
            let copy = self.local_copy(&original, index, &argument, copies.len());
            copies.push((key, copy.local.clone()));
            bindings.push(copy);
        }
        let copy_for = |argument: &Expression| {
            let key = LocalArgument::of(argument);
            copies.iter().find(|(made, _)| *made == key).map(|(_, copy)| copy.clone())
        };
        redirect_local_calls(body, original.local.id, index, &copy_for);
        if !mentions_local(body, original.local.id) {
            bindings.remove(position);
        }
    }

    fn local_copy(
        &mut self,
        original: &Binding,
        index: usize,
        argument: &Expression,
        made: usize,
    ) -> Binding {
        let mut value = original.value.clone();
        self.rename(&mut value, &mut FxHashMap::default());
        let ExpressionKind::Lambda { mut parameters, body } = value.kind else {
            unreachable!("invariant violated: only a local lambda is specialized")
        };
        let parameter = parameters.remove(index);
        let monotype = self.function_monotype(&parameters, body.monotype);
        let name = match made {
            0 => original.local.name.clone(),
            _ => format_smolstr!(
                "{}{}",
                original.local.name,
                capitalise(&self.argument_name(argument, &parameter))
            ),
        };
        let local = self.fresh(&Local { id: LocalId(0), name, monotype });
        let mut body = *body;
        redirect_local_calls(&mut body, original.local.id, index, &|_| Some(local.clone()));
        self.substitute_copies(&mut body, parameter.id, argument);
        let lambda = ExpressionKind::Lambda { parameters, body: Box::new(body) };
        let value = Expression::new(lambda, monotype).replacing(original.value.position);
        let fuel = std::mem::replace(&mut self.fuel, INLINE_FUEL);
        let value = self.expression(value);
        self.fuel = fuel;
        Binding { local, value }
    }
}

struct KnownLocalParameter {
    position: usize,
    index: usize,
    arguments: Vec<Expression>,
}

/// A local's argument up to the names of its own binders, with the locals it reads from its
/// scope, which every call that passes it sees the same.
#[derive(PartialEq)]
struct LocalArgument {
    template: Expression,
    free: Vec<LocalId>,
}

impl LocalArgument {
    fn of(argument: &Expression) -> LocalArgument {
        LocalArgument {
            template: template(argument, argument.monotype),
            free: free_locals(argument),
        }
    }
}

/// The arguments at `index` of every call of `local`, or false when `local` is used otherwise
/// or called with fewer arguments.
fn local_call_arguments(
    expression: &Expression,
    local: LocalId,
    index: usize,
    arguments: &mut Vec<Expression>,
) -> bool {
    match &expression.kind {
        ExpressionKind::Local(id) => *id != local,
        ExpressionKind::Apply { function, arguments: given } if matches!(function.kind, ExpressionKind::Local(id) if id == local) =>
        {
            let Some(argument) = given.get(index) else { return false };
            arguments.push(argument.clone());
            given.iter().all(|argument| local_call_arguments(argument, local, index, arguments))
        }
        _ => {
            let mut only_called = true;
            for_each_child(expression, &mut |child| {
                only_called &= local_call_arguments(child, local, index, arguments)
            });
            only_called
        }
    }
}

/// Calls of `local` that pass an argument `copy_for` has a copy for call the copy instead,
/// without that argument.
fn redirect_local_calls(
    expression: &mut Expression,
    local: LocalId,
    index: usize,
    copy_for: &impl Fn(&Expression) -> Option<Local>,
) {
    if let ExpressionKind::Apply { function, arguments } = &mut expression.kind
        && matches!(function.kind, ExpressionKind::Local(id) if id == local)
        && let Some(copy) = arguments.get(index).and_then(copy_for)
    {
        arguments.remove(index);
        **function = copy.expression().replacing(function.position);
    }
    for_each_child_mut(expression, &mut |child| {
        redirect_local_calls(child, local, index, copy_for)
    });
}

fn is_constant_or_local(argument: &Expression) -> bool {
    match &argument.kind {
        ExpressionKind::Literal(_)
        | ExpressionKind::Unit
        | ExpressionKind::Local(_)
        | ExpressionKind::Function(_) => true,
        ExpressionKind::Construct { arguments, .. } => arguments.is_empty(),
        _ => false,
    }
}

#[derive(Clone, Copy)]
enum Callee {
    Function(FunctionId),
    Local(LocalId),
}

impl Callee {
    fn is(self, expression: &Expression) -> bool {
        match (self, &expression.kind) {
            (Callee::Function(callee), ExpressionKind::Function(id)) => *id == callee,
            (Callee::Local(callee), ExpressionKind::Local(id)) => *id == callee,
            _ => false,
        }
    }
}

fn parameter_uses(
    body: &Expression,
    callee: Callee,
    index: usize,
    parameter: LocalId,
) -> ParameterUses {
    fn walk(
        expression: &Expression,
        callee: Callee,
        index: usize,
        parameter: LocalId,
        uses: &mut ParameterUses,
    ) {
        let is_parameter = |expression: &Expression| matches!(expression.kind, ExpressionKind::Local(id) if id == parameter);
        match &expression.kind {
            ExpressionKind::Local(id) if *id == parameter => {
                uses.occurs = true;
                uses.only_called = false;
                uses.occurrences += 1;
            }
            _ if callee.is(expression) => uses.passed_on_unchanged = false,
            ExpressionKind::Foreign { foreign: Foreign::Call { boundary, .. }, arguments }
                if boundary.iteration.is_some() && arguments.iter().any(is_parameter) =>
            {
                for argument in arguments {
                    if is_parameter(argument) {
                        uses.occurs = true;
                        uses.occurrences += 1;
                    } else {
                        walk(argument, callee, index, parameter, uses);
                    }
                }
            }
            ExpressionKind::Apply { function, arguments } if is_parameter(function) => {
                uses.occurs = true;
                uses.occurrences += 1;
                for argument in arguments {
                    walk(argument, callee, index, parameter, uses);
                }
            }
            ExpressionKind::Apply { function, arguments } if callee.is(function) => {
                for (position, argument) in arguments.iter().enumerate() {
                    if position == index && is_parameter(argument) {
                        continue;
                    }
                    if position == index {
                        uses.passed_on_unchanged = false;
                    }
                    walk(argument, callee, index, parameter, uses);
                }
                if arguments.len() <= index {
                    uses.passed_on_unchanged = false;
                }
            }
            _ => {
                for_each_child(expression, &mut |child| walk(child, callee, index, parameter, uses))
            }
        }
    }
    let mut uses = ParameterUses {
        occurs: false,
        only_called: true,
        passed_on_unchanged: true,
        occurrences: 0,
    };
    walk(body, callee, index, parameter, &mut uses);
    uses
}

fn template(argument: &Expression, monotype: MonotypeId) -> Expression {
    let mut template = argument.clone();
    template.monotype = monotype;
    let mut slots: FxHashMap<LocalId, LocalId> = FxHashMap::default();
    for_each_binder_mut(&mut template, &mut |local| {
        let next = LocalId(slots.len() as u32);
        local.id = *slots.entry(local.id).or_insert(next);
        local.name = SmolStr::default();
    });
    number_locals(&mut template, &mut slots);
    template
}

fn number_locals(expression: &mut Expression, slots: &mut FxHashMap<LocalId, LocalId>) {
    if let ExpressionKind::Local(id) = &mut expression.kind {
        let next = LocalId(slots.len() as u32);
        *id = *slots.entry(*id).or_insert(next);
        return;
    }
    for_each_child_mut(expression, &mut |child| number_locals(child, slots));
}
