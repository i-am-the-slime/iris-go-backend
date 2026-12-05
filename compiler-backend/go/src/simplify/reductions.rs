use rustc_hash::FxHashMap;

use super::Simplifier;
use super::choice::operation;
use crate::foreign::{self, Comparison, Foreign, Iteration, Operator};
use crate::monomorphic::traversal::{
    for_each_binder_mut, for_each_child_mut, mentions_local, visit,
};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Guarded, Literal, Local, LocalId, PatternKind,
};
use crate::monotype::{Monotype, MonotypeId};
use crate::purity::{is_discardable, is_within_size};

const COPIED_CALLBACK_SIZE: usize = 160;

struct Seeded {
    nothing: usize,
    just: usize,
    previous: Local,
    element: Local,
    chosen: Expression,
}

impl Simplifier<'_> {
    pub(super) fn reduction(
        &mut self,
        foreign: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        if let Foreign::Operator(Operator::ArrayLength) = foreign {
            return self.counted(arguments, monotype);
        }
        let Foreign::Call { boundary, .. } = foreign else { return Err(arguments) };
        if boundary.iteration.is_some_and(|iteration| iteration != Iteration::ZipWith) {
            let arguments = match self.distributed(foreign, arguments, monotype) {
                Ok(distributed) => return Ok(distributed),
                Err(arguments) => arguments,
            };
            let arguments = match self.consumed_in_branches(foreign, arguments, monotype) {
                Ok(distributed) => return Ok(distributed),
                Err(arguments) => arguments,
            };
            return self.reduced_iteration(foreign, boundary.iteration, arguments, monotype);
        }
        Err(arguments)
    }

    /// Whether a map's callback returns the elements of an array literal as they are, through a
    /// newtype's coercion at most: `map (un FilePath) [ directory, name ]` is the literal coerced.
    /// The literal is new either way; an array that might be shared stays copied, as
    /// `unsafeRefEq` tells a mapped array from its source.
    fn maps_identity(&self, arguments: &[Expression]) -> bool {
        let [callback, array] = arguments else { return false };
        matches!(array.kind, ExpressionKind::Array(_)) && self.is_identity(callback)
    }

    /// The array a map copies element by element, as `map Arg` over the strings `os.Args`
    /// gives does, a newtype being the value it wraps.
    pub(super) fn copied_array<'e>(&self, expression: &'e Expression) -> Option<&'e Expression> {
        let ExpressionKind::Foreign { foreign: Foreign::Call { boundary, .. }, arguments } =
            &expression.kind
        else {
            return None;
        };
        let [callback, array] = arguments.as_slice() else { return None };
        (boundary.iteration == Some(Iteration::Map) && self.is_identity(callback)).then_some(array)
    }

    /// Leaves out the copies of arrays that nothing but the copy reads: `argv <- args` with
    /// `args = map Arg <$> argsImpl` is the array `argsImpl` answers. A copy of an array read
    /// anywhere else stays, as `unsafeRefEq` tells a copy from its source; one read only here
    /// can be told from nothing. The local the copy was bound to names the array.
    pub(super) fn erase_copies_of_unshared_arrays(&mut self, body: &mut Expression) {
        let mut reads: FxHashMap<LocalId, usize> = FxHashMap::default();
        visit(body, &mut |expression| {
            if let Some(array) = self.copied_array(expression)
                && let ExpressionKind::Local(source) = array.kind
            {
                reads.insert(source, 0);
            }
        });
        if reads.is_empty() {
            return;
        }
        visit(body, &mut |expression| {
            if let ExpressionKind::Local(id) = expression.kind
                && let Some(count) = reads.get_mut(&id)
            {
                *count += 1;
            }
        });
        reads.retain(|_, count| *count == 1);
        if reads.is_empty() {
            return;
        }
        let mut names = FxHashMap::default();
        self.erase_copies(body, &reads, &mut names);
        for_each_binder_mut(body, &mut |local| {
            if let Some(name) = names.get(&local.id)
                && self.is_made_up(&local.name, local.monotype)
            {
                local.name = name.clone();
            }
        });
    }

    fn erase_copies(
        &mut self,
        expression: &mut Expression,
        unshared: &FxHashMap<LocalId, usize>,
        names: &mut FxHashMap<LocalId, smol_str::SmolStr>,
    ) {
        let unshared_source = |simplifier: &Self, value: &Expression| {
            simplifier.copied_array(value).and_then(|array| match array.kind {
                ExpressionKind::Local(source) if unshared.contains_key(&source) => Some(source),
                _ => None,
            })
        };
        match &expression.kind {
            ExpressionKind::Let { bindings, .. } => {
                for binding in bindings {
                    if let Some(source) = unshared_source(self, &binding.value) {
                        names.insert(source, binding.local.name.clone());
                    }
                }
            }
            ExpressionKind::EffectBind { action, local, .. } => {
                if let ExpressionKind::EffectPure(value) = &action.kind
                    && let Some(source) = unshared_source(self, value)
                {
                    names.insert(source, local.name.clone());
                }
            }
            _ => {}
        }
        if let Some(array) = self.copied_array(expression)
            && matches!(array.kind, ExpressionKind::Local(source) if unshared.contains_key(&source))
        {
            let array = array.clone();
            let monotype = expression.monotype;
            *expression = self.coerce(array, monotype);
            return;
        }
        for_each_child_mut(expression, &mut |child| self.erase_copies(child, unshared, names));
    }

    fn is_identity(&self, callback: &Expression) -> bool {
        let (parameters, body) = match &callback.kind {
            ExpressionKind::Lambda { parameters, body } => (parameters.as_slice(), body.as_ref()),
            ExpressionKind::Function(id) => match self.functions.get(*id) {
                Some(function) => (function.parameters.as_slice(), &function.body),
                None => return false,
            },
            _ => return false,
        };
        let [parameter] = parameters else { return false };
        // A coercion to another representation, `unsafeToForeign`'s, converts each element.
        if !self.monotypes.same_without_causes(parameter.monotype, body.monotype) {
            return false;
        }
        let mut body = body;
        while let ExpressionKind::Coerce(value) = &body.kind {
            body = value;
        }
        matches!(body.kind, ExpressionKind::Local(local) if local == parameter.id)
    }

    fn reduced_iteration(
        &mut self,
        foreign: &'static Foreign,
        iteration: Option<Iteration>,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        match iteration {
            Some(Iteration::FoldLeft) => {
                let arguments = match self.composed_stages(foreign, arguments, monotype) {
                    Ok(applied) => return Ok(applied),
                    Err(arguments) => arguments,
                };
                let arguments = match self.kept_constructor(arguments, monotype) {
                    Ok(kept) => return Ok(kept),
                    Err(arguments) => arguments,
                };
                let arguments = match self.appended_each(arguments, monotype) {
                    Ok(mapped) => return Ok(mapped),
                    Err(arguments) => arguments,
                };
                self.seeded_choice(arguments, monotype)
            }
            Some(Iteration::FoldRight) => self.leftward(arguments, monotype),
            Some(Iteration::Map) if self.maps_identity(&arguments) => {
                let array = arguments
                    .into_iter()
                    .nth(1)
                    .expect("invariant violated: map has two arguments");
                Ok(self.coerce(array, monotype))
            }
            Some(Iteration::Map) => self.positional(foreign, arguments, monotype),
            _ => Err(arguments),
        }
    }

    fn distributed(
        &mut self,
        consumer: &'static Foreign,
        mut arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let Some((array, rest)) = arguments.split_last() else { return Err(arguments) };
        let copyable = rest.iter().all(|argument| is_within_size(argument, COPIED_CALLBACK_SIZE));
        if !copyable || !is_positional_choice(array) {
            return Err(arguments);
        }
        let array = arguments.pop().expect("invariant violated: the array was just matched");
        let ExpressionKind::If { condition, then, otherwise } = array.kind else {
            unreachable!("invariant violated: the array was just matched as a choice")
        };
        let mut copied = arguments.clone();
        for argument in &mut copied {
            self.rename(argument, &mut FxHashMap::default());
        }
        copied.push(*then);
        arguments.push(*otherwise);
        let then = Box::new(self.foreign(consumer, copied, monotype));
        let otherwise = Box::new(self.foreign(consumer, arguments, monotype));
        let chosen = ExpressionKind::If { condition, then, otherwise };
        Ok(Expression::new(chosen, monotype))
    }

    fn positional(
        &mut self,
        map: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let [callback, range] = arguments.as_slice() else { return Err(arguments) };
        let Some(array) = positions_of(range) else { return Err(arguments) };
        let single = matches!(&callback.kind, ExpressionKind::Lambda { parameters, .. } if parameters.len() == 1);
        let Monotype::Array(element) = *self.monotypes.get(array.monotype) else {
            return Err(arguments);
        };
        if !single || !is_within_size(callback, COPIED_CALLBACK_SIZE) {
            return Err(arguments);
        }
        let array = array.clone();
        let [callback, range] = <[Expression; 2]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: map has two arguments"));
        let integer = self.monotypes.intern_shared(Monotype::Int);
        let boolean = self.monotypes.intern_shared(Monotype::Boolean);
        let literal = |value| {
            let kind = ExpressionKind::Literal(Literal::Int(value));
            Expression::new(kind, integer)
        };
        let mut copied = callback.clone();
        self.rename(&mut copied, &mut FxHashMap::default());
        let both = ExpressionKind::Array(vec![literal(0), literal(-1)]);
        let both = Expression::new(both, range.monotype);
        let both = ExpressionKind::Foreign { foreign: map, arguments: vec![copied, both] };
        let ExpressionKind::Lambda { mut parameters, body } = callback.kind else {
            unreachable!("invariant violated: the callback was just matched as a lambda")
        };
        let ignored = self.named_local("ignored", element);
        let produced = body.monotype;
        parameters.push(ignored);
        let indexed = self.monotypes.function_shared(element, produced);
        let indexed = self.monotypes.function_shared(integer, indexed);
        let indexed = Expression::new(ExpressionKind::Lambda { parameters, body }, indexed);
        let every = ExpressionKind::Foreign {
            foreign: &foreign::ARRAY_MAP_WITH_INDEX,
            arguments: vec![indexed, array.clone()],
        };
        let length = operation(Operator::ArrayLength, vec![array], integer);
        let empty = vec![length, literal(0)];
        let empty = operation(Operator::Compare(Comparison::Equal), empty, boolean);
        let chosen = ExpressionKind::If {
            condition: Box::new(empty),
            then: Box::new(Expression::new(both, monotype)),
            otherwise: Box::new(Expression::new(every, monotype)),
        };
        Ok(Expression::new(chosen, monotype))
    }

    fn appended_each(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        if !appends_each_step(&arguments) {
            return Err(arguments);
        }
        let [step, _, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let ExpressionKind::Lambda { mut parameters, body } = step.kind else {
            unreachable!("invariant violated: the step was just matched as a lambda")
        };
        let ExpressionKind::Foreign { mut arguments, .. } = body.kind else {
            unreachable!("invariant violated: the step was just matched as a snoc")
        };
        let appended = arguments.pop().expect("invariant violated: a snoc has two arguments");
        let current = parameters.swap_remove(1);
        let callback = self.monotypes.function_shared(current.monotype, appended.monotype);
        let callback = Expression::new(
            ExpressionKind::Lambda { parameters: vec![current], body: Box::new(appended) },
            callback,
        );
        Ok(self.foreign(&foreign::ARRAY_MAP, vec![callback, array], monotype))
    }

    fn kept_constructor(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let Some((carried, element, kept)) = kept_step(&arguments) else { return Err(arguments) };
        let [_, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let ExpressionKind::Construct { data, constructor, arguments: mut fields } = initial.kind
        else {
            unreachable!("invariant violated: a kept fold starts from a constructor")
        };
        let seed = fields.pop().expect("invariant violated: the kept constructor has one field");
        let carried = match carried {
            Some(carried) => carried,
            None => self.named_local("state", seed.monotype),
        };
        let state = seed.monotype;
        let step = self.monotypes.function_shared(element.monotype, state);
        let step = self.monotypes.function_shared(state, step);
        let step = Expression::new(
            ExpressionKind::Lambda { parameters: vec![carried, element], body: Box::new(kept) },
            step,
        );
        let folded = self.foreign(foreign::array_fold(), vec![step, seed, array], state);
        let arguments = vec![folded];
        Ok(Expression::new(ExpressionKind::Construct { data, constructor, arguments }, monotype))
    }

    fn seeded_choice(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let Some(seeded) = seeded(&arguments) else { return Err(arguments) };
        let Monotype::Array(element) = *self.monotypes.get(arguments[2].monotype) else {
            return Err(arguments);
        };
        if !matches!(self.monotypes.get(element), Monotype::Int | Monotype::Char) {
            return Err(arguments);
        }
        let [_, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let ExpressionKind::Construct { data, .. } = initial.kind else {
            unreachable!("invariant violated: a seeded fold starts from a constructor")
        };
        let Seeded { nothing, just, previous, element: current, chosen } = seeded;
        let integer = self.monotypes.intern_shared(Monotype::Int);
        let boolean = self.monotypes.intern_shared(Monotype::Boolean);
        let array_local = self.named_local("array", array.monotype);
        let length = operation(Operator::ArrayLength, vec![array_local.expression()], integer);
        let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), integer);
        let empty = operation(Operator::Compare(Comparison::Equal), vec![length, zero], boolean);
        let first = Expression::new(ExpressionKind::Literal(Literal::Int(0)), integer);
        let first = operation(Operator::ArrayIndex, vec![array_local.expression(), first], element);
        let choose = self.monotypes.function_shared(current.monotype, element);
        let choose = self.monotypes.function_shared(previous.monotype, choose);
        let choose = Expression::new(
            ExpressionKind::Lambda { parameters: vec![previous, current], body: Box::new(chosen) },
            choose,
        );
        let folded = ExpressionKind::Foreign {
            foreign: foreign::array_fold(),
            arguments: vec![choose, first, array_local.expression()],
        };
        let folded = Expression::new(folded, element);
        let nothing = ExpressionKind::Construct {
            data: data.clone(),
            constructor: nothing,
            arguments: vec![],
        };
        let found = ExpressionKind::Construct { data, constructor: just, arguments: vec![folded] };
        let chosen = ExpressionKind::If {
            condition: Box::new(empty),
            then: Box::new(Expression::new(nothing, monotype)),
            otherwise: Box::new(Expression::new(found, monotype)),
        };
        let chosen = Expression::new(chosen, monotype);
        Ok(self.let_bindings(vec![Binding { local: array_local, value: array }], chosen))
    }

    fn composed_stages(
        &mut self,
        fold: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let [step, initial, _] = arguments.as_slice() else { return Err(arguments) };
        let ExpressionKind::Lambda { parameters: outer, body: stage } = &step.kind else {
            return Err(arguments);
        };
        let [previous, element] = outer.as_slice() else { return Err(arguments) };
        let ExpressionKind::Lambda { parameters: inner, body } = &stage.kind else {
            return Err(arguments);
        };
        let [input] = inner.as_slice() else { return Err(arguments) };
        let endomorphism = self.monotypes.same_without_causes(input.monotype, body.monotype);
        if !endomorphism || !self.is_identity(initial) {
            return Err(arguments);
        }
        let value = self.named_local("value", body.monotype);
        let mut applied = body.as_ref().clone();
        let replaced = replace_calls(&mut applied, previous.id, input.id, &value);
        let only_through_the_call =
            !mentions_local(&applied, previous.id) && !mentions_local(&applied, input.id);
        if replaced != 1 || !only_through_the_call || !only_computes_scalars(&applied) {
            return Err(arguments);
        }
        let element = element.clone();
        let [_, _, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let array_local = self.named_local("stages", array.monotype);
        let start = self.named_local("start", value.monotype);
        let step_type = self.monotypes.function_shared(element.monotype, value.monotype);
        let step_type = self.monotypes.function_shared(value.monotype, step_type);
        let step = ExpressionKind::Lambda {
            parameters: vec![value.clone(), element],
            body: Box::new(applied),
        };
        let folded = ExpressionKind::Foreign {
            foreign: fold,
            arguments: vec![
                Expression::new(step, step_type),
                start.expression(),
                array_local.expression(),
            ],
        };
        let folded = Expression::new(folded, value.monotype);
        let pipeline = ExpressionKind::Lambda { parameters: vec![start], body: Box::new(folded) };
        let pipeline = Expression::new(pipeline, monotype);
        let bindings = vec![Binding { local: array_local, value: array }];
        let bound = ExpressionKind::Let { bindings, body: Box::new(pipeline) };
        Ok(self.expression(Expression::new(bound, monotype)))
    }

    fn counted(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let [array] = arguments.as_slice() else { return Err(arguments) };
        if self.is_empty_array(array) {
            return Ok(Expression::new(ExpressionKind::Literal(Literal::Int(0)), monotype));
        }
        let ExpressionKind::Foreign {
            foreign: Foreign::Call { boundary, .. },
            arguments: filtered,
        } = &array.kind
        else {
            return Err(arguments);
        };
        let [predicate, source] = filtered.as_slice() else { return Err(arguments) };
        let filters = boundary.iteration == Some(Iteration::Filter);
        let counts_ints = matches!(
            self.monotypes.get(source.monotype),
            Monotype::Array(element) if matches!(self.monotypes.get(*element), Monotype::Int)
        );
        let single = matches!(&predicate.kind, ExpressionKind::Lambda { parameters, .. } if parameters.len() == 1);
        if !(filters && counts_ints && single) {
            return Err(arguments);
        }
        let [array] = <[Expression; 1]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: length has one argument"));
        let ExpressionKind::Foreign { arguments: filtered, .. } = array.kind else {
            unreachable!("invariant violated: the array was just matched as a filter")
        };
        let [predicate, source] = <[Expression; 2]>::try_from(filtered)
            .unwrap_or_else(|_| unreachable!("invariant violated: filter has two arguments"));
        let ExpressionKind::Lambda { mut parameters, body: condition } = predicate.kind else {
            unreachable!("invariant violated: the predicate was just matched as a lambda")
        };
        let element = parameters.remove(0);
        let count = self.named_local("count", monotype);
        let one = Expression::new(ExpressionKind::Literal(Literal::Int(1)), monotype);
        let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), monotype);
        let kind = ExpressionKind::If { condition, then: Box::new(one), otherwise: Box::new(zero) };
        let counted = Expression::new(kind, monotype);
        let body = operation(Operator::IntAdd, vec![count.expression(), counted], monotype);
        let step_type = self.monotypes.function_shared(element.monotype, monotype);
        let step_type = self.monotypes.function_shared(monotype, step_type);
        let parameters = vec![count, element];
        let step = ExpressionKind::Lambda { parameters, body: Box::new(body) };
        let initial = Expression::new(ExpressionKind::Literal(Literal::Int(0)), monotype);
        let folded = ExpressionKind::Foreign {
            foreign: foreign::array_fold(),
            arguments: vec![Expression::new(step, step_type), initial, source],
        };
        Ok(Expression::new(folded, monotype))
    }

    fn leftward(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        if matches!(self.monotypes.get(monotype), Monotype::String) {
            return self.appended_forward(arguments, monotype);
        }
        if !matches!(self.monotypes.get(monotype), Monotype::Int) {
            return Err(arguments);
        }
        let ExpressionKind::Lambda { parameters, body } = &arguments[0].kind else {
            return Err(arguments);
        };
        let [_, accumulator] = parameters.as_slice() else { return Err(arguments) };
        if !combines(body, accumulator.id) {
            return Err(arguments);
        }
        let [step, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let ExpressionKind::Lambda { mut parameters, body } = step.kind else {
            unreachable!("invariant violated: the step was just matched as a lambda")
        };
        parameters.swap(0, 1);
        let step_type = self.monotypes.function_shared(parameters[1].monotype, monotype);
        let step_type = self.monotypes.function_shared(parameters[0].monotype, step_type);
        let step = Expression::new(ExpressionKind::Lambda { parameters, body }, step_type);
        let folded = ExpressionKind::Foreign {
            foreign: foreign::array_fold(),
            arguments: vec![step, initial, array],
        };
        Ok(Expression::new(folded, monotype))
    }

    fn appended_forward(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let ExpressionKind::Lambda { parameters, body } = &arguments[0].kind else {
            return Err(arguments);
        };
        let [_, accumulator] = parameters.as_slice() else { return Err(arguments) };
        if !prepends(body, accumulator.id) {
            return Err(arguments);
        }
        let [step, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let ExpressionKind::Lambda { mut parameters, body } = step.kind else {
            unreachable!("invariant violated: the step was just matched as a lambda")
        };
        let mut body = *body;
        let ExpressionKind::Foreign { arguments: appended, .. } = &mut body.kind else {
            unreachable!("invariant violated: the step was just matched as an append")
        };
        appended.swap(0, 1);
        let mut ending = body.clone();
        parameters.swap(0, 1);
        let step_type = self.monotypes.function_shared(parameters[1].monotype, monotype);
        let step_type = self.monotypes.function_shared(parameters[0].monotype, step_type);
        let step = ExpressionKind::Lambda { parameters, body: Box::new(body) };
        let step = Expression::new(step, step_type);
        let empty = Expression::new(ExpressionKind::Literal(Literal::String("".into())), monotype);
        let folded = ExpressionKind::Foreign {
            foreign: foreign::array_fold(),
            arguments: vec![step, empty, array],
        };
        let folded = Expression::new(folded, monotype);
        if matches!(&initial.kind, ExpressionKind::Literal(Literal::String(text)) if text.is_empty())
        {
            return Ok(folded);
        }
        let ExpressionKind::Foreign { arguments: ends, .. } = &mut ending.kind else {
            unreachable!("invariant violated: the ending is a copy of the append")
        };
        *ends = vec![folded, initial];
        Ok(ending)
    }
}

fn is_positional_choice(array: &Expression) -> bool {
    let ExpressionKind::If { condition, then, otherwise } = &array.kind else { return false };
    let ExpressionKind::Foreign { foreign, arguments } = &condition.kind else { return false };
    let Foreign::Operator(operator) = foreign else { return false };
    let empty = matches!(operator, Operator::Compare(Comparison::Equal))
        && matches!(
            arguments.as_slice(),
            [length, zero]
                if matches!(length.kind, ExpressionKind::Foreign {
                    foreign: Foreign::Operator(Operator::ArrayLength),
                    ..
                }) && matches!(zero.kind, ExpressionKind::Literal(Literal::Int(0)))
        );
    let both = matches!(&then.kind, ExpressionKind::Foreign { arguments, .. }
        if matches!(arguments.as_slice(), [_, positions]
            if matches!(&positions.kind, ExpressionKind::Array(elements) if elements.len() == 2)));
    let every = matches!(&otherwise.kind, ExpressionKind::Foreign { foreign, .. }
        if foreign.calls(foreign::ARRAY_MAP_WITH_INDEX));
    empty && both && every
}

fn positions_of(range: &Expression) -> Option<&Expression> {
    let ExpressionKind::Foreign { foreign: Foreign::Range, arguments } = &range.kind else {
        return None;
    };
    let [first, last] = arguments.as_slice() else { return None };
    if !matches!(first.kind, ExpressionKind::Literal(Literal::Int(0))) {
        return None;
    }
    let ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } = &last.kind
    else {
        return None;
    };
    let [length, offset] = arguments.as_slice() else { return None };
    let before_end = matches!(
        (operator, &offset.kind),
        (Operator::IntSubtract, ExpressionKind::Literal(Literal::Int(1)))
            | (Operator::IntAdd, ExpressionKind::Literal(Literal::Int(-1)))
    );
    let ExpressionKind::Foreign { foreign, arguments } = &length.kind else { return None };
    let Foreign::Operator(Operator::ArrayLength) = foreign else { return None };
    let [array] = arguments.as_slice() else { return None };
    (before_end && matches!(array.kind, ExpressionKind::Local(_))).then_some(array)
}

fn seeded(arguments: &[Expression]) -> Option<Seeded> {
    let [step, initial, _] = arguments else { return None };
    let ExpressionKind::Construct { constructor: nothing, arguments: fields, .. } = &initial.kind
    else {
        return None;
    };
    if !fields.is_empty() {
        return None;
    }
    let ExpressionKind::Lambda { parameters, body } = &step.kind else { return None };
    let [accumulator, element] = parameters.as_slice() else { return None };
    let ExpressionKind::Case { scrutinees, alternatives } = &body.kind else { return None };
    let [scrutinee] = scrutinees.as_slice() else { return None };
    if !matches!(scrutinee.kind, ExpressionKind::Local(id) if id == accumulator.id) {
        return None;
    }
    let just = just_constructor(body)?;
    let mut started = false;
    let mut continued = None;
    for alternative in alternatives {
        let Guarded::Unconditional(result) = &alternative.body else { return None };
        let ExpressionKind::Construct { constructor, arguments: built, .. } = &result.kind else {
            return None;
        };
        let [value] = built.as_slice() else { return None };
        if *constructor != just {
            return None;
        }
        match &alternative.patterns[0].kind {
            PatternKind::Constructor { constructor, arguments, .. } if *constructor == just => {
                let [field] = arguments.as_slice() else { return None };
                let PatternKind::Variable(previous) = &field.kind else { return None };
                if continued.is_some() || !chooses(value, previous.id, element.id) {
                    return None;
                }
                continued = Some((previous.clone(), value.clone()));
            }
            PatternKind::Constructor { constructor, .. } if constructor == nothing => {
                if started || !matches!(value.kind, ExpressionKind::Local(id) if id == element.id) {
                    return None;
                }
                started = true;
            }
            PatternKind::Wildcard if continued.is_some() && !started => {
                if !matches!(value.kind, ExpressionKind::Local(id) if id == element.id) {
                    return None;
                }
                started = true;
            }
            _ => return None,
        }
    }
    let (previous, chosen) = continued.filter(|_| started)?;
    if mentions_local(&chosen, accumulator.id) {
        return None;
    }
    Some(Seeded { nothing: *nothing, just, previous, element: element.clone(), chosen })
}

fn just_constructor(body: &Expression) -> Option<usize> {
    let ExpressionKind::Case { alternatives, .. } = &body.kind else { return None };
    alternatives.iter().find_map(|alternative| match &alternative.patterns[0].kind {
        PatternKind::Constructor { constructor, arguments, .. } if arguments.len() == 1 => {
            Some(*constructor)
        }
        _ => None,
    })
}

fn chooses(value: &Expression, previous: LocalId, element: LocalId) -> bool {
    match &value.kind {
        ExpressionKind::Let { body, .. } => chooses(body, previous, element),
        ExpressionKind::If { then, otherwise, .. } => {
            let local = |expression: &Expression| match expression.kind {
                ExpressionKind::Local(id) => Some(id),
                _ => None,
            };
            matches!(
                (local(then), local(otherwise)),
                (Some(left), Some(right))
                    if (left == previous && right == element) || (left == element && right == previous)
            )
        }
        _ => false,
    }
}

fn prepends(body: &Expression, accumulator: LocalId) -> bool {
    let ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::StringAppend), arguments } =
        &body.kind
    else {
        return false;
    };
    let [prefix, rest] = arguments.as_slice() else { return false };
    matches!(rest.kind, ExpressionKind::Local(id) if id == accumulator)
        && !mentions_local(prefix, accumulator)
}

fn combines(body: &Expression, accumulator: LocalId) -> bool {
    let ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments } = &body.kind
    else {
        return false;
    };
    let associative = matches!(
        operator,
        Operator::IntAdd
            | Operator::IntMultiply
            | Operator::IntAnd
            | Operator::IntOr
            | Operator::IntXor
    );
    let [left, right] = arguments.as_slice() else { return false };
    let is_accumulator = |expression: &Expression| matches!(expression.kind, ExpressionKind::Local(id) if id == accumulator);
    associative
        && match (is_accumulator(left), is_accumulator(right)) {
            (true, false) => !mentions_local(right, accumulator),
            (false, true) => !mentions_local(left, accumulator),
            _ => false,
        }
}

fn replace_calls(
    expression: &mut Expression,
    function: LocalId,
    argument: LocalId,
    value: &Local,
) -> usize {
    if let ExpressionKind::Apply { function: called, arguments } = &expression.kind
        && matches!(called.kind, ExpressionKind::Local(id) if id == function)
        && matches!(arguments.as_slice(), [only] if matches!(only.kind, ExpressionKind::Local(id) if id == argument))
    {
        *expression = value.expression();
        return 1;
    }
    let mut replaced = 0;
    for_each_child_mut(expression, &mut |child| {
        replaced += replace_calls(child, function, argument, value)
    });
    replaced
}

fn only_computes_scalars(expression: &Expression) -> bool {
    match &expression.kind {
        ExpressionKind::Foreign { foreign, arguments }
            if foreign.calls(foreign::INT_DIVIDE) || foreign.calls(foreign::INT_MODULO) =>
        {
            arguments.iter().all(only_computes_scalars)
        }
        ExpressionKind::Foreign { foreign: Foreign::Operator(operator), arguments }
            if *operator != Operator::ArrayIndex =>
        {
            arguments.iter().all(only_computes_scalars)
        }
        ExpressionKind::Access { record: value, .. } | ExpressionKind::Coerce(value) => {
            only_computes_scalars(value)
        }
        _ => is_discardable(expression),
    }
}

fn kept_step(arguments: &[Expression]) -> Option<(Option<Local>, Local, Expression)> {
    let [step, initial, _] = arguments else { return None };
    let ExpressionKind::Construct { data, constructor, arguments: fields } = &initial.kind else {
        return None;
    };
    if fields.len() != 1 {
        return None;
    }
    let ExpressionKind::Lambda { parameters, body } = &step.kind else { return None };
    let [accumulator, element] = parameters.as_slice() else { return None };
    let ExpressionKind::Case { scrutinees, alternatives } = &body.kind else { return None };
    let ([scrutinee], [first, ..]) = (scrutinees.as_slice(), alternatives.as_slice()) else {
        return None;
    };
    if !matches!(scrutinee.kind, ExpressionKind::Local(local) if local == accumulator.id) {
        return None;
    }
    let ([pattern], Guarded::Unconditional(kept)) = (first.patterns.as_slice(), &first.body) else {
        return None;
    };
    let PatternKind::Constructor { data: matched, constructor: matched_constructor, arguments } =
        &pattern.kind
    else {
        return None;
    };
    let [field] = arguments.as_slice() else { return None };
    let carried = match &field.kind {
        PatternKind::Variable(local) => Some(local.clone()),
        PatternKind::Wildcard => None,
        _ => return None,
    };
    let ExpressionKind::Construct { data: built, constructor: built_constructor, arguments } =
        &kept.kind
    else {
        return None;
    };
    let [kept] = arguments.as_slice() else { return None };
    let same = matched == data && built == data;
    let same = same && matched_constructor == constructor && built_constructor == constructor;
    (same && !mentions_local(kept, accumulator.id))
        .then(|| (carried, element.clone(), kept.clone()))
}

fn appends_each_step(arguments: &[Expression]) -> bool {
    let [step, initial, _] = arguments else { return false };
    if !matches!(&initial.kind, ExpressionKind::Array(elements) if elements.is_empty()) {
        return false;
    }
    let ExpressionKind::Lambda { parameters, body } = &step.kind else { return false };
    let [accumulator, _] = parameters.as_slice() else { return false };
    let ExpressionKind::Foreign { foreign: Foreign::Snoc, arguments } = &body.kind else {
        return false;
    };
    let [onto, appended] = arguments.as_slice() else { return false };
    let onto_accumulator =
        matches!(onto.kind, ExpressionKind::Local(local) if local == accumulator.id);
    onto_accumulator && !mentions_local(appended, accumulator.id)
}
