use rustc_hash::FxHashSet;

use crate::foreign::Foreign;
use crate::graph::strongly_connected;
use crate::monomorphic::traversal::{for_each_child_mut, mentions_local, reference_graph, visit};
use crate::monomorphic::{
    Alternative, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, Local, LocalId,
    Pattern, PatternKind,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};
use crate::purity::is_recursive_group;

#[derive(Default)]
pub(super) struct Trampolines {
    bounces: Vec<Bounce>,
}

struct Bounce {
    data: DataType,
    constructor: usize,
    answer: MonotypeId,
    bouncer: Option<MonotypeId>,
    lifts: Vec<usize>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Runner {
    Local(LocalId),
    Function(FunctionId),
}

impl Trampolines {
    pub(super) fn find(functions: &[Function], monotypes: &Monotypes) -> Trampolines {
        let mut candidates = vec![];
        for function in functions {
            visit(&function.body, &mut |node| {
                if let Some(bounce) = candidate(node, monotypes)
                    && !candidates
                        .iter()
                        .any(|known: &Bounce| known.is(&bounce.data, bounce.constructor))
                {
                    candidates.push(bounce);
                }
            });
        }
        if candidates.is_empty() {
            return Trampolines::default();
        }
        let runners = runner_cases(functions, &candidates, monotypes);
        let mut bounces = vec![];
        for mut bounce in candidates {
            let observed = functions.iter().any(|function| {
                let mut observed = bounce.discards(&function.parameters, &function.body, monotypes);
                visit(&function.body, &mut |node| {
                    observed |= bounce.observed_by(node, &runners, monotypes);
                });
                observed
            });
            if observed {
                continue;
            }
            bounce.bouncer = bounce.sole_bouncer(functions, monotypes);
            bounce.lifts = bounce.performed_lifts(functions, monotypes);
            bounces.push(bounce);
        }
        Trampolines { bounces }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.bounces.is_empty()
    }

    pub(super) fn answers(&self, monotype: MonotypeId, monotypes: &Monotypes) -> bool {
        self.bounces.iter().any(|bounce| bounce.is_answer(monotype, monotypes))
    }

    pub(super) fn lifts_at(&self, data: &DataType, constructor: usize) -> bool {
        self.bounces
            .iter()
            .any(|bounce| bounce.data == *data && bounce.lifts.contains(&constructor))
    }

    pub(super) fn bounces_at(&self, data: &DataType, constructor: usize) -> bool {
        self.bounces.iter().any(|bounce| bounce.is(data, constructor))
    }

    fn bounces_through(&self, monotype: MonotypeId, monotypes: &Monotypes) -> bool {
        self.bounces.iter().any(|bounce| {
            bounce.bouncer.is_some_and(|bouncer| monotypes.same_without_causes(bouncer, monotype))
        })
    }

    pub(super) fn bounce_recursions(
        &self,
        functions: &mut [Function],
        monotypes: &mut Monotypes,
        next_local: &mut u32,
    ) {
        let run: Vec<&Bounce> =
            self.bounces.iter().filter(|bounce| bounce.still_run(functions)).collect();
        if run.is_empty() {
            return;
        }
        let references = reference_graph(functions);
        let mut component_of = vec![usize::MAX; functions.len()];
        for (index, component) in strongly_connected(&references).iter().enumerate() {
            let recursive = component.len() > 1
                || component.iter().any(|&member| references[member].contains(&member));
            if recursive {
                component.iter().for_each(|&member| component_of[member] = index);
            }
        }
        let unit = monotypes.intern(Monotype::Unit);
        for bounce in run {
            let thunk = monotypes.function(unit, bounce.answer);
            let mut bouncing =
                Bouncing { bounce, thunk, unit, next_local: &mut *next_local, monotypes };
            for (index, function) in functions.iter_mut().enumerate() {
                let component = component_of[index];
                let recursion =
                    Recursion { component, component_of: &component_of, locals: vec![] };
                bouncing.walk(&mut function.body, &recursion, false);
            }
        }
    }
}

impl Bounce {
    fn is(&self, data: &DataType, constructor: usize) -> bool {
        self.data == *data && self.constructor == constructor
    }

    fn still_run(&self, functions: &[Function]) -> bool {
        functions.iter().any(|function| {
            let mut run = false;
            visit(&function.body, &mut |node| {
                if let ExpressionKind::Case { alternatives, .. } = &node.kind {
                    run |= alternatives.iter().flat_map(|alternative| &alternative.patterns).any(|pattern| {
                        matches!(&pattern.kind, PatternKind::Constructor { data, constructor, .. } if self.is(data, *constructor))
                    });
                }
            });
            run
        })
    }

    fn is_answer(&self, monotype: MonotypeId, monotypes: &Monotypes) -> bool {
        monotypes.same_without_causes(self.answer, monotype)
    }

    fn is_thunk(&self, monotype: MonotypeId, monotypes: &Monotypes) -> bool {
        monotypes.function_parts(monotype).is_some_and(|(argument, result)| {
            matches!(monotypes.get(argument), Monotype::Unit) && self.is_answer(result, monotypes)
        })
    }

    fn observed_by(
        &self,
        node: &Expression,
        runners: &FxHashSet<RunnerCase>,
        monotypes: &Monotypes,
    ) -> bool {
        match &node.kind {
            ExpressionKind::Case { scrutinees, alternatives } => {
                let run = RunnerCase {
                    address: node as *const Expression,
                    data: self.data.clone(),
                    constructor: self.constructor,
                };
                if runners.contains(&run) {
                    return false;
                }
                scrutinees.iter().any(|scrutinee| self.is_answer(scrutinee.monotype, monotypes))
                    || alternatives
                        .iter()
                        .any(|alternative| self.matched_in(alternative, monotypes))
            }
            ExpressionKind::Coerce(inner) => {
                let is_answer = |monotype| self.is_answer(monotype, monotypes);
                let touches = |monotype| mentions(monotype, &is_answer, monotypes);
                touches(inner.monotype) || touches(node.monotype)
            }
            ExpressionKind::Foreign { foreign: Foreign::Identity, .. } => false,
            ExpressionKind::Foreign { arguments, .. } => {
                self.is_answer(node.monotype, monotypes)
                    || arguments.iter().any(|argument| self.is_answer(argument.monotype, monotypes))
            }
            ExpressionKind::Let { bindings, body } => bindings.iter().any(|binding| {
                self.is_answer(binding.local.monotype, monotypes)
                    && !mentions_local(body, binding.local.id)
                    && !bindings.iter().any(|other| mentions_local(&other.value, binding.local.id))
            }),
            ExpressionKind::Lambda { parameters, body } => {
                self.discards(parameters, body, monotypes)
            }
            _ => false,
        }
    }

    fn discards(&self, parameters: &[Local], body: &Expression, monotypes: &Monotypes) -> bool {
        parameters.iter().any(|parameter| {
            self.is_answer(parameter.monotype, monotypes) && !mentions_local(body, parameter.id)
        })
    }

    fn matched_in(&self, alternative: &Alternative, monotypes: &Monotypes) -> bool {
        if alternative.patterns.iter().any(|pattern| self.matched_by(pattern)) {
            return true;
        }
        let Guarded::Guards(branches) = &alternative.body else { return false };
        branches.iter().flat_map(|branch| &branch.guards).any(|guard| match guard {
            Guard::Pattern { pattern, value } => {
                self.matched_by(pattern) || self.is_answer(value.monotype, monotypes)
            }
            Guard::Boolean(_) => false,
        })
    }

    fn matched_by(&self, pattern: &Pattern) -> bool {
        match &pattern.kind {
            PatternKind::Wildcard | PatternKind::Variable(_) | PatternKind::Literal(_) => false,
            PatternKind::Named { pattern, .. } => self.matched_by(pattern),
            PatternKind::Array(patterns) => patterns.iter().any(|pattern| self.matched_by(pattern)),
            PatternKind::Record(fields) => {
                fields.iter().any(|(_, pattern)| self.matched_by(pattern))
            }
            PatternKind::Constructor { data, arguments, .. } => {
                *data == self.data || arguments.iter().any(|pattern| self.matched_by(pattern))
            }
        }
    }

    fn performed_lifts(&self, functions: &[Function], monotypes: &Monotypes) -> Vec<usize> {
        let mut lifted = vec![];
        for function in functions {
            visit(&function.body, &mut |node| {
                if let ExpressionKind::Construct { data, constructor, arguments } = &node.kind
                    && *data == self.data
                    && *constructor != self.constructor
                    && let [action] = arguments.as_slice()
                    && matches!(monotypes.get(action.monotype), Monotype::Effect(thunk) if self.is_thunk(*thunk, monotypes))
                    && !lifted.contains(constructor)
                {
                    lifted.push(*constructor);
                }
            });
        }
        let runners = runners_of(functions, self, monotypes);
        if runners.is_empty() {
            return vec![];
        }
        let run_by_loops =
            runners.iter().all(|(runner, _)| run_by_tail_recursion(functions, *runner, monotypes));
        if !run_by_loops {
            return vec![];
        }
        lifted.retain(|&constructor| {
            runners
                .iter()
                .all(|(_, body)| performs_then_loops(body, &self.data, constructor, functions))
        });
        lifted
    }

    fn sole_bouncer(&self, functions: &[Function], monotypes: &Monotypes) -> Option<MonotypeId> {
        let mut bouncer = None;
        for function in functions {
            visit(&function.body, &mut |node| {
                if bouncer.is_none() && self.is_bouncer(node) {
                    bouncer = Some(node.monotype);
                }
            });
        }
        let bouncer = bouncer?;
        let is_bouncer_type = |monotype| monotypes.same_without_causes(bouncer, monotype);
        let mentions_bouncer = |monotype| mentions(monotype, &is_bouncer_type, monotypes);
        let made_elsewhere = functions.iter().any(|function| {
            let mut made = false;
            visit(&function.body, &mut |node| {
                made |= match &node.kind {
                    ExpressionKind::Lambda { .. } => {
                        is_bouncer_type(node.monotype) && !self.is_bouncer(node)
                    }
                    ExpressionKind::Apply { .. } | ExpressionKind::Function(_) => {
                        is_bouncer_type(node.monotype)
                    }
                    ExpressionKind::Coerce(inner) => {
                        mentions_bouncer(node.monotype) || mentions_bouncer(inner.monotype)
                    }
                    ExpressionKind::Foreign { foreign: Foreign::Identity, .. } => false,
                    ExpressionKind::Foreign { arguments, .. } => {
                        mentions_bouncer(node.monotype)
                            || arguments.iter().any(|argument| mentions_bouncer(argument.monotype))
                    }
                    _ => false,
                };
            });
            made
        });
        (!made_elsewhere).then_some(bouncer)
    }

    fn is_bouncer(&self, node: &Expression) -> bool {
        let ExpressionKind::Lambda { parameters, body } = &node.kind else { return false };
        let [parameter] = parameters.as_slice() else { return false };
        let ExpressionKind::Construct { data, constructor, arguments } = &body.kind else {
            return false;
        };
        self.is(data, *constructor)
            && matches!(arguments.as_slice(), [argument] if matches!(argument.kind, ExpressionKind::Local(id) if id == parameter.id))
    }
}

fn mentions(
    monotype: MonotypeId,
    found: &impl Fn(MonotypeId) -> bool,
    monotypes: &Monotypes,
) -> bool {
    if found(monotype) {
        return true;
    }
    match monotypes.function_parts(monotype) {
        Some((argument, result)) => {
            mentions(argument, found, monotypes) || mentions(result, found, monotypes)
        }
        None => false,
    }
}

fn candidate(node: &Expression, monotypes: &Monotypes) -> Option<Bounce> {
    let ExpressionKind::Construct { data, constructor, arguments } = &node.kind else {
        return None;
    };
    let [thunk] = arguments.as_slice() else { return None };
    let bounce = Bounce {
        data: data.clone(),
        constructor: *constructor,
        answer: node.monotype,
        bouncer: None,
        lifts: vec![],
    };
    let answers_data = match monotypes.get(node.monotype) {
        Monotype::Data(answer) | Monotype::Recursive(answer) => answer == data,
        _ => false,
    };
    (answers_data && bounce.is_thunk(thunk.monotype, monotypes)).then_some(bounce)
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct RunnerCase {
    address: *const Expression,
    data: DataType,
    constructor: usize,
}

fn runner_cases(
    functions: &[Function],
    candidates: &[Bounce],
    monotypes: &Monotypes,
) -> FxHashSet<RunnerCase> {
    let mut runners = FxHashSet::default();
    let mut note = |runner: Runner, parameters: &[Local], body: &Expression| {
        let [step] = parameters else { return };
        for bounce in candidates {
            if runs(bounce, runner, step, body, monotypes) {
                let address = body as *const Expression;
                runners.insert(RunnerCase {
                    address,
                    data: bounce.data.clone(),
                    constructor: bounce.constructor,
                });
            }
        }
    };
    for (index, function) in functions.iter().enumerate() {
        note(Runner::Function(FunctionId(index as u32)), &function.parameters, &function.body);
        visit(&function.body, &mut |node| {
            let ExpressionKind::Let { bindings, .. } = &node.kind else { return };
            for binding in bindings {
                if let ExpressionKind::Lambda { parameters, body } = &binding.value.kind {
                    note(Runner::Local(binding.local.id), parameters, body);
                }
            }
        });
    }
    runners
}

fn runners_of<'f>(
    functions: &'f [Function],
    bounce: &Bounce,
    monotypes: &Monotypes,
) -> Vec<(Runner, &'f Expression)> {
    let mut runners = vec![];
    for (index, function) in functions.iter().enumerate() {
        let runner = Runner::Function(FunctionId(index as u32));
        if let [step] = function.parameters.as_slice()
            && runs(bounce, runner, step, &function.body, monotypes)
        {
            runners.push((runner, &function.body));
        }
        let_runners(&function.body, bounce, monotypes, &mut runners);
    }
    runners
}

fn let_runners<'f>(
    expression: &'f Expression,
    bounce: &Bounce,
    monotypes: &Monotypes,
    runners: &mut Vec<(Runner, &'f Expression)>,
) {
    if let ExpressionKind::Let { bindings, .. } = &expression.kind {
        for binding in bindings {
            let runner = Runner::Local(binding.local.id);
            if let ExpressionKind::Lambda { parameters, body } = &binding.value.kind
                && let [step] = parameters.as_slice()
                && runs(bounce, runner, step, body, monotypes)
            {
                runners.push((runner, body));
            }
        }
    }
    crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
        let_runners(child, bounce, monotypes, runners)
    });
}

fn run_by_tail_recursion(functions: &[Function], runner: Runner, monotypes: &Monotypes) -> bool {
    let refers = |expression: &Expression| match (&expression.kind, runner) {
        (ExpressionKind::Local(id), Runner::Local(runner)) => *id == runner,
        (ExpressionKind::Function(id), Runner::Function(runner)) => *id == runner,
        _ => false,
    };
    let is_tail_recursion = |id: FunctionId| {
        let function = &functions[id.0 as usize];
        matches!(
            monotypes.function_spellings.get(&function.name),
            Some(crate::monomorphic::FunctionSpelling::Specialized { name, .. }) if name == "tailRecM"
        )
    };
    let (mut references, mut looped) = (0, 0);
    for function in functions {
        visit(&function.body, &mut |node| {
            if refers(node) {
                references += 1;
            }
            if let ExpressionKind::Apply { function, arguments } = &node.kind
                && let ExpressionKind::Function(id) = function.kind
                && is_tail_recursion(id)
                && arguments.first().is_some_and(refers)
                && matches!(monotypes.get(node.monotype), Monotype::Effect(_))
            {
                looped += 1;
            }
        });
    }
    looped > 0 && references == looped + 1
}

fn performs_then_loops(
    body: &Expression,
    data: &DataType,
    lift: usize,
    functions: &[Function],
) -> bool {
    let ExpressionKind::Case { alternatives, .. } = &body.kind else { return false };
    alternatives.iter().any(|alternative| {
        let [
            Pattern {
                kind: PatternKind::Constructor { data: matched, constructor, arguments },
                ..
            },
        ] = alternative.patterns.as_slice()
        else {
            return false;
        };
        let [Pattern { kind: PatternKind::Variable(action), .. }] = arguments.as_slice() else {
            return false;
        };
        let Guarded::Unconditional(performed) = &alternative.body else { return false };
        matched == data && *constructor == lift && maps_loop(performed, action.id, functions)
    })
}

fn maps_loop(performed: &Expression, action: LocalId, functions: &[Function]) -> bool {
    let arguments = match &performed.kind {
        ExpressionKind::Foreign { foreign: Foreign::EffectMap, arguments } => arguments,
        ExpressionKind::Apply { function, arguments } => {
            let ExpressionKind::Function(id) = function.kind else { return false };
            let mapping = &functions[id.0 as usize];
            let maps = matches!(
                (&mapping.parameters.as_slice(), &mapping.body.kind),
                ([first, second], ExpressionKind::Foreign { foreign: Foreign::EffectMap, arguments })
                    if matches!(arguments.as_slice(), [f, a]
                        if matches!(f.kind, ExpressionKind::Local(id) if id == first.id)
                            && matches!(a.kind, ExpressionKind::Local(id) if id == second.id))
            );
            if !maps {
                return false;
            }
            arguments
        }
        _ => return false,
    };
    let [looping, mapped] = arguments.as_slice() else { return false };
    let ExpressionKind::Lambda { parameters, body } = &looping.kind else { return false };
    let [result] = parameters.as_slice() else { return false };
    let loops = matches!(&body.kind, ExpressionKind::Construct { constructor: 0, arguments, .. }
        if matches!(arguments.as_slice(), [argument] if matches!(argument.kind, ExpressionKind::Local(id) if id == result.id)));
    loops && matches!(mapped.kind, ExpressionKind::Local(id) if id == action)
}

fn runs(
    bounce: &Bounce,
    runner: Runner,
    step: &Local,
    body: &Expression,
    monotypes: &Monotypes,
) -> bool {
    let ExpressionKind::Case { scrutinees, alternatives } = &body.kind else { return false };
    let [scrutinee] = scrutinees.as_slice() else { return false };
    let ExpressionKind::Apply { function, arguments } = &scrutinee.kind else { return false };
    let forces_step = matches!(function.kind, ExpressionKind::Local(id) if id == step.id)
        && matches!(arguments.as_slice(), [argument] if is_unit(argument));
    if !forces_step || !bounce.is_answer(scrutinee.monotype, monotypes) {
        return false;
    }
    let mut bounced = 0;
    for alternative in alternatives {
        let [pattern] = alternative.patterns.as_slice() else { return false };
        if let Guarded::Guards(_) = &alternative.body {
            return false;
        }
        match &pattern.kind {
            PatternKind::Constructor { data, constructor, arguments }
                if bounce.is(data, *constructor) =>
            {
                let [Pattern { kind: PatternKind::Variable(next), .. }] = arguments.as_slice()
                else {
                    return false;
                };
                let Guarded::Unconditional(continued) = &alternative.body else { return false };
                if !runs_again(continued, runner, next.id) {
                    return false;
                }
                bounced += 1;
            }
            PatternKind::Constructor { arguments, .. } => {
                if arguments.iter().any(|argument| bounce.matched_by(argument)) {
                    return false;
                }
            }
            PatternKind::Wildcard | PatternKind::Variable(_) => {}
            _ => return false,
        }
    }
    bounced == 1
}

fn runs_again(continued: &Expression, runner: Runner, next: LocalId) -> bool {
    let ExpressionKind::Apply { function, arguments } = &continued.kind else { return false };
    let calls_runner = match (&function.kind, runner) {
        (ExpressionKind::Local(id), Runner::Local(runner)) => *id == runner,
        (ExpressionKind::Function(id), Runner::Function(runner)) => *id == runner,
        _ => false,
    };
    calls_runner
        && matches!(arguments.as_slice(), [argument] if matches!(argument.kind, ExpressionKind::Local(id) if id == next))
}

fn is_unit(expression: &Expression) -> bool {
    matches!(
        expression.kind,
        ExpressionKind::Unit | ExpressionKind::Foreign { foreign: Foreign::Unit, .. }
    )
}

impl super::Simplifier<'_> {
    pub(super) fn bounces(&self, function: &Expression) -> bool {
        !self.whole.trampolines.is_empty()
            && crate::purity::is_trivial(function)
            && self.whole.trampolines.bounces_through(function.monotype, self.monotypes)
    }

    pub(super) fn lifted_in_place(
        &mut self,
        action: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let Monotype::Effect(thunk) = *self.monotypes.get(action.monotype) else {
            unreachable!("invariant violated: a lifted action is an effect")
        };
        let (unit, _) = self.monotypes.function_parts(thunk).expect("invariant violated: a thunk");
        let performed = ExpressionKind::Foreign {
            foreign: &Foreign::UnsafePerformEffect,
            arguments: vec![action],
        };
        let function = Box::new(Expression::new(performed, thunk));
        let arguments = vec![Expression::new(ExpressionKind::Unit, unit)];
        Expression::new(ExpressionKind::Apply { function, arguments }, monotype)
    }

    pub(super) fn bounced(&mut self, thunk: Expression, monotype: MonotypeId) -> Expression {
        let position = thunk.position;
        match thunk.kind {
            ExpressionKind::Lambda { parameters, body } if parameters.len() == 1 => {
                let unit = Expression::new(ExpressionKind::Unit, parameters[0].monotype);
                super::substitute(*body, parameters[0].id, &unit, self.monotypes)
            }
            kind => {
                let thunk = Expression { kind, monotype: thunk.monotype, position };
                let (argument, _) = self.monotypes.function_parts(thunk.monotype).expect("a thunk");
                let unit = Expression::new(ExpressionKind::Unit, argument);
                let kind =
                    ExpressionKind::Apply { function: Box::new(thunk), arguments: vec![unit] };
                Expression::new(kind, monotype)
            }
        }
    }

    pub(super) fn passed_on_to(
        &self,
        parameters: &[Local],
        body: &Expression,
        monotype: MonotypeId,
    ) -> Option<Expression> {
        if !self.whole.trampolines.answers(body.monotype, self.monotypes) {
            return None;
        }
        let ExpressionKind::Apply { function, arguments } = &body.kind else { return None };
        let ExpressionKind::Local(callee) = function.kind else { return None };
        let passed_on = arguments.len() == parameters.len()
            && arguments.iter().zip(parameters).all(|(argument, parameter)| {
                matches!(argument.kind, ExpressionKind::Local(id) if id == parameter.id)
                    || (matches!(self.monotypes.get(parameter.monotype), Monotype::Unit)
                        && is_unit(argument))
            });
        let bound_outside = !parameters.iter().any(|parameter| parameter.id == callee)
            && !self.recursive_scopes.contains(&callee);
        (passed_on
            && bound_outside
            && self.monotypes.same_without_causes(function.monotype, monotype))
        .then(|| function.as_ref().clone())
    }
}

struct Recursion<'r> {
    component: usize,
    component_of: &'r [usize],
    locals: Vec<LocalId>,
}

impl Recursion<'_> {
    fn reenters(&self, function: &Expression) -> bool {
        match function.kind {
            ExpressionKind::Function(id) => {
                self.component != usize::MAX && self.component_of[id.0 as usize] == self.component
            }
            ExpressionKind::Local(id) => self.locals.contains(&id),
            _ => false,
        }
    }
}

struct Bouncing<'b> {
    bounce: &'b Bounce,
    thunk: MonotypeId,
    unit: MonotypeId,
    next_local: &'b mut u32,
    monotypes: &'b Monotypes,
}

impl Bouncing<'_> {
    fn walk(&mut self, expression: &mut Expression, recursion: &Recursion, continued: bool) {
        if continued
            && let ExpressionKind::Apply { function, .. } = &expression.kind
            && recursion.reenters(function)
            && self.bounce.is_answer(expression.monotype, self.monotypes)
        {
            let placeholder = Expression::new(ExpressionKind::Unit, expression.monotype);
            let call = std::mem::replace(expression, placeholder);
            let ignored = Local::fresh(self.next_local, "ignored".into(), self.unit);
            let lambda = ExpressionKind::Lambda { parameters: vec![ignored], body: Box::new(call) };
            let thunk = Expression::new(lambda, self.thunk);
            let data = self.bounce.data.clone();
            let kind = ExpressionKind::Construct {
                data,
                constructor: self.bounce.constructor,
                arguments: vec![thunk],
            };
            *expression = Expression::new(kind, self.bounce.answer);
            return;
        }
        match &mut expression.kind {
            ExpressionKind::Lambda { body, .. } => self.walk(body, recursion, true),
            ExpressionKind::Let { bindings, body } if is_recursive_group(bindings) => {
                let mut inner = Recursion {
                    component: recursion.component,
                    component_of: recursion.component_of,
                    locals: recursion.locals.clone(),
                };
                inner.locals.extend(bindings.iter().map(|binding| binding.local.id));
                for binding in bindings.iter_mut() {
                    match &mut binding.value.kind {
                        ExpressionKind::Lambda { body, .. } => self.walk(body, &inner, continued),
                        _ => self.walk(&mut binding.value, &inner, continued),
                    }
                }
                self.walk(body, recursion, continued);
            }
            _ => {
                for_each_child_mut(expression, &mut |child| self.walk(child, recursion, continued))
            }
        }
    }
}
