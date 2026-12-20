use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use super::Simplifier;
use super::choice::operation;
use super::constants::int;
use super::traversals::snoc_appends;
use crate::foreign::{Comparison, Iteration, Operator};
use crate::monomorphic::traversal::{for_each_child, mentions_local, rename_local};
use crate::monomorphic::{Binding, Expression, ExpressionKind, Local, LocalId};
use crate::monotype::{Monotype, MonotypeId};

struct Continued {
    record: MonotypeId,
    instantiations: Vec<Instantiation>,
}

struct Instantiation {
    label: SmolStr,
    monotype: MonotypeId,
    parameters: Vec<MonotypeId>,
    answer: MonotypeId,
}

struct Looping {
    array: Local,
    length: MonotypeId,
    loops: Vec<Local>,
}

struct LeftStep {
    element: Local,
    leading: Vec<Binding>,
    instantiations: Vec<LeftInstantiation>,
}

struct LeftInstantiation {
    parameters: Vec<Local>,
    given: Vec<Expression>,
    answered: Vec<Local>,
    continuation: Expression,
}

impl Simplifier<'_> {
    pub(super) fn continued_fold(
        &mut self,
        iteration: Iteration,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Result<Expression, Vec<Expression>> {
        let Some(continued) = self.continued(monotype) else { return Err(arguments) };
        let Monotype::Array(element) = *self.monotypes.get(arguments[2].monotype) else {
            return Err(arguments);
        };
        match iteration {
            Iteration::FoldRight => Ok(self.continued_fold_right(arguments, element, &continued)),
            Iteration::FoldLeft => self.continued_fold_left(arguments, element, &continued),
            _ => Err(arguments),
        }
    }

    fn continued(&self, monotype: MonotypeId) -> Option<Continued> {
        if self.whole.trampolines.is_empty() || !self.monotypes.is_instantiated_record(monotype) {
            return None;
        }
        let Monotype::Record(fields) = self.monotypes.get(monotype) else { return None };
        let instantiations = fields.iter().map(|field| {
            let mut parameters = vec![];
            let mut answer = field.monotype;
            while let Some((parameter, result)) = self.monotypes.function_parts(answer) {
                parameters.push(parameter);
                answer = result;
            }
            let answers =
                !parameters.is_empty() && self.whole.trampolines.answers(answer, self.monotypes);
            answers.then(|| Instantiation {
                label: field.label.clone(),
                monotype: field.monotype,
                parameters,
                answer,
            })
        });
        let instantiations: Option<Vec<Instantiation>> = instantiations.collect();
        let instantiations = instantiations.filter(|instantiations| !instantiations.is_empty())?;
        Some(Continued { record: monotype, instantiations })
    }

    fn continued_fold_right(
        &mut self,
        arguments: Vec<Expression>,
        element: MonotypeId,
        continued: &Continued,
    ) -> Expression {
        let [step, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let looping = self.looping(&array, continued);
        let mut functions = vec![];
        for (position, instantiation) in continued.instantiations.iter().enumerate() {
            let index = self.named_local("index", looping.length);
            let parameters = self.instantiation_parameters(instantiation);
            let rest = self.continued_from(&looping, continued, looping.next(&index));
            let read = looping.element(&index, element);
            let step = self.copied(&step);
            let stepped =
                ExpressionKind::Apply { function: Box::new(step), arguments: vec![read, rest] };
            let stepped = Expression::new(stepped, continued.record);
            let given: Vec<Expression> = parameters.iter().map(Local::expression).collect();
            let stepped = instantiation.run(stepped, given.clone());
            let finished = instantiation.run(self.copied(&initial), given);
            let body = looping.within_bounds(&index, stepped, finished, instantiation, self);
            let parameters = std::iter::once(index).chain(parameters).collect();
            let function = ExpressionKind::Lambda { parameters, body: Box::new(body) };
            let function = Expression::new(function, looping.loops[position].monotype);
            functions.push(function);
        }
        let start = int(0, looping.length);
        let started = self.continued_from(&looping, continued, start);
        let folded = looping.bound(array, functions, started, continued.record);
        self.expression(folded)
    }

    fn continued_fold_left(
        &mut self,
        arguments: Vec<Expression>,
        element: MonotypeId,
        continued: &Continued,
    ) -> Result<Expression, Vec<Expression>> {
        let Some(step) = LeftStep::of(&arguments[0], continued) else { return Err(arguments) };
        let [_, initial, array] = <[Expression; 3]>::try_from(arguments)
            .unwrap_or_else(|_| unreachable!("invariant violated: a fold has three arguments"));
        let looping = self.looping(&array, continued);
        let mut fields = vec![];
        for (position, (instantiation, left)) in
            continued.instantiations.iter().zip(step.instantiations).enumerate()
        {
            let LeftInstantiation { parameters, given, answered, continuation } = left;
            let continuation = match step.leading.is_empty() {
                true => continuation,
                false => {
                    let bindings = step.leading.clone();
                    let kind = ExpressionKind::Let { bindings, body: Box::new(continuation) };
                    Expression::new(kind, instantiation.answer)
                }
            };
            let mut continuation = match position {
                0 => continuation,
                _ => self.copied(&continuation),
            };
            let function = &looping.loops[position];
            let index = self.named_local("index", looping.length);
            let read = self.fresh(&step.element);
            rename_local(&mut continuation, step.element.id, read.id);
            let done = parameters.last().expect("invariant violated: a continuation").clone();
            let next = self.fresh(&done);
            rename_local(&mut continuation, done.id, next.id);
            let next_parameters: Vec<Local> =
                answered.iter().map(|local| self.fresh(local)).collect();
            let next_answer =
                looping.call(function, looping.next(&index), &next_parameters, instantiation);
            let next_value =
                ExpressionKind::Lambda { parameters: next_parameters, body: Box::new(next_answer) };
            let bindings = vec![
                Binding { local: read, value: looping.element(&index, element) },
                Binding { local: next, value: Expression::new(next_value, done.monotype) },
            ];
            let stepped = ExpressionKind::Let { bindings, body: Box::new(continuation) };
            let stepped = Expression::new(stepped, instantiation.answer);
            let answers = answered.iter().map(Local::expression).collect();
            let finished =
                ExpressionKind::Apply { function: Box::new(done.expression()), arguments: answers };
            let finished = Expression::new(finished, instantiation.answer);
            let body = looping.within_bounds(&index, stepped, finished, instantiation, self);
            let loop_parameters = std::iter::once(index).chain(answered.iter().cloned()).collect();
            let value =
                ExpressionKind::Lambda { parameters: loop_parameters, body: Box::new(body) };
            let value = Expression::new(value, function.monotype);
            let start_parameters: Vec<Local> =
                answered.iter().map(|local| self.fresh(local)).collect();
            let start = int(0, looping.length);
            let started = looping.call(function, start, &start_parameters, instantiation);
            let started =
                ExpressionKind::Lambda { parameters: start_parameters, body: Box::new(started) };
            let mut arguments = given;
            arguments.push(Expression::new(started, done.monotype));
            let run = instantiation.run(self.copied(&initial), arguments);
            let bindings = vec![Binding { local: function.clone(), value }];
            let run = ExpressionKind::Let { bindings, body: Box::new(run) };
            let run = Expression::new(run, instantiation.answer);
            let lambda = ExpressionKind::Lambda { parameters, body: Box::new(run) };
            fields.push((
                instantiation.label.clone(),
                Expression::new(lambda, instantiation.monotype),
            ));
        }
        let instantiated = Expression::new(ExpressionKind::Record(fields), continued.record);
        let bindings = vec![Binding { local: looping.array.clone(), value: array }];
        let folded = ExpressionKind::Let { bindings, body: Box::new(instantiated) };
        Ok(self.expression(Expression::new(folded, continued.record)))
    }

    fn continued_from(
        &mut self,
        looping: &Looping,
        continued: &Continued,
        index: Expression,
    ) -> Expression {
        let fields =
            continued.instantiations.iter().zip(&looping.loops).map(|(instantiation, function)| {
                let parameters = self.instantiation_parameters(instantiation);
                let call = looping.call(function, index.clone(), &parameters, instantiation);
                let lambda = ExpressionKind::Lambda { parameters, body: Box::new(call) };
                (instantiation.label.clone(), Expression::new(lambda, instantiation.monotype))
            });
        let fields = fields.collect();
        Expression::new(ExpressionKind::Record(fields), continued.record)
    }

    pub(super) fn append_to_owned_arrays(&self, bindings: &mut [Binding]) {
        if self.appenders.is_empty() {
            return;
        }
        for binding in bindings {
            let ExpressionKind::Lambda { parameters, body } = &mut binding.value.kind else {
                continue;
            };
            let owned: Vec<LocalId> = parameters
                .iter()
                .filter(|parameter| {
                    matches!(self.monotypes.get(parameter.monotype), Monotype::Array(_))
                })
                .filter(|parameter| !mentioned_under_lambda(body, parameter.id))
                .map(|parameter| parameter.id)
                .collect();
            if owned.is_empty() {
                continue;
            }
            let carried = |values: &Expression| {
                matches!(values.kind, ExpressionKind::Local(id) if owned.contains(&id))
                    .then(|| values.clone())
            };
            snoc_appends(body, &self.appenders, &carried);
        }
    }

    fn instantiation_parameters(&mut self, instantiation: &Instantiation) -> Vec<Local> {
        let parameters = instantiation.parameters.iter().map(|&monotype| {
            let name = self.monotypes.value_name(monotype);
            self.named_local(&name, monotype)
        });
        parameters.collect()
    }

    fn copied(&mut self, expression: &Expression) -> Expression {
        let mut copy = expression.clone();
        self.rename(&mut copy, &mut FxHashMap::default());
        copy
    }

    fn looping(&mut self, array: &Expression, continued: &Continued) -> Looping {
        let length = self.monotypes.intern_shared(Monotype::Int);
        let loops = continued.instantiations.iter().map(|instantiation| {
            let parameters = instantiation.parameters.iter().rev();
            let function = parameters.fold(instantiation.answer, |result, &parameter| {
                self.monotypes.function_shared(parameter, result)
            });
            let function = self.monotypes.function_shared(length, function);
            self.named_local("loop", function)
        });
        let loops = loops.collect();
        Looping { array: self.named_local("array", array.monotype), length, loops }
    }
}

impl Instantiation {
    fn run(&self, computation: Expression, arguments: Vec<Expression>) -> Expression {
        let label = self.label.clone();
        let read = ExpressionKind::Access { record: Box::new(computation), label };
        let read = Expression::new(read, self.monotype);
        let kind = ExpressionKind::Apply { function: Box::new(read), arguments };
        Expression::new(kind, self.answer)
    }
}

impl Looping {
    fn call(
        &self,
        function: &Local,
        index: Expression,
        parameters: &[Local],
        instantiation: &Instantiation,
    ) -> Expression {
        let arguments = std::iter::once(index).chain(parameters.iter().map(Local::expression));
        let function = Box::new(function.expression());
        let kind = ExpressionKind::Apply { function, arguments: arguments.collect() };
        Expression::new(kind, instantiation.answer)
    }

    fn next(&self, index: &Local) -> Expression {
        let one = int(1, self.length);
        operation(Operator::IntAdd, vec![index.expression(), one], self.length)
    }

    fn element(&self, index: &Local, element: MonotypeId) -> Expression {
        let arguments = vec![self.array.expression(), index.expression()];
        operation(Operator::ArrayIndex, arguments, element)
    }

    fn within_bounds(
        &self,
        index: &Local,
        stepped: Expression,
        finished: Expression,
        instantiation: &Instantiation,
        simplifier: &Simplifier<'_>,
    ) -> Expression {
        let boolean = simplifier.monotypes.intern_shared(Monotype::Boolean);
        let length = operation(Operator::ArrayLength, vec![self.array.expression()], self.length);
        let arguments = vec![index.expression(), length];
        let within = operation(Operator::Compare(Comparison::LessThan), arguments, boolean);
        let kind = ExpressionKind::If {
            condition: Box::new(within),
            then: Box::new(stepped),
            otherwise: Box::new(finished),
        };
        Expression::new(kind, instantiation.answer)
    }

    fn bound(
        &self,
        array: Expression,
        functions: Vec<Expression>,
        started: Expression,
        record: MonotypeId,
    ) -> Expression {
        let loops = self.loops.iter().cloned().zip(functions);
        let loops = loops.map(|(local, value)| Binding { local, value }).collect();
        let looped = ExpressionKind::Let { bindings: loops, body: Box::new(started) };
        let looped = Expression::new(looped, record);
        let bindings = vec![Binding { local: self.array.clone(), value: array }];
        let kind = ExpressionKind::Let { bindings, body: Box::new(looped) };
        Expression::new(kind, record)
    }
}

impl LeftStep {
    fn of(step: &Expression, continued: &Continued) -> Option<LeftStep> {
        let ExpressionKind::Lambda { parameters, body } = &step.kind else { return None };
        let (accumulator, element, built) = match (parameters.as_slice(), &body.kind) {
            ([accumulator, element], _) => (accumulator, element, body.as_ref()),
            ([accumulator], ExpressionKind::Lambda { parameters, body }) => {
                let [element] = parameters.as_slice() else { return None };
                (accumulator, element, body.as_ref())
            }
            _ => return None,
        };
        let (leading, built) = match &built.kind {
            ExpressionKind::Let { bindings, body } => (bindings.clone(), body.as_ref()),
            _ => (vec![], built),
        };
        if leading.iter().any(|binding| mentions_local(&binding.value, accumulator.id)) {
            return None;
        }
        let ExpressionKind::Record(fields) = &built.kind else { return None };
        if fields.len() != continued.instantiations.len() {
            return None;
        }
        let instantiations = continued.instantiations.iter().map(|instantiation| {
            let (_, value) = fields.iter().find(|(label, _)| *label == instantiation.label)?;
            LeftInstantiation::of(value, accumulator, instantiation)
        });
        let instantiations: Option<Vec<LeftInstantiation>> = instantiations.collect();
        Some(LeftStep { element: element.clone(), leading, instantiations: instantiations? })
    }
}

impl LeftInstantiation {
    fn of(
        value: &Expression,
        accumulator: &Local,
        instantiation: &Instantiation,
    ) -> Option<LeftInstantiation> {
        let ExpressionKind::Lambda { parameters, body } = &value.kind else { return None };
        let (leading, body) = match &body.kind {
            ExpressionKind::Let { bindings, body } => (bindings.clone(), body.as_ref()),
            _ => (vec![], body.as_ref()),
        };
        if leading.iter().any(|binding| mentions_local(&binding.value, accumulator.id)) {
            return None;
        }
        let ExpressionKind::Apply { function, arguments } = &body.kind else { return None };
        let ExpressionKind::Access { record, label } = &function.kind else { return None };
        let reads_accumulator =
            matches!(record.kind, ExpressionKind::Local(id) if id == accumulator.id);
        let (last, given) = arguments.split_last()?;
        let ExpressionKind::Lambda { parameters: answered, body: continuation } = &last.kind else {
            return None;
        };
        let passed_on = given.len() + 1 == parameters.len()
            && given.iter().zip(parameters).all(|(argument, parameter)| {
                matches!(argument.kind, ExpressionKind::Local(id) if id == parameter.id)
            });
        let fits = *label == instantiation.label
            && reads_accumulator
            && passed_on
            && parameters.len() == instantiation.parameters.len()
            && !mentions_local(continuation, accumulator.id);
        let continuation = match leading.is_empty() {
            true => continuation.as_ref().clone(),
            false => {
                let monotype = continuation.monotype;
                let kind = ExpressionKind::Let { bindings: leading, body: continuation.clone() };
                Expression::new(kind, monotype)
            }
        };
        let shadowed = given
            .iter()
            .any(|argument| answered.iter().any(|local| mentions_local(argument, local.id)));
        (fits && !shadowed).then(|| LeftInstantiation {
            parameters: parameters.clone(),
            given: given.to_vec(),
            answered: answered.clone(),
            continuation,
        })
    }
}

fn mentioned_under_lambda(expression: &Expression, local: LocalId) -> bool {
    match &expression.kind {
        ExpressionKind::Lambda { body, .. } => mentions_local(body, local),
        _ => {
            let mut mentioned = false;
            for_each_child(expression, &mut |child| {
                mentioned = mentioned || mentioned_under_lambda(child, local)
            });
            mentioned
        }
    }
}
