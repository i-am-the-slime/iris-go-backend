use rustc_hash::FxHashMap;
use smol_str::{SmolStr, format_smolstr};

use crate::graph::strongly_connected;
use crate::monomorphic::traversal::{
    for_each_child_mut, mentions_local, reference_graph, rename_local,
};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Guard, Guarded,
    Local, LocalId,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::purity::is_discardable;

use super::trampolines::Trampolines;

pub(super) fn answer_continuations_directly(
    functions: &mut Vec<Function>,
    monotypes: &mut Monotypes,
    next_local: &mut u32,
    trampolines: &Trampolines,
) {
    let references = reference_graph(functions);
    let mut answered = FxHashMap::default();
    for component in strongly_connected(&references) {
        for &index in &component {
            if !answered.is_empty() {
                call_directly(&mut functions[index].body, &answered);
            }
        }
        for index in component {
            let called_directly = trampolines.answers(functions[index].result, monotypes);
            let id = FunctionId(index as u32);
            let Some(continued) = Continued::of(&functions[index], id, monotypes, called_directly)
            else {
                continue;
            };
            let direct = FunctionId(functions.len() as u32);
            let made = continued.split(&mut functions[index], direct, monotypes, next_local);
            let direct_monotype =
                made.parameters.iter().rev().fold(made.result, |result, parameter| {
                    monotypes.function(parameter.monotype, result)
                });
            functions.push(made);
            if called_directly {
                answered.insert(
                    FunctionId(index as u32),
                    continued.direct_call(direct, direct_monotype),
                );
            }
        }
    }
}

struct Continued {
    function: FunctionId,
    arity: usize,
    position: usize,
    continuation: LocalId,
    given: Vec<MonotypeId>,
    kept: usize,
    answer: MonotypeId,
}

struct DirectCall {
    direct: FunctionId,
    direct_monotype: MonotypeId,
    arity: usize,
    position: usize,
    given: Vec<MonotypeId>,
    kept: usize,
    answer: MonotypeId,
}

#[derive(Default)]
struct Uses {
    answers: bool,
    continues: bool,
}

impl Continued {
    fn of(
        function: &Function,
        id: FunctionId,
        monotypes: &mut Monotypes,
        called_directly: bool,
    ) -> Option<Continued> {
        if matches!(monotypes.get(function.result), Monotype::Effect(_)) {
            return None;
        }
        function.parameters.iter().enumerate().find_map(|(position, parameter)| {
            let mut given = vec![];
            let mut result = parameter.monotype;
            while !monotypes.same_without_causes(result, function.result) {
                let (argument, rest) = monotypes.function_parts(result)?;
                given.push(argument);
                result = rest;
            }
            let kept: Vec<usize> = (0..given.len())
                .filter(|&index| !matches!(monotypes.get(given[index]), Monotype::Unit))
                .collect();
            if given.is_empty() || kept.len() > 1 {
                return None;
            }
            let kept = kept.first().copied().unwrap_or(0);
            let continued = Continued {
                function: id,
                arity: function.parameters.len(),
                position,
                continuation: parameter.id,
                answer: given[kept],
                given,
                kept,
            };
            let mut uses = Uses::default();
            let answered = continued.answers_through(&function.body, &mut uses)
                && uses.answers
                && (uses.continues || called_directly);
            answered.then_some(continued)
        })
    }

    fn direct_call(&self, direct: FunctionId, direct_monotype: MonotypeId) -> DirectCall {
        DirectCall {
            direct,
            direct_monotype,
            arity: self.arity,
            position: self.position,
            given: self.given.clone(),
            kept: self.kept,
            answer: self.answer,
        }
    }

    fn clean(&self, expression: &Expression) -> bool {
        !mentions_local(expression, self.continuation)
    }

    fn answers_through(&self, expression: &Expression, uses: &mut Uses) -> bool {
        match &expression.kind {
            ExpressionKind::Apply { function, arguments } => match function.kind {
                ExpressionKind::Local(local) if local == self.continuation => {
                    uses.answers = true;
                    arguments.len() == self.given.len()
                        && arguments.iter().enumerate().all(|(index, argument)| {
                            self.clean(argument) && (index == self.kept || is_discardable(argument))
                        })
                }
                ExpressionKind::Function(id) if id == self.function => {
                    arguments.len() == self.arity
                        && arguments.iter().enumerate().all(|(position, argument)| {
                            position == self.position || self.clean(argument)
                        })
                        && self.continues_with(&arguments[self.position], uses)
                }
                _ => false,
            },
            ExpressionKind::If { condition, then, otherwise } => {
                self.clean(condition)
                    && self.answers_through(then, uses)
                    && self.answers_through(otherwise, uses)
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                scrutinees.iter().all(|scrutinee| self.clean(scrutinee))
                    && alternatives
                        .iter()
                        .all(|alternative| self.guarded_answers_through(&alternative.body, uses))
            }
            ExpressionKind::Let { bindings, body } => {
                bindings.iter().all(|binding| self.clean(&binding.value))
                    && self.answers_through(body, uses)
            }
            ExpressionKind::Fail(_) => true,
            _ => false,
        }
    }

    fn guarded_answers_through(&self, guarded: &Guarded, uses: &mut Uses) -> bool {
        match guarded {
            Guarded::Unconditional(body) => self.answers_through(body, uses),
            Guarded::Guards(branches) => branches.iter().all(|branch| {
                branch.guards.iter().all(|guard| match guard {
                    Guard::Boolean(condition) => self.clean(condition),
                    Guard::Pattern { value, .. } => self.clean(value),
                }) && self.answers_through(&branch.body, uses)
            }),
        }
    }

    fn continues_with(&self, continuation: &Expression, uses: &mut Uses) -> bool {
        match &continuation.kind {
            ExpressionKind::Local(local) => *local == self.continuation,
            ExpressionKind::Lambda { parameters, body } => {
                uses.continues = true;
                parameters.len() == self.given.len()
                    && parameters[self.kept].monotype == self.answer
                    && self.answers_through(body, uses)
            }
            _ => false,
        }
    }

    fn split(
        &self,
        original: &mut Function,
        direct: FunctionId,
        monotypes: &mut Monotypes,
        next_local: &mut u32,
    ) -> Function {
        let mut parameters = original.parameters.clone();
        let continuation = parameters.remove(self.position);
        let direct_monotype = parameters
            .iter()
            .rev()
            .fold(self.answer, |result, parameter| monotypes.function(parameter.monotype, result));
        let direct_function = Expression::new(ExpressionKind::Function(direct), direct_monotype);
        let unanswered = Expression::new(ExpressionKind::Fail(SmolStr::default()), original.result);
        let body = std::mem::replace(&mut original.body, unanswered);
        let mut body = self.answered(body, &direct_function);
        let fresh: Vec<Local> = parameters
            .iter()
            .map(|parameter| Local::fresh(next_local, parameter.name.clone(), parameter.monotype))
            .collect();
        for (parameter, renamed) in parameters.iter().zip(&fresh) {
            rename_local(&mut body, parameter.id, renamed.id);
        }
        let arguments = parameters.iter().map(Local::expression).collect();
        let function = Box::new(direct_function);
        let answer = Expression::new(ExpressionKind::Apply { function, arguments }, self.answer);
        original.body = continued_with(
            continuation.expression(),
            answer,
            &self.given,
            self.kept,
            original.result,
        );
        let name = format_smolstr!("{}Direct", original.name);
        let spelling =
            FunctionSpelling::Lifted { parent: original.name.clone(), local: "Direct".into() };
        monotypes.function_spellings.entry(name.clone()).or_insert(spelling);
        Function {
            name,
            origin: original.origin,
            parameters: fresh,
            result: self.answer,
            body,
            position: original.position,
            on_first_use: false,
        }
    }

    fn answered(&self, expression: Expression, direct: &Expression) -> Expression {
        let Expression { kind, position, .. } = expression;
        let kind = match kind {
            ExpressionKind::Apply { function, mut arguments } => match function.kind {
                ExpressionKind::Local(_) => return arguments.swap_remove(self.kept),
                _ => {
                    let continuation = arguments.remove(self.position);
                    let function = Box::new(direct.clone());
                    let call = Expression {
                        kind: ExpressionKind::Apply { function, arguments },
                        monotype: self.answer,
                        position,
                    };
                    let ExpressionKind::Lambda { parameters, body } = continuation.kind else {
                        return call;
                    };
                    let bindings = answer_bindings(parameters, call, self.kept);
                    ExpressionKind::Let { bindings, body: Box::new(self.answered(*body, direct)) }
                }
            },
            ExpressionKind::If { condition, then, otherwise } => ExpressionKind::If {
                condition,
                then: Box::new(self.answered(*then, direct)),
                otherwise: Box::new(self.answered(*otherwise, direct)),
            },
            ExpressionKind::Case { scrutinees, mut alternatives } => {
                for alternative in &mut alternatives {
                    self.answer_guarded(&mut alternative.body, direct);
                }
                ExpressionKind::Case { scrutinees, alternatives }
            }
            ExpressionKind::Let { bindings, body } => {
                ExpressionKind::Let { bindings, body: Box::new(self.answered(*body, direct)) }
            }
            kind => kind,
        };
        Expression { kind, monotype: self.answer, position }
    }

    fn answer_guarded(&self, guarded: &mut Guarded, direct: &Expression) {
        let answer = |body: &mut Expression| {
            let unanswered = Expression::new(ExpressionKind::Fail(SmolStr::default()), self.answer);
            let taken = std::mem::replace(body, unanswered);
            *body = self.answered(taken, direct);
        };
        match guarded {
            Guarded::Unconditional(body) => answer(body),
            Guarded::Guards(branches) => {
                branches.iter_mut().for_each(|branch| answer(&mut branch.body))
            }
        }
    }
}

fn continued_with(
    continuation: Expression,
    answer: Expression,
    given: &[MonotypeId],
    kept: usize,
    result: MonotypeId,
) -> Expression {
    let mut answer = Some(answer);
    let arguments = given.iter().enumerate().map(|(index, &monotype)| match index == kept {
        true => answer.take().expect("invariant violated: one answer"),
        false => Expression::new(ExpressionKind::Unit, monotype),
    });
    let function = Box::new(continuation);
    Expression::new(ExpressionKind::Apply { function, arguments: arguments.collect() }, result)
}

fn answer_bindings(parameters: Vec<Local>, call: Expression, kept: usize) -> Vec<Binding> {
    let mut call = Some(call);
    let bindings = parameters.into_iter().enumerate().map(|(index, local)| {
        let value = match index == kept {
            true => call.take().expect("invariant violated: one answer"),
            false => Expression::new(ExpressionKind::Unit, local.monotype),
        };
        Binding { local, value }
    });
    bindings.collect()
}

fn call_directly(expression: &mut Expression, answered: &FxHashMap<FunctionId, DirectCall>) {
    for_each_child_mut(expression, &mut |child| call_directly(child, answered));
    let ExpressionKind::Apply { function, arguments } = &mut expression.kind else { return };
    let ExpressionKind::Function(id) = function.kind else { return };
    let Some(call) = answered.get(&id) else { return };
    if arguments.len() != call.arity {
        return;
    }
    let mut arguments = std::mem::take(arguments);
    let continuation = arguments.remove(call.position);
    let function =
        Box::new(Expression::new(ExpressionKind::Function(call.direct), call.direct_monotype));
    let direct = Expression::new(ExpressionKind::Apply { function, arguments }, call.answer);
    let result = expression.monotype;
    *expression = match continuation.kind {
        ExpressionKind::Lambda { parameters, body } if parameters.len() == call.given.len() => {
            let bindings = answer_bindings(parameters, direct, call.kept);
            Expression::new(ExpressionKind::Let { bindings, body }, result)
        }
        kind => {
            let continuation = Expression::new(kind, continuation.monotype);
            continued_with(continuation, direct, &call.given, call.kept, result)
        }
    }
    .replacing(expression.position);
}
