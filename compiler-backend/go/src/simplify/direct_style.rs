use smol_str::{SmolStr, format_smolstr};

use crate::monomorphic::traversal::{mentions_local, rename_local};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Guard, Guarded,
    Local, LocalId,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

pub(super) fn answer_continuations_directly(
    functions: &mut Vec<Function>,
    monotypes: &mut Monotypes,
    next_local: &mut u32,
) {
    for index in 0..functions.len() {
        let Some(continued) = Continued::of(&functions[index], FunctionId(index as u32), monotypes)
        else {
            continue;
        };
        let direct = FunctionId(functions.len() as u32);
        let made = continued.split(&mut functions[index], direct, monotypes, next_local);
        functions.push(made);
    }
}

struct Continued {
    function: FunctionId,
    arity: usize,
    position: usize,
    continuation: LocalId,
    answer: MonotypeId,
}

#[derive(Default)]
struct Uses {
    answers: bool,
    continues: bool,
}

impl Continued {
    fn of(function: &Function, id: FunctionId, monotypes: &Monotypes) -> Option<Continued> {
        if matches!(monotypes.get(function.result), Monotype::Effect(_)) {
            return None;
        }
        function.parameters.iter().enumerate().find_map(|(position, parameter)| {
            let (answer, result) = monotypes.function_parts(parameter.monotype)?;
            let continued = Continued {
                function: id,
                arity: function.parameters.len(),
                position,
                continuation: parameter.id,
                answer,
            };
            let mut uses = Uses::default();
            let answered = result == function.result
                && continued.answers_through(&function.body, &mut uses)
                && uses.answers
                && uses.continues;
            answered.then_some(continued)
        })
    }

    fn clean(&self, expression: &Expression) -> bool {
        !mentions_local(expression, self.continuation)
    }

    fn answers_through(&self, expression: &Expression, uses: &mut Uses) -> bool {
        match &expression.kind {
            ExpressionKind::Apply { function, arguments } => match function.kind {
                ExpressionKind::Local(local) if local == self.continuation => {
                    uses.answers = true;
                    matches!(arguments.as_slice(), [answer] if self.clean(answer))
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
                matches!(parameters.as_slice(), [parameter] if parameter.monotype == self.answer)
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
        let function = Box::new(continuation.expression());
        let arguments = vec![answer];
        original.body =
            Expression::new(ExpressionKind::Apply { function, arguments }, original.result);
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
                ExpressionKind::Local(_) => {
                    return arguments.pop().expect("invariant violated: an answer without a value");
                }
                _ => {
                    let continuation = arguments.remove(self.position);
                    let function = Box::new(direct.clone());
                    let call = Expression {
                        kind: ExpressionKind::Apply { function, arguments },
                        monotype: self.answer,
                        position,
                    };
                    let ExpressionKind::Lambda { mut parameters, body } = continuation.kind else {
                        return call;
                    };
                    let local =
                        parameters.pop().expect("invariant violated: a lambda without a parameter");
                    let bindings = vec![Binding { local, value: call }];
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
