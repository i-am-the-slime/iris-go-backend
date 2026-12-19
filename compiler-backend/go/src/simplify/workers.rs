use rustc_hash::FxHashMap;
use smol_str::{SmolStr, format_smolstr};

use crate::monomorphic::traversal::{for_each_child_mut, rename_local};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Guard, Guarded, Local,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::naming::is_vague;
use crate::purity::is_cheap;

pub(super) fn call_instantiation_workers(
    functions: &mut Vec<Function>,
    monotypes: &mut Monotypes,
    next_local: &mut u32,
) {
    let mut workers = FxHashMap::default();
    for index in 0..functions.len() {
        let Some(answer) = Answer::of(&functions[index], monotypes) else { continue };
        let worker = FunctionId(functions.len() as u32);
        let made = answer.split(&mut functions[index], worker, monotypes, next_local);
        let monotype = function_monotype(&made, monotypes);
        functions.push(made);
        let call = WorkerCall {
            worker,
            monotype,
            label: answer.label,
            given: functions[index].parameters.len(),
            taken: answer.parameters.len(),
        };
        workers.insert(FunctionId(index as u32), call);
    }
    if workers.is_empty() {
        return;
    }
    for function in functions.iter_mut() {
        call_workers(&mut function.body, &workers);
    }
}

fn function_monotype(function: &Function, monotypes: &mut Monotypes) -> MonotypeId {
    let parameters = function.parameters.iter().rev();
    parameters
        .fold(function.result, |result, parameter| monotypes.function(parameter.monotype, result))
}

struct WorkerCall {
    worker: FunctionId,
    monotype: MonotypeId,
    label: SmolStr,
    given: usize,
    taken: usize,
}

struct Answer {
    record: MonotypeId,
    instantiation: MonotypeId,
    label: SmolStr,
    parameters: Vec<Local>,
    result: MonotypeId,
}

impl Answer {
    fn of(function: &Function, monotypes: &Monotypes) -> Option<Answer> {
        if function.on_first_use || !monotypes.is_instantiated_record(function.result) {
            return None;
        }
        let Monotype::Record(fields) = monotypes.get(function.result) else { return None };
        let [field] = fields.as_ref() else { return None };
        let mut answer = None;
        let answered = answers_lambdas(&function.body, &field.label, &mut answer);
        let (parameters, result) = answer?;
        answered.then(|| Answer {
            record: function.result,
            instantiation: field.monotype,
            label: field.label.clone(),
            parameters,
            result,
        })
    }

    fn split(
        &self,
        original: &mut Function,
        worker: FunctionId,
        monotypes: &mut Monotypes,
        next_local: &mut u32,
    ) -> Function {
        let taken = self.fresh(&self.parameters, next_local);
        let placeholder = Expression::new(ExpressionKind::Unit, original.result);
        let body = std::mem::replace(&mut original.body, placeholder);
        let body = self.applied(body, &taken);
        let given = self.fresh(&original.parameters, next_local);
        let lambda_parameters = self.fresh(&self.parameters, next_local);
        let mut parameters = std::mem::replace(&mut original.parameters, given.clone());
        let mut worker_monotype = self.result;
        for parameter in parameters.iter().chain(&taken).rev() {
            worker_monotype = monotypes.function(parameter.monotype, worker_monotype);
        }
        let arguments = given.iter().chain(&lambda_parameters).map(Local::expression).collect();
        let function = Box::new(Expression::new(ExpressionKind::Function(worker), worker_monotype));
        let call = Expression::new(ExpressionKind::Apply { function, arguments }, self.result);
        let lambda_monotype = lambda_parameters
            .iter()
            .rev()
            .fold(self.result, |result, parameter| monotypes.function(parameter.monotype, result));
        let lambda = ExpressionKind::Lambda { parameters: lambda_parameters, body: Box::new(call) };
        let lambda = Expression::new(lambda, lambda_monotype);
        let record = ExpressionKind::Record(vec![(self.label.clone(), lambda)]);
        original.body = Expression::new(record, self.record);
        parameters.extend(taken);
        let name = format_smolstr!("{}Run", original.name);
        let spelling =
            FunctionSpelling::Lifted { parent: original.name.clone(), local: "Run".into() };
        monotypes.function_spellings.entry(name.clone()).or_insert(spelling);
        Function {
            name,
            origin: original.origin,
            parameters,
            result: self.result,
            body,
            position: original.position,
            on_first_use: false,
        }
    }

    fn fresh(&self, parameters: &[Local], next_local: &mut u32) -> Vec<Local> {
        let fresh = parameters
            .iter()
            .map(|parameter| Local::fresh(next_local, parameter.name.clone(), parameter.monotype));
        fresh.collect()
    }

    fn applied(&self, expression: Expression, taken: &[Local]) -> Expression {
        let Expression { kind, monotype, position } = expression;
        let kind = match kind {
            ExpressionKind::Record(mut fields) if monotype == self.record => {
                let (_, value) = fields.pop().expect("invariant violated: an instantiation");
                match value.kind {
                    ExpressionKind::Lambda { parameters, mut body } => {
                        for (parameter, taken) in parameters.iter().zip(taken) {
                            rename_local(&mut body, parameter.id, taken.id);
                        }
                        return *body;
                    }
                    kind => {
                        let value = Expression { kind, monotype: value.monotype, position };
                        self.apply_instantiation(value, taken)
                    }
                }
            }
            ExpressionKind::Let { bindings, body } => {
                ExpressionKind::Let { bindings, body: Box::new(self.applied(*body, taken)) }
            }
            ExpressionKind::If { condition, then, otherwise } => ExpressionKind::If {
                condition,
                then: Box::new(self.applied(*then, taken)),
                otherwise: Box::new(self.applied(*otherwise, taken)),
            },
            ExpressionKind::Case { scrutinees, mut alternatives } => {
                for alternative in &mut alternatives {
                    match &mut alternative.body {
                        Guarded::Unconditional(body) => self.apply_in_place(body, taken),
                        Guarded::Guards(branches) => branches
                            .iter_mut()
                            .for_each(|branch| self.apply_in_place(&mut branch.body, taken)),
                    }
                }
                ExpressionKind::Case { scrutinees, alternatives }
            }
            ExpressionKind::Fail(message) => ExpressionKind::Fail(message),
            kind => {
                let answer = Expression { kind, monotype, position };
                let label = self.label.clone();
                let read = ExpressionKind::Access { record: Box::new(answer), label };
                self.apply_instantiation(Expression::new(read, self.instantiation), taken)
            }
        };
        Expression { kind, monotype: self.result, position }
    }

    fn apply_instantiation(&self, instantiation: Expression, taken: &[Local]) -> ExpressionKind {
        let arguments = taken.iter().map(Local::expression).collect();
        ExpressionKind::Apply { function: Box::new(instantiation), arguments }
    }

    fn apply_in_place(&self, body: &mut Expression, taken: &[Local]) {
        let placeholder = Expression::new(ExpressionKind::Unit, self.result);
        let answer = std::mem::replace(body, placeholder);
        *body = self.applied(answer, taken);
    }
}

fn answers_lambdas(
    expression: &Expression,
    label: &str,
    answer: &mut Option<(Vec<Local>, MonotypeId)>,
) -> bool {
    match &expression.kind {
        ExpressionKind::Record(fields) => {
            let [(field, value)] = fields.as_slice() else { return false };
            let ExpressionKind::Lambda { parameters, body } = &value.kind else { return false };
            if field != label {
                return false;
            }
            match answer {
                Some((known, result)) => {
                    let fits = known.len() == parameters.len()
                        && known
                            .iter()
                            .zip(parameters.iter())
                            .all(|(known, parameter)| known.monotype == parameter.monotype)
                        && *result == body.monotype;
                    for (known, parameter) in known.iter_mut().zip(parameters) {
                        if says_little(&known.name) && !says_little(&parameter.name) {
                            known.name = parameter.name.clone();
                        }
                    }
                    fits
                }
                None => {
                    *answer = Some((parameters.clone(), body.monotype));
                    true
                }
            }
        }
        ExpressionKind::Let { bindings, body } => {
            let repeatable = bindings.iter().all(|binding| {
                is_cheap(&binding.value)
                    || matches!(binding.value.kind, ExpressionKind::Lambda { .. })
            });
            repeatable && answers_lambdas(body, label, answer)
        }
        ExpressionKind::If { condition, then, otherwise } => {
            is_cheap(condition)
                && answers_lambdas(then, label, answer)
                && answers_lambdas(otherwise, label, answer)
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            scrutinees.iter().all(is_cheap)
                && alternatives.iter().all(|alternative| match &alternative.body {
                    Guarded::Unconditional(body) => answers_lambdas(body, label, answer),
                    Guarded::Guards(branches) => branches.iter().all(|branch| {
                        branch.guards.iter().all(|guard| match guard {
                            Guard::Boolean(condition) => is_cheap(condition),
                            Guard::Pattern { value, .. } => is_cheap(value),
                        }) && answers_lambdas(&branch.body, label, answer)
                    }),
                })
        }
        ExpressionKind::Fail(_) => true,
        _ => false,
    }
}

fn call_workers(expression: &mut Expression, workers: &FxHashMap<FunctionId, WorkerCall>) {
    if let Some(call) = worker_call(expression, workers) {
        *expression = call;
    }
    for_each_child_mut(expression, &mut |child| call_workers(child, workers));
}

fn worker_call(
    expression: &mut Expression,
    workers: &FxHashMap<FunctionId, WorkerCall>,
) -> Option<Expression> {
    let ExpressionKind::Apply { function, arguments } = &mut expression.kind else { return None };
    let ExpressionKind::Access { record, label } = &mut function.kind else { return None };
    let (callee, given) = match &mut record.kind {
        ExpressionKind::Function(id) => (*id, vec![]),
        ExpressionKind::Apply { function, arguments } => match function.kind {
            ExpressionKind::Function(id) => (id, std::mem::take(arguments)),
            _ => return None,
        },
        _ => return None,
    };
    let fits = workers.get(&callee).filter(|call| {
        call.label == *label && call.given == given.len() && call.taken == arguments.len()
    });
    let Some(call) = fits else {
        if let ExpressionKind::Apply { arguments, .. } = &mut record.kind {
            *arguments = given;
        }
        return None;
    };
    let mut all = given;
    all.append(arguments);
    let worker = Expression::new(ExpressionKind::Function(call.worker), call.monotype);
    let kind = ExpressionKind::Apply { function: Box::new(worker), arguments: all };
    Some(Expression { kind, monotype: expression.monotype, position: expression.position })
}

fn says_little(name: &str) -> bool {
    name == "ignored" || is_vague(name)
}
