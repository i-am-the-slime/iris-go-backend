use crate::monomorphic::traversal::{for_each_child, for_each_child_mut, rename_local};
use crate::monomorphic::{Expression, ExpressionKind, Function, FunctionId, Guarded, Local};
use crate::monotype::{MonotypeId, Monotypes};

pub(super) fn take_answered_lambdas_parameter(
    functions: &mut [Function],
    monotypes: &Monotypes,
    next_local: &mut u32,
) {
    for index in 0..functions.len() {
        let id = FunctionId(index as u32);
        let function = &functions[index];
        let Some((argument, result)) = monotypes.function_parts(function.result) else {
            continue;
        };
        if function.parameters.is_empty()
            || !answers_lambdas(&function.body)
            || functions
                .iter()
                .any(|other| refers_unapplied(&other.body, id, function.parameters.len()))
        {
            continue;
        }
        let name = first_parameter_name(&function.body).unwrap_or_else(|| "state".into());
        let taken = Local::fresh(next_local, name, argument);
        let function = &mut functions[index];
        take_parameter(&mut function.body, &taken, result);
        function.parameters.push(taken);
        function.result = result;
        let arity = function.parameters.len() - 1;
        for function in functions.iter_mut() {
            saturate(&mut function.body, id, arity);
        }
    }
}

fn answers_lambdas(expression: &Expression) -> bool {
    match &expression.kind {
        ExpressionKind::Lambda { parameters, .. } => parameters.len() == 1,
        ExpressionKind::If { then, otherwise, .. } => {
            answers_lambdas(then) || answers_lambdas(otherwise)
        }
        ExpressionKind::Case { alternatives, .. } => {
            alternatives.iter().any(|alternative| match &alternative.body {
                Guarded::Unconditional(body) => answers_lambdas(body),
                Guarded::Guards(branches) => {
                    branches.iter().any(|branch| answers_lambdas(&branch.body))
                }
            })
        }
        ExpressionKind::Let { body, .. } => answers_lambdas(body),
        _ => false,
    }
}

fn first_parameter_name(expression: &Expression) -> Option<smol_str::SmolStr> {
    match &expression.kind {
        ExpressionKind::Lambda { parameters, .. } => Some(parameters.first()?.name.clone()),
        ExpressionKind::If { then, .. } => first_parameter_name(then),
        ExpressionKind::Let { body, .. } => first_parameter_name(body),
        ExpressionKind::Case { alternatives, .. } => {
            alternatives.iter().find_map(|alternative| match &alternative.body {
                Guarded::Unconditional(body) => first_parameter_name(body),
                Guarded::Guards(branches) => {
                    branches.iter().find_map(|branch| first_parameter_name(&branch.body))
                }
            })
        }
        _ => None,
    }
}

fn refers_unapplied(expression: &Expression, id: FunctionId, arity: usize) -> bool {
    match &expression.kind {
        ExpressionKind::Function(function) => *function == id,
        ExpressionKind::Apply { function, arguments } => {
            let called =
                matches!(function.kind, ExpressionKind::Function(function) if function == id);
            let applied = |inner: &Expression| match &inner.kind {
                ExpressionKind::Apply { function, arguments } => {
                    matches!(function.kind, ExpressionKind::Function(function) if function == id)
                        && arguments.len() == arity
                }
                _ => false,
            };
            if called {
                return arguments.len() <= arity
                    || arguments.iter().any(|argument| refers_unapplied(argument, id, arity));
            }
            if applied(function) {
                let ExpressionKind::Apply { arguments: inner, .. } = &function.kind else {
                    return true;
                };
                return arguments.len() != 1
                    || inner
                        .iter()
                        .chain(arguments)
                        .any(|argument| refers_unapplied(argument, id, arity));
            }
            refers_unapplied(function, id, arity)
                || arguments.iter().any(|argument| refers_unapplied(argument, id, arity))
        }
        _ => {
            let mut found = false;
            for_each_child(expression, &mut |child| {
                found = found || refers_unapplied(child, id, arity)
            });
            found
        }
    }
}

fn take_parameter(expression: &mut Expression, taken: &Local, result: MonotypeId) {
    let placeholder = || Expression::new(ExpressionKind::Unit, result);
    match &mut expression.kind {
        ExpressionKind::Lambda { parameters, body } if parameters.len() == 1 => {
            let parameter = parameters[0].id;
            let mut body = std::mem::replace(body.as_mut(), placeholder());
            rename_local(&mut body, parameter, taken.id);
            *expression = body;
            return;
        }
        ExpressionKind::If { then, otherwise, .. } => {
            take_parameter(then, taken, result);
            take_parameter(otherwise, taken, result);
        }
        ExpressionKind::Let { body, .. } => take_parameter(body, taken, result),
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                match &mut alternative.body {
                    Guarded::Unconditional(body) => take_parameter(body, taken, result),
                    Guarded::Guards(branches) => branches
                        .iter_mut()
                        .for_each(|branch| take_parameter(&mut branch.body, taken, result)),
                }
            }
        }
        ExpressionKind::Fail(_) => {}
        _ => {
            let applied = std::mem::replace(expression, placeholder());
            let arguments = vec![taken.expression()];
            let kind = ExpressionKind::Apply { function: Box::new(applied), arguments };
            *expression = Expression::new(kind, result);
        }
    }
    expression.monotype = result;
}

fn saturate(expression: &mut Expression, id: FunctionId, arity: usize) {
    for_each_child_mut(expression, &mut |child| saturate(child, id, arity));
    let ExpressionKind::Apply { function, arguments } = &mut expression.kind else { return };
    let ExpressionKind::Apply { function: inner, arguments: leading } = &mut function.kind else {
        return;
    };
    let calls = matches!(inner.kind, ExpressionKind::Function(function) if function == id);
    if !calls || leading.len() != arity || arguments.len() != 1 {
        return;
    }
    let mut saturated = std::mem::take(leading);
    saturated.extend(std::mem::take(arguments));
    let placeholder = Expression::new(ExpressionKind::Unit, inner.monotype);
    let callee = std::mem::replace(inner.as_mut(), placeholder);
    expression.kind = ExpressionKind::Apply { function: Box::new(callee), arguments: saturated };
}
