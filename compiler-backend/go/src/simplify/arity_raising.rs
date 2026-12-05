use crate::monomorphic::traversal::{
    for_each_child_mut_unguarded, for_each_child_unguarded, reference_graph, rename_local,
};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Guarded, Local, LocalId,
};
use crate::monotype::{MonotypeId, Monotypes};

/// Makes each function from `from` on whose answers are lambdas of one parameter, and that is
/// only ever called with that parameter's argument too, take it as its last parameter.
pub(super) fn take_answered_lambdas_parameter(
    functions: &mut [Function],
    monotypes: &Monotypes,
    next_local: &mut u32,
    from: usize,
) {
    let answering = (from..functions.len()).filter(|&index| {
        let function = &functions[index];
        !function.parameters.is_empty()
            && monotypes.function_parts(function.result).is_some()
            && answers_lambdas(&function.body)
    });
    let answering: Vec<usize> = answering.collect();
    if answering.is_empty() {
        return;
    }
    let referrers = referrers(functions);
    for index in answering {
        let id = FunctionId(index as u32);
        let function = &functions[index];
        let Some((argument, result)) = monotypes.function_parts(function.result) else {
            continue;
        };
        let arity = function.parameters.len();
        let refers_unapplied = referrers[index].iter().any(|&other| {
            if other == index {
                refers_unapplied_once_taken(function, id, (argument, result))
            } else {
                refers_unapplied(&functions[other].body, id, arity)
            }
        });
        if refers_unapplied {
            continue;
        }
        let name = first_parameter_name(&function.body).unwrap_or_else(|| "state".into());
        let taken = Local::fresh(next_local, name, argument);
        let function = &mut functions[index];
        take_parameter(&mut function.body, &taken, result);
        function.parameters.push(taken);
        function.result = result;
        for &referrer in &referrers[index] {
            saturate(&mut functions[referrer].body, id, arity);
        }
    }
}

fn referrers(functions: &[Function]) -> Vec<Vec<usize>> {
    let mut referrers = vec![vec![]; functions.len()];
    for (referrer, references) in reference_graph(functions).into_iter().enumerate() {
        for reference in references {
            referrers[reference].push(referrer);
        }
    }
    referrers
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

/// Whether the function still refers to itself other than by a call of every parameter once it
/// takes its lambdas' parameter: a tail loop such as a `MonadRec` step's `go` that calls itself
/// where it answers is given the parameter there too, as `go next s`.
fn refers_unapplied_once_taken(
    function: &Function,
    id: FunctionId,
    (argument, result): (MonotypeId, MonotypeId),
) -> bool {
    let arity = function.parameters.len();
    let mut body = function.body.clone();
    let taken = Local { id: LocalId(u32::MAX), name: "taken".into(), monotype: argument };
    take_parameter(&mut body, &taken, result);
    saturate(&mut body, id, arity);
    refers_unapplied(&body, id, arity)
}

fn refers_unapplied(expression: &Expression, id: FunctionId, arity: usize) -> bool {
    let mut pending = vec![expression];
    while let Some(expression) = pending.pop() {
        match &expression.kind {
            ExpressionKind::Function(function) if *function == id => return true,
            ExpressionKind::Apply { function, arguments } => {
                let called =
                    matches!(function.kind, ExpressionKind::Function(function) if function == id);
                if called {
                    if arguments.len() <= arity {
                        return true;
                    }
                    pending.extend(arguments);
                    continue;
                }
                if let Some(inner) = applied_arguments(function, id, arity) {
                    if arguments.len() != 1 {
                        return true;
                    }
                    pending.extend(inner.iter().chain(arguments));
                    continue;
                }
                pending.push(function);
                pending.extend(arguments);
            }
            _ => for_each_child_unguarded(expression, &mut |child| pending.push(child)),
        }
    }
    false
}

fn applied_arguments(
    expression: &Expression,
    id: FunctionId,
    arity: usize,
) -> Option<&[Expression]> {
    let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
    let calls = matches!(function.kind, ExpressionKind::Function(function) if function == id);
    (calls && arguments.len() == arity).then_some(arguments.as_slice())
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
    let mut pending = vec![expression];
    while let Some(expression) = pending.pop() {
        saturate_call(expression, id, arity);
        for_each_child_mut_unguarded(expression, &mut |child| pending.push(child));
    }
}

fn saturate_call(expression: &mut Expression, id: FunctionId, arity: usize) {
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
