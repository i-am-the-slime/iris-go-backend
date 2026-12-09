use super::only_computes;
use crate::monomorphic::traversal::{
    any_node, for_each_child_mut_unguarded, for_each_child_unguarded, reference_graph, rename_local,
};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, Guarded, Local, LocalId,
};
use crate::monotype::{MonotypeId, Monotypes};
use crate::purity::{is_recursive_group, occurrences};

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
                refers_unapplied_once_taken(function, id, (argument, result), *next_local)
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
        apply_closures_of_itself_where_called(&mut function.body, id, next_local);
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
    mut next_local: u32,
) -> bool {
    let arity = function.parameters.len();
    let mut body = function.body.clone();
    let taken = Local { id: LocalId(u32::MAX), name: "taken".into(), monotype: argument };
    take_parameter(&mut body, &taken, result);
    apply_closures_of_itself_where_called(&mut body, id, &mut next_local);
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

/// Calls in place each closure the body binds to a local, mentioning the function itself, and
/// calls once and not from within a lambda. Once the function takes its lambdas' parameter,
/// `let f = go left in … f state …` reads `… go left state …`, and a closure a case chooses,
/// `let f = case syntax of … -> \state -> body`, becomes the chosen branch's body. The function
/// is only ever called with that parameter too, so each such closure was built to be called once
/// and calling it in place repeats no work.
fn apply_closures_of_itself_where_called(
    expression: &mut Expression,
    id: FunctionId,
    next_local: &mut u32,
) {
    let mut pending = vec![expression];
    while let Some(expression) = pending.pop() {
        while apply_bound_closures(expression, id, next_local) {}
        for_each_child_mut_unguarded(expression, &mut |child| pending.push(child));
    }
}

/// Whether the let lost all its bindings, so that the expression is now its body.
fn apply_bound_closures(expression: &mut Expression, id: FunctionId, next_local: &mut u32) -> bool {
    let ExpressionKind::Let { bindings, body } = &mut expression.kind else { return false };
    if is_recursive_group(bindings) {
        return false;
    }
    let mut index = 0;
    while index < bindings.len() {
        let (binding, later) = bindings[index..].split_first_mut().expect("index is in bounds");
        if !is_closure_of_itself_called_once(binding, later, body, id) {
            index += 1;
            continue;
        }
        let local = binding.local.id;
        let placeholder = Expression::new(ExpressionKind::Unit, binding.value.monotype);
        let mut closure = Some(std::mem::replace(&mut binding.value, placeholder));
        for value in later.iter_mut().map(|binding| &mut binding.value) {
            call_in_place(value, local, &mut closure, next_local);
        }
        call_in_place(body, local, &mut closure, next_local);
        match closure {
            Some(unused) => {
                bindings[index].value = unused;
                index += 1;
            }
            None => {
                bindings.remove(index);
            }
        }
    }
    if bindings.is_empty() {
        let placeholder = Expression::new(ExpressionKind::Unit, expression.monotype);
        let body = std::mem::replace(body.as_mut(), placeholder);
        *expression = body;
        return true;
    }
    false
}

fn is_closure_of_itself_called_once(
    binding: &Binding,
    later: &[Binding],
    body: &Expression,
    id: FunctionId,
) -> bool {
    let mentions_itself = any_node(
        &binding.value,
        &|node| matches!(node.kind, ExpressionKind::Function(f) if f == id),
    );
    if !mentions_itself || !only_computes(&binding.value) {
        return false;
    }
    let local = binding.local.id;
    let (mut total, mut applied, mut under_lambda) = (0, 0, 0);
    let scopes = later.iter().map(|binding| &binding.value).chain(std::iter::once(body));
    for scope in scopes {
        let uses = occurrences(scope, local);
        total += uses.total;
        applied += uses.applied;
        under_lambda += uses.under_lambda;
    }
    total == 1 && applied == 1 && under_lambda == 0
}

/// Replaces the call of `local` with one argument by the closure's answer to that argument,
/// taking the closure once it is used.
fn call_in_place(
    expression: &mut Expression,
    local: LocalId,
    closure: &mut Option<Expression>,
    next_local: &mut u32,
) {
    if closure.is_none() {
        return;
    }
    let mut pending = vec![expression];
    while let Some(expression) = pending.pop() {
        let ExpressionKind::Apply { function, arguments } = &mut expression.kind else {
            for_each_child_mut_unguarded(expression, &mut |child| pending.push(child));
            continue;
        };
        let calls = matches!(function.kind, ExpressionKind::Local(called) if called == local);
        if !calls || arguments.len() != 1 {
            for_each_child_mut_unguarded(expression, &mut |child| pending.push(child));
            continue;
        }
        let argument = arguments.pop().expect("one argument");
        let mut answer = closure.take().expect("the closure is called once");
        let result = expression.monotype;
        match argument.kind {
            ExpressionKind::Local(argument_id) => {
                let given =
                    Local { id: argument_id, name: "given".into(), monotype: argument.monotype };
                take_parameter(&mut answer, &given, result);
                *expression = answer;
            }
            _ => {
                let given = Local::fresh(next_local, "argument".into(), argument.monotype);
                take_parameter(&mut answer, &given, result);
                let bindings = vec![Binding { local: given, value: argument }];
                let kind = ExpressionKind::Let { bindings, body: Box::new(answer) };
                *expression = Expression::new(kind, result);
            }
        }
        return;
    }
}
