use crate::foreign::Foreign;
use crate::monomorphic::traversal::{for_each_child_mut, mentions_local, visit};
use crate::monomorphic::{Binding, Expression, ExpressionKind, Function, LocalId};

pub(super) fn force_deferred_values_where_forced(functions: &mut [Function]) {
    for function in functions {
        fuse(&mut function.body);
    }
}

fn fuse(expression: &mut Expression) {
    for_each_child_mut(expression, &mut fuse);
    if let ExpressionKind::Foreign { foreign: Foreign::LazyForce, arguments } = &mut expression.kind
        && let [forced] = arguments.as_mut_slice()
        && let Some(thunk) = evaluated_where_written(forced)
    {
        let monotype = expression.monotype;
        let position = expression.position;
        *expression = thunk;
        expression.monotype = monotype;
        expression.position = expression.position.or(position);
        return;
    }
    let ExpressionKind::Let { bindings, body } = &mut expression.kind else { return };
    let mut position = 0;
    while position < bindings.len() {
        let fused = deferred(&bindings[position])
            .filter(|_| uses(&bindings[position + 1..], body, bindings[position].local.id) == 1)
            .cloned()
            .is_some_and(|thunk| {
                let local = bindings[position].local.id;
                let forced_in_later_binding = bindings[position + 1..]
                    .iter_mut()
                    .any(|binding| force_in_thunk(&mut binding.value, local, &thunk, false));
                forced_in_later_binding || force_in_thunk(body, local, &thunk, false)
            });
        if fused {
            bindings.remove(position);
        } else {
            position += 1;
        }
    }
    if bindings.is_empty() {
        let placeholder = Expression::new(ExpressionKind::Unit, body.monotype);
        let body = std::mem::replace(body.as_mut(), placeholder);
        let position = expression.position;
        *expression = body;
        expression.position = expression.position.or(position);
    }
}

fn evaluated_where_written(forced: &mut Expression) -> Option<Expression> {
    match &mut forced.kind {
        ExpressionKind::Foreign { foreign: Foreign::LazyDefer, arguments } => {
            let [thunk] = arguments.as_mut_slice() else { return None };
            let ExpressionKind::Lambda { parameters, body } = &mut thunk.kind else { return None };
            let [unit] = parameters.as_slice() else { return None };
            if mentions_local(body, unit.id) {
                return None;
            }
            let placeholder = Expression::new(ExpressionKind::Unit, body.monotype);
            Some(std::mem::replace(body.as_mut(), placeholder))
        }
        ExpressionKind::Let { body, .. } => {
            let evaluated = evaluated_where_written(body)?;
            let mut forced = std::mem::replace(
                forced,
                Expression::new(ExpressionKind::Unit, evaluated.monotype),
            );
            if let ExpressionKind::Let { body, .. } = &mut forced.kind {
                **body = evaluated;
            }
            forced.monotype = body_monotype(&forced);
            Some(forced)
        }
        _ => None,
    }
}

fn body_monotype(expression: &Expression) -> crate::monotype::MonotypeId {
    match &expression.kind {
        ExpressionKind::Let { body, .. } => body.monotype,
        _ => expression.monotype,
    }
}

fn deferred(binding: &Binding) -> Option<&Expression> {
    let ExpressionKind::Foreign { foreign: Foreign::LazyDefer, arguments } = &binding.value.kind
    else {
        return None;
    };
    let [thunk] = arguments.as_slice() else { return None };
    let ExpressionKind::Lambda { parameters, body } = &thunk.kind else { return None };
    let [unit] = parameters.as_slice() else { return None };
    let pure_thunk = !mentions_local(body, unit.id) && !mentions_local(body, binding.local.id);
    pure_thunk.then_some(body)
}

fn uses(later: &[Binding], body: &Expression, local: LocalId) -> usize {
    let mut count = 0;
    let mut counting = |node: &Expression| {
        count += usize::from(matches!(node.kind, ExpressionKind::Local(id) if id == local));
    };
    later.iter().for_each(|binding| visit(&binding.value, &mut counting));
    visit(body, &mut counting);
    count
}

fn force_in_thunk(
    expression: &mut Expression,
    local: LocalId,
    thunk: &Expression,
    in_thunk: bool,
) -> bool {
    match &mut expression.kind {
        ExpressionKind::Foreign { foreign: Foreign::LazyForce, arguments }
            if in_thunk
                && matches!(arguments.as_slice(), [forced] if matches!(forced.kind, ExpressionKind::Local(id) if id == local)) =>
        {
            let position = expression.position;
            *expression = thunk.clone();
            expression.position = expression.position.or(position);
            true
        }
        ExpressionKind::Foreign { foreign: Foreign::LazyDefer, arguments } => {
            match arguments.as_mut_slice() {
                [deferred] => match &mut deferred.kind {
                    ExpressionKind::Lambda { body, .. } => force_in_thunk(body, local, thunk, true),
                    _ => force_in_thunk(deferred, local, thunk, false),
                },
                _ => false,
            }
        }
        ExpressionKind::Lambda { .. }
        | ExpressionKind::EffectBind { .. }
        | ExpressionKind::EffectEach { .. }
        | ExpressionKind::EffectPure(_) => {
            let mut found = false;
            for_each_child_mut(expression, &mut |child| {
                found = found || force_in_thunk(child, local, thunk, false);
            });
            found
        }
        _ => {
            let mut found = false;
            for_each_child_mut(expression, &mut |child| {
                found = found || force_in_thunk(child, local, thunk, in_thunk);
            });
            found
        }
    }
}
