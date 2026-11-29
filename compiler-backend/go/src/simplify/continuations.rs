//! Continuation helpers: small local functions that take a function and only call it, such as
//! `popInto continue = case uncons machine.stack of Just { head, tail } -> continue head machine
//! { stack = tail }; Nothing -> machine`, passed a lambda where they are called. Lifted, the
//! helper calls a closure whose parameters nothing knows the callers of; copied into each call,
//! the lambda is applied where it is written, so its parameters are the values the helper hands
//! it and it builds no closure. Ownership then follows `rest` back to the helper's `machine`.

use super::{INLINE_SIZE, Simplifier};
use crate::monomorphic::traversal::{for_each_child, mentions_local};
use crate::monomorphic::{Binding, Expression, ExpressionKind, LocalId};
use crate::purity::{can_fail, is_within_size, only_called, runs_any_effect};

impl Simplifier<'_> {
    /// Whether a binding is a continuation helper that every use in `scopes` calls with all its
    /// arguments, and at least one call passes a lambda for a function it only calls.
    pub(super) fn is_continuation_helper(&self, binding: &Binding, scopes: &[&Expression]) -> bool {
        let ExpressionKind::Lambda { parameters, body } = &binding.value.kind else { return false };
        let local = binding.local.id;
        let continuations: Vec<usize> = parameters
            .iter()
            .enumerate()
            .filter(|(_, parameter)| self.monotypes.function_parts(parameter.monotype).is_some())
            .filter(|(_, parameter)| only_called(body, parameter.id, 1))
            .map(|(position, _)| position)
            .collect();
        let called_whole = |scope: &&Expression| {
            !mentions_local(scope, local) || only_called(scope, local, parameters.len())
        };
        let passed_a_lambda = |scope: &&Expression| passes_lambda(scope, local, &continuations);
        self.fuel > 0
            && !continuations.is_empty()
            && is_within_size(&binding.value, INLINE_SIZE)
            && !can_fail(&binding.value)
            && !runs_any_effect(&binding.value)
            && !mentions_local(&binding.value, local)
            && scopes.iter().all(called_whole)
            && scopes.iter().any(passed_a_lambda)
    }

    /// A group of bindings that mention each other with a continuation helper among them, the
    /// helper copied into the others and the body, simplified again; none without one.
    pub(super) fn inline_continuation_helper(
        &mut self,
        bindings: &mut Vec<Binding>,
        body: &mut Expression,
    ) -> bool {
        let position = (0..bindings.len()).find(|&position| {
            let others = bindings.iter().enumerate().filter(|(other, _)| *other != position);
            let mut scopes: Vec<&Expression> = others.map(|(_, binding)| &binding.value).collect();
            scopes.push(body);
            self.is_continuation_helper(&bindings[position], &scopes)
        });
        let Some(position) = position else { return false };
        let helper = bindings.remove(position);
        for binding in bindings.iter_mut() {
            if !mentions_local(&binding.value, helper.local.id) {
                continue;
            }
            let value = std::mem::replace(&mut binding.value, placeholder(&helper.value));
            let inlined = self.inline_applied(value, &helper);
            binding.value = self.expression(inlined);
        }
        let taken = std::mem::replace(body, placeholder(&helper.value));
        let inlined = self.inline_applied(taken, &helper);
        *body = self.expression(inlined);
        true
    }
}

fn placeholder(like: &Expression) -> Expression {
    Expression::new(ExpressionKind::Unit, like.monotype)
}

/// Whether a call of `local` passes a lambda at one of the positions.
fn passes_lambda(expression: &Expression, local: LocalId, positions: &[usize]) -> bool {
    if let ExpressionKind::Apply { function, arguments } = &expression.kind
        && matches!(function.kind, ExpressionKind::Local(id) if id == local)
        && positions.iter().any(|&position| {
            arguments
                .get(position)
                .is_some_and(|argument| matches!(argument.kind, ExpressionKind::Lambda { .. }))
        })
    {
        return true;
    }
    let mut passes = false;
    for_each_child(expression, &mut |child| passes |= passes_lambda(child, local, positions));
    passes
}
