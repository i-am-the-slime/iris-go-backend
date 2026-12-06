//! Arrays that are only iterated over.
//!
//! `indexed = mapWithIndex Tuple paths`, which a comprehension reads with two nested loops,
//! is built once and read in each loop only to be taken apart again. Every loop over it reads
//! all of it anyway, so bundling an element where a loop reads it costs no more than reading
//! the stored one when the callback only bundles its arguments. With the map in each loop's place the loops run
//! over `paths` itself, and the pair a callback takes apart is never made.

use rustc_hash::FxHashMap;

use super::Simplifier;
use crate::foreign::{Foreign, Iteration};
use crate::monomorphic::traversal::{for_each_child, for_each_child_mut};
use crate::monomorphic::{Binding, Expression, ExpressionKind, LocalId};
use crate::purity::{is_cheap, is_within_size};

/// The most nodes a callback copied into each loop may have.
const COPIED_CALLBACK_SIZE: usize = 16;

/// Whether the binding maps an array with a cheap callback, and every use of it is the array a
/// loop runs over.
pub(super) fn iterated_only(binding: &Binding, body: &Expression) -> bool {
    let ExpressionKind::Foreign { foreign, arguments } = &binding.value.kind else {
        return false;
    };
    if !matches!(iteration(foreign), Some(Iteration::Map | Iteration::MapWithIndex)) {
        return false;
    }
    let [callback, array] = arguments.as_slice() else { return false };
    if !is_read_cheaply(array) || !computes_cheaply(callback) {
        return false;
    }
    let mut uses = Uses { iterated: 0, other: false };
    count_uses(body, binding.local.id, &mut uses);
    uses.iterated > 0 && !uses.other
}

impl Simplifier<'_> {
    /// The body with the binding's map in the place of each loop's array.
    pub(super) fn iterate_in_place(&mut self, binding: &Binding, body: Expression) -> Expression {
        let mut body = body;
        self.replace_iterated(&mut body, binding);
        self.expression(body)
    }

    fn replace_iterated(&mut self, expression: &mut Expression, binding: &Binding) {
        if let ExpressionKind::Local(id) = expression.kind
            && id == binding.local.id
        {
            let mut copy = binding.value.clone();
            self.rename(&mut copy, &mut FxHashMap::default());
            *expression = copy.replacing(expression.position);
            return;
        }
        for_each_child_mut(expression, &mut |child| self.replace_iterated(child, binding));
    }
}

fn iteration(foreign: &Foreign) -> Option<Iteration> {
    match foreign {
        Foreign::Call { boundary, .. } => boundary.iteration,
        _ => None,
    }
}

/// Whether the callback only bundles its arguments, and cheap values of them, into a
/// constructor or a record, as `Tuple` and `\i x -> { i, x }` do: work a stored element would
/// not have saved, which Go does on the stack. A number or a string the callback works out stays
/// stored, where a fold over it can run in SIMD lanes and nothing works it out twice.
fn computes_cheaply(callback: &Expression) -> bool {
    let ExpressionKind::Lambda { body, .. } = &callback.kind else { return false };
    is_within_size(body, COPIED_CALLBACK_SIZE) && bundles(body)
}

fn bundles(expression: &Expression) -> bool {
    let bundled = |value: &Expression| is_cheap(value) || bundles(value);
    match &expression.kind {
        ExpressionKind::Construct { arguments, .. } => arguments.iter().all(bundled),
        ExpressionKind::Record(fields) => fields.iter().all(|(_, value)| bundled(value)),
        _ => false,
    }
}

struct Uses {
    iterated: usize,
    other: bool,
}

/// Counts the uses of `local` as the array a loop runs over, and notes any other use.
fn count_uses(expression: &Expression, local: LocalId, uses: &mut Uses) {
    let is_local = |expression: &Expression| matches!(expression.kind, ExpressionKind::Local(id) if id == local);
    match &expression.kind {
        ExpressionKind::Local(id) if *id == local => uses.other = true,
        ExpressionKind::Foreign { foreign, arguments } => {
            let iterated = iteration(foreign).and_then(iterated_position);
            for (position, argument) in arguments.iter().enumerate() {
                if Some(position) == iterated && is_local(argument) {
                    uses.iterated += 1;
                } else {
                    count_uses(argument, local, uses);
                }
            }
        }
        _ => for_each_child(expression, &mut |child| count_uses(child, local, uses)),
    }
}

/// The argument of an iteration that is the array it runs over, for the iterations the
/// backend runs as a loop over the array's source when it is a map.
fn iterated_position(iteration: Iteration) -> Option<usize> {
    match iteration {
        Iteration::Bind => Some(0),
        Iteration::Map
        | Iteration::MapWithIndex
        | Iteration::Filter
        | Iteration::Any
        | Iteration::All => Some(1),
        Iteration::FoldLeft | Iteration::FoldRight => Some(2),
        Iteration::FindIndex | Iteration::FindLastIndex | Iteration::Find | Iteration::ZipWith => {
            None
        }
    }
}

/// Whether a loop can run over the array again without building anything: a local, a range
/// between locals and literals, or a cheap map of either.
fn is_read_cheaply(array: &Expression) -> bool {
    let is_plain = |bound: &Expression| {
        matches!(bound.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_))
    };
    match &array.kind {
        ExpressionKind::Local(_) => true,
        ExpressionKind::Foreign { foreign: Foreign::Range, arguments } => {
            arguments.iter().all(is_plain)
        }
        ExpressionKind::Foreign { foreign, arguments }
            if matches!(iteration(foreign), Some(Iteration::Map | Iteration::MapWithIndex)) =>
        {
            let [callback, inner] = arguments.as_slice() else { return false };
            computes_cheaply(callback) && is_read_cheaply(inner)
        }
        _ => false,
    }
}
