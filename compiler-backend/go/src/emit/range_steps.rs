//! A range's step and count are worked out once: before a loop whose every round would work them
//! out again from the same bounds, and not again after a statement that already did.
//!
//! ```go
//! for _, placed := range array {
//!     step, count := array.RangeSteps(1, size)
//!     for index := range count { … }
//! }
//! ```
//!
//! becomes
//!
//! ```go
//! step, count := array.RangeSteps(1, size)
//! for _, placed := range array {
//!     for index := range count { … }
//! }
//! ```
//!
//! and `_, count2 := array.RangeSteps(1, len(argv)+2)` after `step, count :=
//! array.RangeSteps(1, len(argv)+2)` in the same block is left out, `count2` read as `count`.
//!
//! - **Shape in**: `step, count := array.RangeSteps(first, last)` at the top level of a loop's
//!   body or of a block, its bounds plain arithmetic over locals, literals and `len`.
//! - **Shape out**: the definition before the loop, when nothing in the loop binds or changes
//!   what the bounds read; a repeated definition dropped and its names read as the first's,
//!   when nothing between the two changes what the bounds read.
//! - **Why not earlier**: the definition is how fusion writes a range it loops over, one per
//!   loop, and a range written in a lambda, as `rows size` in a `concatMap`'s callback, is only
//!   inside the loop once the callback is inlined into the loop's body.
//! - **Relies on**: every local defined once in its function, as the emitter names them, so a
//!   definition moved out of a loop shadows nothing.
//! - **Leaves for**: nothing.
//! - **Pays on**: no benchmark measurably; it reads as a Go programmer writes it.
//! - **Fires on**: 1806800000.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::go_traversal::Walk;
use crate::syntax::{
    GoBuiltin, GoDeclaration, GoExpression, GoPackage, GoStatement, Name, statements_names,
};

pub(super) fn count_ranges_once(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        let GoDeclaration::Function { body, .. } = declaration else { return };
        let defined_once = defined_once(body);
        let written = written_names(body);
        let mut ranges = Ranges { defined_once, written };
        ranges.block(body);
    });
}

struct Ranges {
    /// The names bound exactly once in the function, which can move between its blocks.
    defined_once: FxHashSet<String>,
    /// The names the function assigns after binding them, whose values a definition moved or
    /// shared would not follow.
    written: FxHashSet<String>,
}

impl Walk for Ranges {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position < body.len() {
            let hoisted = self.hoisted_from(&mut body[position]);
            let count = hoisted.len();
            body.splice(position..position, hoisted);
            position += count + 1;
        }
        self.drop_repeated(body);
    }
}

impl Ranges {
    /// Whether the name is bound once and never changed, so that it holds one value wherever it
    /// is read.
    fn is_settled(&self, name: &str) -> bool {
        self.defined_once.contains(name) && !self.written.contains(name)
    }

    /// The range definitions taken out of the loop's body, whose bounds the loop leaves alone.
    fn hoisted_from(&self, statement: &mut GoStatement) -> Vec<GoStatement> {
        let (loop_names, body) = match statement {
            GoStatement::Range { index, element, body, .. } => {
                (index.iter().chain([&*element]).cloned().collect::<Vec<_>>(), body)
            }
            GoStatement::Counting { variable, body, .. }
            | GoStatement::CountingDown { variable, body, .. } => (vec![variable.clone()], body),
            GoStatement::Loop(body) => (vec![], body),
            _ => return vec![],
        };
        let mut touched = touched_names(body);
        touched.extend(loop_names);
        let invariant = |statement: &GoStatement| {
            range_bounds(statement).is_some_and(|bounds| {
                bound_names(bounds).iter().all(|name| !touched.contains(name))
                    && defined_names(statement)
                        .iter()
                        .all(|name| name == "_" || self.is_settled(name))
            })
        };
        let (hoisted, kept): (Vec<GoStatement>, Vec<GoStatement>) =
            std::mem::take(body).into_iter().partition(invariant);
        *body = kept;
        hoisted
    }

    /// Leaves out a range definition the block already made from the same bounds, reading its
    /// names as the first one's.
    fn drop_repeated(&self, body: &mut Vec<GoStatement>) {
        let mut position = 0;
        while position < body.len() {
            let Some(bounds) = range_bounds(&body[position]).cloned() else {
                position += 1;
                continue;
            };
            let first = defined_names(&body[position]);
            let read = bound_names(&bounds);
            let mut later = position + 1;
            while later < body.len() {
                if range_bounds(&body[later]) == Some(&bounds)
                    && let Some(renaming) = self.renaming(&first, &defined_names(&body[later]))
                {
                    body.remove(later);
                    rename(&mut body[later..], &renaming);
                    continue;
                }
                let mut statement = [body[later].clone()];
                if touched_names(&mut statement).iter().any(|name| read.contains(name)) {
                    break;
                }
                later += 1;
            }
            position += 1;
        }
    }

    /// The first definition's name for each name the repeated one binds and the code reads,
    /// when the first binds one for it.
    fn renaming(&self, first: &[String], repeated: &[String]) -> Option<FxHashMap<String, String>> {
        let mut renaming = FxHashMap::default();
        for (kept, dropped) in first.iter().zip(repeated) {
            if dropped == "_" {
                continue;
            }
            if kept == "_" || !self.is_settled(kept) || !self.is_settled(dropped) {
                return None;
            }
            renaming.insert(dropped.clone(), kept.clone());
        }
        Some(renaming)
    }
}

/// The bounds of `step, count := array.RangeSteps(first, last)` when they are plain.
fn range_bounds(statement: &GoStatement) -> Option<&Vec<GoExpression>> {
    let GoStatement::Define { names, values } = statement else { return None };
    let ([_, _], [GoExpression::Call { function, arguments }]) =
        (names.as_slice(), values.as_slice())
    else {
        return None;
    };
    let plain = function.is_qualified(GoPackage::Array, "RangeSteps")
        && arguments.iter().all(is_plain_bound);
    plain.then_some(arguments)
}

/// Arithmetic over locals, literals and `len`, which costs nothing to work out again and
/// changes only with the locals it reads.
fn is_plain_bound(bound: &GoExpression) -> bool {
    match bound {
        GoExpression::Identifier(_) | GoExpression::Integer(_) => true,
        GoExpression::Binary { left, right, .. } => is_plain_bound(left) && is_plain_bound(right),
        GoExpression::Unary { operand, .. } => is_plain_bound(operand),
        GoExpression::Call { function, arguments } => {
            function.is_builtin(GoBuiltin::Len)
                && matches!(arguments.as_slice(), [GoExpression::Identifier(_)])
        }
        _ => false,
    }
}

fn bound_names(bounds: &[GoExpression]) -> FxHashSet<String> {
    let mut statements: Vec<GoStatement> =
        bounds.iter().cloned().map(GoStatement::Expression).collect();
    let mut names = FxHashSet::default();
    statements_names(&mut statements, &mut |name| {
        if let Name::Reference(name) = name {
            names.insert(name.clone());
        }
    });
    names
}

fn defined_names(statement: &GoStatement) -> Vec<String> {
    match statement {
        GoStatement::Define { names, .. } => names.clone(),
        _ => vec![],
    }
}

/// The names the statements bind or change, anywhere in them.
fn touched_names(statements: &mut [GoStatement]) -> FxHashSet<String> {
    let mut touched = FxHashSet::default();
    statements_names(statements, &mut |name| {
        if let Name::Binder(name) | Name::Written(name) = name {
            touched.insert(name.clone());
        }
    });
    touched
}

/// The names bound exactly once in the function's body.
fn defined_once(body: &mut [GoStatement]) -> FxHashSet<String> {
    let mut bindings: FxHashMap<String, usize> = FxHashMap::default();
    statements_names(body, &mut |name| {
        if let Name::Binder(name) = name {
            *bindings.entry(name.clone()).or_default() += 1;
        }
    });
    bindings.into_iter().filter(|(_, count)| *count == 1).map(|(name, _)| name).collect()
}

fn rename(statements: &mut [GoStatement], renaming: &FxHashMap<String, String>) {
    statements_names(statements, &mut |name| {
        if let Name::Reference(name) | Name::Written(name) = name
            && let Some(renamed) = renaming.get(name.as_str())
        {
            *name = renamed.clone();
        }
    });
}

/// The names the statements assign or take the address of, anywhere in them.
fn written_names(statements: &mut [GoStatement]) -> FxHashSet<String> {
    let mut written = FxHashSet::default();
    statements_names(statements, &mut |name| {
        if let Name::Written(name) = name {
            written.insert(name.clone());
        }
    });
    written
}
