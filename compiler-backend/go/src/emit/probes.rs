//! One hash for a Go map's membership test and the read of the entry it found.
//!
//! `Map.insertWith f k v m` of a Go map tests for the key and reads the old value where it is
//! there, hashing the key twice before the write:
//!
//! ```go
//! _, found := counts[key]
//! var result int
//! if found { result = counts[key] + 1 } else { result = 1 }
//! counts[key] = result
//! ```
//!
//! The test keeps the value it found, `old, found := counts[key]`, and the branch reads `old`.
//! A map with methods, a set of Ints or an open-addressed map, does the same with
//! `found := counts.Member(key)` and `counts.Get(key)`: `old, found := counts.Lookup(key)`.
//! Nothing between the test and the read may change the map or the key.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use super::aliases::writes;
use crate::go_traversal::{self, Walk, each_block_in_declaration};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement};

pub(super) fn probe_once(
    declarations: &mut [GoDeclaration],
    taken: &(dyn Fn(&str) -> bool + Sync),
) {
    declarations.par_iter_mut().for_each(|declaration| {
        let mut names = declaration.declared_names().names;
        each_block_in_declaration(declaration, |block| {
            for position in 0..block.len() {
                probe_once_at(block, position, &mut names, taken);
            }
        });
    });
}

/// `_, found := table[key]`, or `found := table.Member(key)`, of a variable table and a variable or
/// constant key.
struct Test {
    /// The read of the entry the branch may make, `table[key]` or `table.Get(key)`.
    entry: GoExpression,
    /// For a map with methods, the test that keeps what it finds, `table.Lookup(key)`.
    lookup: Option<GoExpression>,
    table: String,
    key: Option<String>,
    found: String,
}

fn probe_once_at(
    block: &mut [GoStatement],
    position: usize,
    names: &mut FxHashSet<String>,
    taken: &(dyn Fn(&str) -> bool + Sync),
) {
    let Some(test) = test(&block[position]) else { return };
    let Some(branch) = branch_after(block, position, &test) else { return };
    let GoStatement::If { then, .. } = &mut block[branch] else {
        unreachable!("invariant violated: the branch is an if")
    };
    let old = fresh_name("old", names, taken);
    let mut replaced = false;
    for statement in then.iter_mut() {
        if changes(statement, &test) {
            break;
        }
        let entry = &test.entry;
        let mut substitution = Substitution { entry, value: &old, replaced: &mut replaced };
        substitution.statement(statement);
    }
    if !replaced {
        names.remove(&old);
        return;
    }
    let GoStatement::Define { names: defined, values } = &mut block[position] else {
        unreachable!("invariant violated: the test is a definition")
    };
    match test.lookup {
        Some(lookup) => {
            defined.insert(0, old);
            *values = vec![lookup];
        }
        None => defined[0] = old,
    }
}

fn test(statement: &GoStatement) -> Option<Test> {
    let GoStatement::Define { names, values } = statement else { return None };
    if let ([found], [GoExpression::Call { function, arguments }]) =
        (names.as_slice(), values.as_slice())
        && let GoExpression::Field { value, name } = function.as_ref()
        && name == "Member"
        && let GoExpression::Identifier(table) = value.as_ref()
        && let [index] = arguments.as_slice()
    {
        let key = probed_key(index)?;
        let method = |name: &str| GoExpression::Call {
            function: Box::new(GoExpression::Field { value: value.clone(), name: name.into() }),
            arguments: arguments.clone(),
        };
        return (found != "_").then(|| Test {
            entry: method("Get"),
            lookup: Some(method("Lookup")),
            table: table.clone(),
            key,
            found: found.clone(),
        });
    }
    let names_and_values = (names.as_slice(), values.as_slice());
    let ([ignored, found], [entry @ GoExpression::Index { value, index }]) = names_and_values
    else {
        return None;
    };
    let GoExpression::Identifier(table) = value.as_ref() else { return None };
    let key = probed_key(index)?;
    (ignored == "_" && found != "_").then(|| Test {
        entry: entry.clone(),
        lookup: None,
        table: table.clone(),
        key,
        found: found.clone(),
    })
}

/// The key a test probes, `Some` of a variable and `None` of a constant, or no key it can follow.
fn probed_key(index: &GoExpression) -> Option<Option<String>> {
    match index {
        GoExpression::Identifier(key) => Some(Some(key.clone())),
        GoExpression::Integer(_)
        | GoExpression::String(_)
        | GoExpression::Rune(_)
        | GoExpression::Boolean(_) => Some(None),
        _ => None,
    }
}

/// The position of the `if found` after the test, when the statements up to it leave the map,
/// the key and the answer alone.
fn branch_after(block: &mut [GoStatement], position: usize, test: &Test) -> Option<usize> {
    for (index, statement) in block.iter_mut().enumerate().skip(position + 1) {
        if let GoStatement::If { condition: GoExpression::Identifier(tested), .. } = &*statement
            && *tested == test.found
        {
            return Some(index);
        }
        if changes(statement, test) || writes(statement, &test.found) {
            return None;
        }
    }
    None
}

fn changes(statement: &mut GoStatement, test: &Test) -> bool {
    writes(statement, &test.table)
        || test.lookup.is_some() && calls_writing_method(statement, &test.table)
        || test.key.as_ref().is_some_and(|key| writes(statement, key))
        || builds_function(statement)
}

/// Whether the statement calls a method of the table other than one that only reads it.
fn calls_writing_method(statement: &mut GoStatement, table: &str) -> bool {
    let mut calls = false;
    go_traversal::each_expression_in_statement(statement, |expression| {
        if let GoExpression::Call { function, .. } = expression
            && let GoExpression::Field { value, name } = function.as_ref()
            && matches!(value.as_ref(), GoExpression::Identifier(called) if called == table)
        {
            calls |= !matches!(name.as_str(), "Get" | "Member" | "Lookup" | "Len");
        }
    });
    calls
}

fn builds_function(statement: &mut GoStatement) -> bool {
    let mut builds = false;
    go_traversal::each_expression_in_statement(statement, |expression| {
        builds |= matches!(expression, GoExpression::Function { .. });
    });
    builds
}

fn fresh_name(
    base: &str,
    names: &mut FxHashSet<String>,
    taken: &(dyn Fn(&str) -> bool + Sync),
) -> String {
    let mut candidate = base.to_string();
    let mut suffix = 2;
    while names.contains(&candidate) || taken(&candidate) {
        candidate = format!("{base}{suffix}");
        suffix += 1;
    }
    names.insert(candidate.clone());
    candidate
}

/// Reads of the entry become reads of the value the test found.
struct Substitution<'a> {
    entry: &'a GoExpression,
    value: &'a str,
    replaced: &'a mut bool,
}

impl Walk for Substitution<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Assign { targets, values } = statement {
            // A write of the entry is no read of it.
            values.iter_mut().for_each(|value| self.expression(value));
            for target in targets.iter_mut() {
                if target != self.entry {
                    self.expression(target);
                }
            }
            return;
        }
        // A second test of the entry, `value, found2 := table[key]`, finds it where the first
        // did: `value, found2 := old, true`.
        if let GoStatement::Define { names, values } = statement
            && names.len() == 2
            && let [value] = values.as_slice()
            && value == self.entry
        {
            *values =
                vec![GoExpression::Identifier(self.value.to_string()), GoExpression::Boolean(true)];
            *self.replaced = true;
            return;
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        if value == self.entry {
            *value = GoExpression::Identifier(self.value.to_string());
            *self.replaced = true;
            return;
        }
        go_traversal::expression(self, value);
    }
}
