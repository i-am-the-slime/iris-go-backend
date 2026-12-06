//! A Maybe struct packed under a test, as a peek packs the element at an index it tests, is
//! tested by that test: `peeked.Tag == maybe.TagJust` reads `within`, which holds the index
//! test, so that what the test proves reaches the code that the Maybe's test guards.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use crate::go_traversal::{self, each_block_in_declaration};
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoUnaryOperator};

use super::aliases::writes;
use super::headers::fresh;

pub(super) fn test_packed_tags_by_their_tests(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        let mut names = declaration.all_names();
        each_block_in_declaration(declaration, |block| {
            for position in 0..block.len() {
                test_packed_tag_at(block, position, &mut names);
            }
        });
    });
}

/// `var maybe T` followed by `if test { maybe = JustT(value) } else { maybe = NoT }`, with the
/// test bound to a name of its own when the Maybe's tag is tested after.
fn test_packed_tag_at(
    block: &mut Vec<GoStatement>,
    position: usize,
    names: &mut FxHashSet<String>,
) {
    let Some(GoStatement::Variable { name: maybe, value: None, .. }) = block.get(position) else {
        return;
    };
    let maybe = maybe.clone();
    let Some(GoStatement::If { condition, then, otherwise }) = block.get(position + 1) else {
        return;
    };
    let ([then], [otherwise]) = (then.as_slice(), otherwise.as_slice()) else { return };
    let (Some(just), Some(nothing)) = (assigned(then, &maybe), assigned(otherwise, &maybe)) else {
        return;
    };
    let packs_just = matches!(just, GoExpression::Call { function, .. }
        if name_of(function).is_some_and(|name| name.starts_with("Just")));
    let packs_nothing = name_of(nothing).is_some_and(|name| name.starts_with("No"));
    if !packs_just || !packs_nothing {
        return;
    }
    let named = match condition {
        GoExpression::Identifier(test) => Some(test.clone()),
        _ => None,
    };
    let rest = &mut block[position + 2..];
    if rest.iter_mut().any(|statement| writes(statement, &maybe)) {
        return;
    }
    let test = named.clone().unwrap_or_else(|| fresh("within", names));
    let mut tested = false;
    for statement in rest.iter_mut() {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if let Some(read) = tag_test(expression, &maybe, &test) {
                *expression = read;
                tested = true;
            }
        });
    }
    if !tested || named.is_some() {
        return;
    }
    let GoStatement::If { condition, .. } = &mut block[position + 1] else { unreachable!() };
    let condition = std::mem::replace(condition, GoExpression::Identifier(test.clone()));
    block.insert(position, GoStatement::Define { names: vec![test], values: vec![condition] });
}

fn name_of(expression: &GoExpression) -> Option<&str> {
    match expression {
        GoExpression::Identifier(name) | GoExpression::Qualified { name, .. } => Some(name),
        _ => None,
    }
}

/// `test` for `maybe.Tag == TagJust` and `maybe.Tag != TagNothing`, `!test` for the others.
fn tag_test(expression: &GoExpression, maybe: &str, test: &str) -> Option<GoExpression> {
    let GoExpression::Binary { operator, left, right } = expression else { return None };
    if !operator.is_equality() {
        return None;
    }
    let GoExpression::Field { value, name } = left.as_ref() else { return None };
    if name != "Tag" || !matches!(value.as_ref(), GoExpression::Identifier(name) if name == maybe) {
        return None;
    }
    let just = match name_of(right)? {
        "TagJust" => true,
        "TagNothing" => false,
        _ => return None,
    };
    let holds = just == (*operator == GoBinaryOperator::Equal);
    let test = GoExpression::Identifier(test.to_string());
    Some(match holds {
        true => test,
        false => GoExpression::Unary { operator: GoUnaryOperator::Not, operand: Box::new(test) },
    })
}

fn assigned<'s>(statement: &'s GoStatement, target: &str) -> Option<&'s GoExpression> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    match (targets.as_slice(), values.as_slice()) {
        ([GoExpression::Identifier(name)], [value]) if name == target => Some(value),
        _ => None,
    }
}
