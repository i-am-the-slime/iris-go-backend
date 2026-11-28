//! A Maybe packed from a found call's two answers only to be tested and unpacked again reads
//! the answers instead:
//!
//! ```go
//! value, found := prim.CodeUnitCharAt(0, word)
//! var first maybe.Char
//! if found { first = maybe.Char(value) } else { first = maybe.NoChar }
//! if first != maybe.NoChar && rune(first) == 'a' { … }
//! ```
//!
//! tests `found && value == 'a'`. Every read of the Maybe must be such a test or unpacking, and
//! nothing may change the two answers after; the Maybe then goes.
//!
//! A Maybe struct packed under a test, as a peek packs the element at an index it tests, is
//! tested by that test: `peeked.Tag == maybe.TagJust` reads `within`, which holds the index
//! test, so that what the test proves reaches the code that the Maybe's test guards.

use rustc_hash::FxHashSet;

use crate::go_traversal::{self, each_block_in_declaration};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator,
};

use super::aliases::{mentions, writes};
use super::headers::fresh;
use super::intervals::splice;
use super::locals::NUMBERED;

pub(super) fn test_packed_tags_by_their_tests(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        let mut names = declaration.all_names();
        each_block_in_declaration(declaration, |block| {
            for position in 0..block.len() {
                test_packed_tag_at(block, position, &mut names);
            }
        });
    }
}

/// A test bound by [`test_packed_tags_by_their_tests`] that the bounds proved is read as its
/// constant.
pub(super) fn read_proven_tests(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                let Some((test, value)) = constant_test(&block[position]) else {
                    position += 1;
                    continue;
                };
                let rest = &mut block[position + 1..];
                if !test.starts_with("within")
                    || !test.contains(NUMBERED)
                    || rest.iter_mut().any(|statement| writes(statement, &test))
                {
                    position += 1;
                    continue;
                }
                for statement in rest.iter_mut() {
                    go_traversal::each_expression_in_statement(statement, |expression| {
                        if matches!(expression, GoExpression::Identifier(name) if *name == test) {
                            *expression = GoExpression::Boolean(value);
                        }
                    });
                    go_traversal::each_expression_in_statement(statement, drop_constant_conjuncts);
                }
                block.remove(position);
            }
        });
        each_block_in_declaration(declaration, enter_passed_branches);
    }
}

/// `test := true` or `test := false`.
fn constant_test(statement: &GoStatement) -> Option<(String, bool)> {
    let GoStatement::Define { names, values } = statement else { return None };
    match (names.as_slice(), values.as_slice()) {
        ([test], [GoExpression::Boolean(value)]) => Some((test.clone(), *value)),
        _ => None,
    }
}

fn enter_passed_branches(block: &mut Vec<GoStatement>) {
    let mut position = 0;
    while position < block.len() {
        let passed = match &mut block[position] {
            GoStatement::If { condition: GoExpression::Boolean(true), then, .. } => {
                std::mem::take(then)
            }
            _ => {
                position += 1;
                continue;
            }
        };
        if let Err(passed) = splice(block, position, passed) {
            if let GoStatement::If { then, otherwise, .. } = &mut block[position] {
                *then = passed;
                otherwise.clear();
            }
            position += 1;
        }
    }
}

/// `test` for `true && test` and `false || test`, which a constant left for a proven test
/// would leave.
fn drop_constant_conjuncts(expression: &mut GoExpression) {
    let GoExpression::Binary { operator, left, right } = expression else { return };
    drop_constant_conjuncts(left);
    drop_constant_conjuncts(right);
    let neutral = match operator {
        GoBinaryOperator::LogicalAnd => true,
        GoBinaryOperator::LogicalOr => false,
        _ => return,
    };
    let kept = match (left.as_ref(), right.as_ref()) {
        (GoExpression::Boolean(constant), _) if *constant == neutral => right.as_ref().clone(),
        (_, GoExpression::Boolean(constant)) if *constant == neutral => left.as_ref().clone(),
        _ => return,
    };
    *expression = kept;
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

pub(super) fn read_found_answers(declarations: &mut [GoDeclaration]) {
    for declaration in declarations {
        each_block_in_declaration(declaration, |block| {
            let mut position = 0;
            while position < block.len() {
                if !read_answers_at(block, position) {
                    position += 1;
                }
            }
        });
    }
}

struct Packed {
    maybe: String,
    value: String,
    found: String,
    nothing: GoExpression,
    unpacked: GoType,
}

fn read_answers_at(block: &mut Vec<GoStatement>, position: usize) -> bool {
    let Some(packed) = packed_at(block, position) else { return false };
    let rest = &mut block[position + 2..];
    let changed = rest.iter_mut().any(|statement| {
        writes(statement, &packed.maybe)
            || writes(statement, &packed.value)
            || writes(statement, &packed.found)
    });
    if changed {
        return false;
    }
    let mut rewritten: Vec<GoStatement> = rest.to_vec();
    for statement in &mut rewritten {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if let Some(read) = answer_read(expression, &packed) {
                *expression = read;
            }
        });
    }
    if rewritten.iter_mut().any(|statement| mentions(statement, &packed.maybe)) {
        return false;
    }
    block.truncate(position);
    block.extend(rewritten);
    true
}

/// `var maybe T` followed by `if found { maybe = T(value) } else { maybe = nothing }`.
fn packed_at(block: &[GoStatement], position: usize) -> Option<Packed> {
    let GoStatement::Variable { name: maybe, value: None, .. } = block.get(position)? else {
        return None;
    };
    let GoStatement::If { condition: GoExpression::Identifier(found), then, otherwise } =
        block.get(position + 1)?
    else {
        return None;
    };
    let ([then], [otherwise]) = (then.as_slice(), otherwise.as_slice()) else { return None };
    let packing = assigned(then, maybe)?;
    let nothing = assigned(otherwise, maybe)?;
    let GoExpression::Conversion { value, .. } = packing else { return None };
    let GoExpression::Identifier(value) = value.as_ref() else { return None };
    if !matches!(nothing, GoExpression::Qualified { .. } | GoExpression::Identifier(_)) {
        return None;
    }
    Some(Packed {
        maybe: maybe.clone(),
        value: value.clone(),
        found: found.clone(),
        nothing: nothing.clone(),
        unpacked: GoType::Rune,
    })
}

fn assigned<'s>(statement: &'s GoStatement, target: &str) -> Option<&'s GoExpression> {
    let GoStatement::Assign { targets, values } = statement else { return None };
    match (targets.as_slice(), values.as_slice()) {
        ([GoExpression::Identifier(name)], [value]) if name == target => Some(value),
        _ => None,
    }
}

/// `found` for `maybe != nothing`, `!found` for `maybe == nothing`, and `value` for
/// `rune(maybe)`.
fn answer_read(expression: &GoExpression, packed: &Packed) -> Option<GoExpression> {
    let is_maybe = |value: &GoExpression| matches!(value, GoExpression::Identifier(name) if *name == packed.maybe);
    match expression {
        GoExpression::Binary { operator, left, right }
            if operator.is_equality() && is_maybe(left) && **right == packed.nothing =>
        {
            let found = GoExpression::Identifier(packed.found.clone());
            Some(match *operator {
                GoBinaryOperator::NotEqual => found,
                _ => {
                    GoExpression::Unary { operator: GoUnaryOperator::Not, operand: Box::new(found) }
                }
            })
        }
        GoExpression::Conversion { type_, value }
            if *type_ == packed.unpacked && is_maybe(value) =>
        {
            Some(GoExpression::Identifier(packed.value.clone()))
        }
        _ => None,
    }
}
