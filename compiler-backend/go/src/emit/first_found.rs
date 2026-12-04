//! A loop that only fills a `Maybe` while it is `Nothing` stops at the first element that fills it:
//!
//! ```go
//! for _, x := range values {
//!     if found.Tag == maybe.TagNothing && x == target {
//!         found = maybe.JustInt(x)
//!         break
//!     }
//! }
//! ```
//!
//! A `find` over an array is a fold that keeps the first `Just`. Every later step tests the tag
//! first and does nothing, so leaving the loop at once skips only those tests.

use crate::go_traversal::{self, Walk};
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoStatement};
use rayon::prelude::*;

pub(super) fn stop_at_first_found(declarations: &mut Vec<GoDeclaration>) {
    declarations.par_iter_mut().for_each(|declaration| {
        go_traversal::declaration(&mut Loops, declaration);
    });
}

struct Loops;

impl Walk for Loops {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut started_nothing: Option<String> = None;
        for statement in body.iter_mut() {
            if matches!(statement, GoStatement::Line(_)) {
                continue;
            }
            let Some(filled) = stopped_at_first_found(statement) else {
                started_nothing = made_nothing(statement);
                continue;
            };
            if started_nothing.as_deref() == Some(filled.as_str()) {
                drop_tag_test(statement);
            }
            started_nothing = None;
        }
    }
}

/// The `Maybe` a loop fills while it is `Nothing`, after the loop is made to stop once it has.
fn stopped_at_first_found(statement: &mut GoStatement) -> Option<String> {
    let (GoStatement::Range { body, .. } | GoStatement::Counting { body, .. }) = statement else {
        return None;
    };
    let GoStatement::If { condition, then, otherwise } = only_step(body)? else { return None };
    let filled = filled_while_nothing(condition, then)?;
    if !otherwise.is_empty() {
        return None;
    }
    then.push(GoStatement::Break);
    Some(filled)
}

/// A loop that starts with its `Maybe` `Nothing` stops at the first fill, so inside it the
/// `Maybe` is always `Nothing` and only the rest of the condition needs testing.
fn drop_tag_test(statement: &mut GoStatement) {
    let (GoStatement::Range { body, .. } | GoStatement::Counting { body, .. }) = statement else {
        return;
    };
    let Some(GoStatement::If { condition, .. }) = only_step(body) else { return };
    if let GoExpression::Binary { operator: GoBinaryOperator::LogicalAnd, right, .. } = condition {
        *condition = std::mem::replace(right.as_mut(), GoExpression::Boolean(true));
    }
}

fn only_step(body: &mut [GoStatement]) -> Option<&mut GoStatement> {
    let mut steps = body.iter_mut().filter(|step| !matches!(step, GoStatement::Line(_)));
    match (steps.next(), steps.next()) {
        (Some(step), None) => Some(step),
        _ => None,
    }
}

/// The `Maybe` that `then` makes a `Just` of, when `condition` first tests it to be `Nothing`.
fn filled_while_nothing(condition: &GoExpression, then: &[GoStatement]) -> Option<String> {
    let mut assignments = then.iter().filter(|step| !matches!(step, GoStatement::Line(_)));
    let (Some(GoStatement::Assign { targets, values }), None) =
        (assignments.next(), assignments.next())
    else {
        return None;
    };
    let ([GoExpression::Identifier(filled)], [value]) = (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    let tested = match condition {
        GoExpression::Binary { operator: GoBinaryOperator::LogicalAnd, left, .. } => left,
        tested => tested,
    };
    (tests_nothing(tested, filled) && is_just(value)).then(|| filled.clone())
}

/// The local a statement defines or assigns a `Nothing`, `maybe.NoInt` or a literal tagged
/// `TagNothing`.
fn made_nothing(statement: &GoStatement) -> Option<String> {
    let (name, value) = match statement {
        GoStatement::Define { names, values } => match (names.as_slice(), values.as_slice()) {
            ([name], [value]) => (name, value),
            _ => return None,
        },
        GoStatement::Assign { targets, values } => match (targets.as_slice(), values.as_slice()) {
            ([GoExpression::Identifier(name)], [value]) => (name, value),
            _ => return None,
        },
        _ => return None,
    };
    is_nothing(value).then(|| name.clone())
}

fn is_nothing(value: &GoExpression) -> bool {
    match value {
        GoExpression::Composite { fields, .. } => fields.iter().any(|(label, field)| {
            label.as_deref() == Some("Tag") && name_of(field) == Some("TagNothing")
        }),
        named => name_of(named).is_some_and(|name| {
            name.strip_prefix("No").is_some_and(|rest| rest.starts_with(char::is_uppercase))
        }),
    }
}

/// `maybe.Tag == TagNothing`.
fn tests_nothing(test: &GoExpression, maybe: &str) -> bool {
    let GoExpression::Binary { operator: GoBinaryOperator::Equal, left, right } = test else {
        return false;
    };
    let GoExpression::Field { value, name } = left.as_ref() else { return false };
    name == "Tag"
        && matches!(value.as_ref(), GoExpression::Identifier(tested) if tested == maybe)
        && name_of(right) == Some("TagNothing")
}

/// A `Just` built by its constructor function, `maybe.JustInt(x)`, or as a literal tagged
/// `TagJust`.
fn is_just(value: &GoExpression) -> bool {
    match value {
        GoExpression::Call { function, .. } => {
            name_of(function).is_some_and(|name| name.starts_with("Just"))
        }
        GoExpression::Composite { fields, .. } => fields.iter().any(|(label, field)| {
            label.as_deref() == Some("Tag") && name_of(field) == Some("TagJust")
        }),
        _ => false,
    }
}

fn name_of(expression: &GoExpression) -> Option<&str> {
    match expression {
        GoExpression::Identifier(name) | GoExpression::Qualified { name, .. } => Some(name),
        _ => None,
    }
}
