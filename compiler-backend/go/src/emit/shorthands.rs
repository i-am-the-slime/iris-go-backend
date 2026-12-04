//! Shorter Go for what emission spells out:
//!
//! - an integer chosen as the larger or smaller of two, `var r int; if x < 0 { r = 0 } else
//!   { r = x }`, is Go's `r := max(x, 0)`; for floats the two disagree on -0;
//! - a constant compared with a length, `1 < len(xs)`, is `len(xs) > 1`;
//! - a scalar declared and then given an element or a call's result, `var x int; x = xs[i]`, is
//!   `x := xs[i]`;
//! - a Number variable given a constant, `var x float64 = 0.0`, is `x := 0.0`, and an Int
//!   variable given one, `var n int = 0`, is `n := 0`.

use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoStatement, GoType,
};
use rayon::prelude::*;

pub(super) fn use_shorthands(declarations: &mut [GoDeclaration]) {
    declarations.par_iter_mut().for_each(|declaration| {
        go_traversal::declaration(&mut Shorthands, declaration);
        if let GoDeclaration::Function { result: Some(result), body, .. } = declaration {
            ReturnedConstants { result }.block(body);
        }
    });
}

/// `return int64(1)` from a function whose result is an `int64` is `return 1`: the result gives
/// the constant its type.
struct ReturnedConstants<'a> {
    result: &'a GoType,
}

impl Walk for ReturnedConstants<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        if let GoStatement::Return(Some(GoExpression::Conversion { type_, value })) = statement
            && type_ == self.result
            && is_integer(type_)
            && matches!(**value, GoExpression::Integer(_))
        {
            let constant = std::mem::replace(&mut **value, GoExpression::Integer(0));
            *statement = GoStatement::Return(Some(constant));
            return;
        }
        go_traversal::statement(self, statement);
    }

    // A function literal returns its own result.
    fn expression(&mut self, value: &mut GoExpression) {
        if !matches!(value, GoExpression::Function { .. }) {
            go_traversal::expression(self, value);
        }
    }
}

struct Shorthands;

impl Walk for Shorthands {
    fn block(&mut self, body: &mut Vec<GoStatement>) {
        body.iter_mut().for_each(|statement| self.statement(statement));
        let mut position = 0;
        while position + 1 < body.len() {
            if let Some(chosen) = extremum(&body[position], &body[position + 1]) {
                body.splice(position..position + 2, [chosen]);
            }
            position += 1;
        }
        let mut position = 0;
        while position + 1 < body.len() {
            if let Some(defined) = defined_at_once(&body[position], &body[position + 1]) {
                body.splice(position..position + 2, [defined]);
            }
            position += 1;
        }
        for statement in body.iter_mut() {
            if let GoStatement::Variable { name, type_, value: Some(value) } = statement
                && match type_ {
                    GoType::Float64 => is_float_constant(value),
                    GoType::Int => super::operators::is_integer_constant(value),
                    _ => false,
                }
            {
                let value = std::mem::replace(value, GoExpression::Integer(0));
                *statement =
                    GoStatement::Define { names: vec![std::mem::take(name)], values: vec![value] };
            }
        }
    }

    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        if let GoExpression::Binary { operator, left, right } = value
            && let Some(flipped) = operator.swapped_comparison()
            && is_length(right)
            && matches!(**left, GoExpression::Integer(_))
        {
            *operator = flipped;
            std::mem::swap(left, right);
        }
    }
}

/// `var x int; x = xs[i]` as `x := xs[i]`: a scalar declared and then given a value it reads
/// from a slice or a call, which has the declared type, as nothing else assigns to a
/// predeclared type.
fn defined_at_once(declared: &GoStatement, assigned: &GoStatement) -> Option<GoStatement> {
    let GoStatement::Variable { name, type_, value: None } = declared else { return None };
    let GoStatement::Assign { targets, values } = assigned else { return None };
    let ([GoExpression::Identifier(target)], [value]) = (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    let scalar = matches!(type_, GoType::Int | GoType::Float64 | GoType::Bool | GoType::String);
    // `min` and `max` of constants are an untyped constant, which `:=` would type by default.
    let typed = match value {
        GoExpression::Index { .. } => true,
        GoExpression::Call { function, .. } => {
            !function.is_builtin(GoBuiltin::Min) && !function.is_builtin(GoBuiltin::Max)
        }
        _ => false,
    };
    if target != name || !scalar || !typed || reads(value, name) {
        return None;
    }
    Some(GoStatement::Define { names: vec![name.clone()], values: vec![value.clone()] })
}

fn reads(value: &GoExpression, name: &str) -> bool {
    let mut found = false;
    go_traversal::each_expression_in_statement(
        &mut GoStatement::Expression(value.clone()),
        |expression| found |= matches!(expression, GoExpression::Identifier(read) if read == name),
    );
    found
}

/// `var r T; if a < b { r = b } else { r = a }` as `r := max(a, b)`, and likewise `min`.
fn extremum(declared: &GoStatement, chosen: &GoStatement) -> Option<GoStatement> {
    let GoStatement::Variable { name, type_, value: None } = declared else { return None };
    if !is_integer(type_) {
        return None;
    }
    let GoStatement::If { condition, then, otherwise } = chosen else { return None };
    let GoExpression::Binary { operator, left, right } = condition else { return None };
    let less = match *operator {
        GoBinaryOperator::LessThan | GoBinaryOperator::LessThanOrEqual => true,
        GoBinaryOperator::GreaterThan | GoBinaryOperator::GreaterThanOrEqual => false,
        _ => return None,
    };
    let (then, otherwise) = (assigned(then, name)?, assigned(otherwise, name)?);
    let picks = |taken: &GoExpression, operand: &GoExpression| same_operand(taken, operand);
    let larger = if picks(then, right) && picks(otherwise, left) {
        less
    } else if picks(then, left) && picks(otherwise, right) {
        !less
    } else {
        return None;
    };
    let function = if larger { GoBuiltin::Max } else { GoBuiltin::Min };
    let call = GoExpression::Call {
        function: Box::new(GoExpression::builtin(function)),
        arguments: vec![(**left).clone(), (**right).clone()],
    };
    // Two untyped constants would give the result an untyped constant's default type.
    if matches!(**left, GoExpression::Integer(_)) && matches!(**right, GoExpression::Integer(_)) {
        return None;
    }
    Some(GoStatement::Define { names: vec![name.clone()], values: vec![call] })
}

/// The value of a branch that only assigns `name`.
fn assigned<'b>(branch: &'b [GoStatement], name: &str) -> Option<&'b GoExpression> {
    let [GoStatement::Assign { targets, values }] = branch else { return None };
    let ([GoExpression::Identifier(target)], [value]) = (targets.as_slice(), values.as_slice())
    else {
        return None;
    };
    (target == name).then_some(value)
}

/// The same operand, read without calling anything.
fn same_operand(left: &GoExpression, right: &GoExpression) -> bool {
    match (left, right) {
        (GoExpression::Identifier(left), GoExpression::Identifier(right)) => left == right,
        (GoExpression::Integer(left), GoExpression::Integer(right)) => left == right,
        (
            GoExpression::Field { value: left, name: left_name },
            GoExpression::Field { value: right, name: right_name },
        ) => left_name == right_name && same_operand(left, right),
        (
            GoExpression::Binary { operator, left, right },
            GoExpression::Binary { operator: other, left: other_left, right: other_right },
        ) => {
            operator == other && same_operand(left, other_left) && same_operand(right, other_right)
        }
        _ => false,
    }
}

fn is_integer(type_: &GoType) -> bool {
    match type_ {
        GoType::Int => true,
        GoType::Named(name) => matches!(name.as_str(), "int32" | "int64" | "uint64"),
        _ => false,
    }
}

/// A constant that Go reads as a float without a type: it has a point or an exponent.
fn is_float_constant(value: &GoExpression) -> bool {
    matches!(value, GoExpression::Float(text) if text.contains(['.', 'e', 'E']))
}

/// `len(xs)`.
fn is_length(value: &GoExpression) -> bool {
    let GoExpression::Call { function, arguments } = value else { return false };
    function.is_builtin(GoBuiltin::Len) && arguments.len() == 1
}
