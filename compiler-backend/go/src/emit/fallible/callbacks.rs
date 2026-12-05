//! Function values that take an `Either` take Go's `(A, EFailure)` instead.
//!
//! A callback such as the one `makeAff` registers with, `Either Error a -> Effect Unit`, is
//! called with a `Left` or a `Right` that the caller builds only for the callback to ask which
//! it is. Where only generated code makes and calls the values of such a function type, as
//! `values` decides, the type takes the `Right` value and a failure instead, and the runtime
//! functions that call back, such as `aff.MakeAffDirect`, are called as their variants for such
//! callbacks, such as `aff.MakeAffResults`:
//!
//! ```go
//! message := aff.MakeAffResults(func(k func(string, either.ErrorFailure)) func(exception.Error) {
//!     return later(func(x exception.Error) {
//!         k("", either.ErrorFailure{Failed: true, Left: x})
//!     }, func(x string) {
//!         k(x, either.ErrorFailure{})
//!     })
//! })
//! ```
//!
//! A literal of such a type reads its two parameters where it only asks the `Either` for its tag
//! and its fields, and builds the `Either` from them first otherwise; a call passes a construction
//! as its two parts, and any other `Either` through `EResults`.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::conventions::Conventions;
use super::rewrite::{take_calls_apart, take_parameter_apart};
use super::syntax::reads;
use super::values::{TAKING_CALL_MARK, TAKING_LITERAL_MARK};
use super::zeros::Zeros;
use super::{Conversion, EitherShape, converter, nil};
use crate::emit::{call, identifier_expression};
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType};

/// Rewrites the marked calls and literals of the function types taking an `Either` that take it
/// apart. The converters the rewritten code calls for.
pub(super) fn take_callbacks_apart(
    declarations: &mut [GoDeclaration],
    shapes: &FxHashMap<String, EitherShape>,
    zeros: &Zeros,
) -> FxHashMap<(String, Conversion), String> {
    let mut conventions = Conventions::default();
    for shape in shapes.keys() {
        let at_second = FxHashMap::from_iter([(1, shape.clone())]);
        conventions.split_parameters.insert(format!("{TAKING_CALL_MARK}{shape}"), at_second);
    }
    let rewritten = declarations.par_iter_mut().map(|declaration| {
        let mut converters = FxHashMap::default();
        if !marks_in(declaration) {
            return converters;
        }
        let names = declaration.all_names();
        let mut taking =
            Taking { shapes, zeros, conventions: &conventions, converters: &mut converters, names };
        go_traversal::declaration(&mut taking, declaration);
        if marks_in(declaration) {
            take_calls_apart(
                declaration,
                taking.conventions,
                shapes,
                zeros,
                taking.converters,
                &mut taking.names,
            );
            go_traversal::each_expression_in_declaration(declaration, unmark_split_call);
        }
        let mut calls = RemainingCalls { taking: &mut taking };
        go_traversal::declaration(&mut calls, declaration);
        converters
    });
    let rewritten: Vec<FxHashMap<(String, Conversion), String>> = rewritten.collect();
    let mut converters = FxHashMap::default();
    rewritten.into_iter().for_each(|wanted| converters.extend(wanted));
    converters
}

fn marks_in(declaration: &mut GoDeclaration) -> bool {
    let mut found = false;
    go_traversal::each_expression_in_declaration(declaration, |expression| {
        found |= marked(expression, TAKING_LITERAL_MARK).is_some()
            || marked(expression, TAKING_CALL_MARK).is_some();
    });
    found
}

/// The `Either` of a marked call with the mark.
fn marked<'e>(expression: &'e GoExpression, mark: &str) -> Option<&'e str> {
    let GoExpression::Call { function, .. } = expression else { return None };
    let GoExpression::Identifier(head) = function.unattributed() else { return None };
    head.strip_prefix(mark)
}

struct Taking<'t> {
    shapes: &'t FxHashMap<String, EitherShape>,
    zeros: &'t Zeros,
    conventions: &'t Conventions,
    converters: &'t mut FxHashMap<(String, Conversion), String>,
    names: FxHashSet<String>,
}

/// Walks the expressions inner ones first, so that a literal is taken apart after the literals in
/// it: each takes apart the calls in its body, which then no longer carry a mark.
impl Walk for Taking<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        if let Some(shape) = marked(value, TAKING_CALL_MARK).map(str::to_string) {
            self.pass_other_eithers_whole(value, &shape);
        } else if marked(value, TAKING_LITERAL_MARK).is_some() {
            let GoExpression::Call { mut arguments, .. } = std::mem::replace(value, nil()) else {
                unreachable!("invariant violated: a mark is a call")
            };
            let mut literal = arguments.pop().expect("invariant violated: a marked literal");
            self.literal(&mut literal);
            *value = literal;
        }
    }
}

impl Taking<'_> {
    /// `f(EResults(e))` for a marked call passing an `Either` that is neither a local nor a
    /// construction, which Go spreads into the two parameters.
    fn pass_other_eithers_whole(&mut self, value: &mut GoExpression, shape: &str) {
        let GoExpression::Call { arguments, .. } = value else { return };
        let [_, either] = arguments.as_slice() else { return };
        let plain = matches!(either.unattributed(), GoExpression::Identifier(_))
            || self.shapes[shape].construction(either).is_some();
        if !plain {
            *value = self.whole(std::mem::replace(value, nil()), shape);
        }
    }

    /// `f(EResults(e))` for the marked `§taking-call:E(f, e)`.
    fn whole(&mut self, marked: GoExpression, shape: &str) -> GoExpression {
        let GoExpression::Call { mut arguments, .. } = marked else {
            unreachable!("invariant violated: a mark is a call")
        };
        let either = arguments.pop().expect("invariant violated: a marked call's Either");
        let function = arguments.pop().expect("invariant violated: a marked call's function");
        let results = converter(self.converters, shape, Conversion::Results);
        call(function, vec![call(identifier_expression(&results), vec![either])])
    }

    fn literal(&mut self, literal: &mut GoExpression) {
        if let GoExpression::Attributed { value, .. } = literal {
            return self.literal(value);
        }
        let GoExpression::Function { parameters, body, .. } = literal else {
            unreachable!("invariant violated: a marked literal is a function")
        };
        let GoType::Named(shape) = &parameters[0].1 else {
            unreachable!("invariant violated: a marked literal takes an Either")
        };
        let mut conventions = Conventions::default();
        conventions.split_parameters = self.conventions.split_parameters.clone();
        let at_first = FxHashMap::from_iter([(0, shape.clone())]);
        conventions.split_parameters.insert(TAKING_LITERAL_MARK.to_string(), at_first);
        if parameters[0].0 == "_" {
            parameters[0].0 = crate::emit::inlining::fresh("either", &mut self.names);
        }
        take_parameter_apart(
            parameters,
            body,
            &conventions,
            self.shapes,
            self.zeros,
            self.converters,
            &mut self.names,
        );
        let names: FxHashSet<String> = parameters.iter().map(|(name, _)| name.clone()).collect();
        let read = reads(body, &names);
        for (parameter, _) in parameters.iter_mut() {
            if !read.contains_key(parameter.as_str()) {
                *parameter = "_".into();
            }
        }
        unmark_split_calls(body);
    }
}

/// `f(value, err)` for the calls a literal's rewrite passed an `Either` to apart.
fn unmark_split_calls(body: &mut [GoStatement]) {
    for statement in body.iter_mut() {
        go_traversal::each_expression_in_statement(statement, unmark_split_call);
    }
}

fn unmark_split_call(expression: &mut GoExpression) {
    if marked(expression, TAKING_CALL_MARK).is_some()
        && let GoExpression::Call { function, arguments } = expression
        && arguments.len() == 3
    {
        **function = arguments.remove(0);
    }
}

/// Takes apart the marked calls outside the literals taken apart.
struct RemainingCalls<'r, 't> {
    taking: &'r mut Taking<'t>,
}

impl Walk for RemainingCalls<'_, '_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        let Some(shape) = marked(value, TAKING_CALL_MARK).map(str::to_string) else { return };
        let marked = std::mem::replace(value, nil());
        let GoExpression::Call { arguments, .. } = &marked else { return };
        let construction = self.taking.shapes[&shape].construction(&arguments[1]);
        *value = match construction {
            Some((left, field)) => self.taking.constructed(marked, &shape, left, field),
            None => self.taking.whole(marked, &shape),
        };
    }
}

impl Taking<'_> {
    /// `f(zero, EFailure{Failed: true, Left: x})` for a call passing `Left(x)`, and `f(x,
    /// EFailure{})` for one passing `Right(x)`.
    fn constructed(
        &mut self,
        marked: GoExpression,
        shape: &str,
        left: bool,
        field: Option<GoExpression>,
    ) -> GoExpression {
        let GoExpression::Call { mut arguments, .. } = marked else {
            unreachable!("invariant violated: a mark is a call")
        };
        let function = arguments.remove(0);
        let either = &self.shapes[shape];
        let side = if left { &either.left } else { &either.right };
        let field = field.unwrap_or_else(|| self.zeros.zero(side));
        let arguments = match left {
            true => vec![self.zeros.zero(&either.right), either.failed_with(field)],
            false => vec![field, either.no_failure()],
        };
        call(function, arguments)
    }
}
