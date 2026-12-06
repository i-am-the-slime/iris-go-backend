//! A project's Go foreign may take or return a sized number, `func Sleep(milliseconds int32)`,
//! where the generated code holds Ints as `int` and Numbers as `float64`: a call converts its
//! arguments to the declared types and its result back. Only the sized numbers that stand for an
//! Int or a Number of the foreign's PureScript type are converted (specialization notes them in
//! [`Monotypes::sized_foreign_signatures`]); an `int32` that represents a foreign data type is
//! already what the generated code holds.

use rustc_hash::FxHashMap;

use crate::foreign::ForeignSignature;
use crate::go_traversal::{self, Walk};
use crate::monotype::Monotypes;
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType};

pub(super) fn convert_sized_foreign_calls(
    declarations: &mut [GoDeclaration],
    monotypes: &Monotypes,
) {
    let signatures = &monotypes.sized_foreign_signatures;
    if signatures.is_empty() {
        return;
    }
    let mut calls = SizedCalls { signatures };
    for declaration in declarations.iter_mut() {
        go_traversal::declaration(&mut calls, declaration);
    }
}

struct SizedCalls<'p> {
    signatures: &'p FxHashMap<(String, String), ForeignSignature>,
}

impl SizedCalls<'_> {
    /// Converts a call's arguments to the sized numbers its foreign takes, and says what its
    /// sized result is held as: Int's `int`, or Number's `float64` for a `float32`.
    fn convert_arguments(&self, call: &mut GoExpression) -> Option<GoType> {
        let GoExpression::Call { function, arguments } = call else { return None };
        let signature = self.sized_signature(function)?;
        for (argument, sized) in arguments.iter_mut().zip(&signature.sized_parameters) {
            let Some(sized) = sized else { continue };
            let literal = matches!(
                argument.unattributed(),
                GoExpression::Integer(_) | GoExpression::Float(_)
            );
            if !literal {
                convert(argument, GoType::Named(sized.clone()));
            }
        }
        let sized = signature.sized_result.as_deref()?;
        Some(if sized == "float32" { GoType::Float64 } else { GoType::Int })
    }

    /// The signature of the project foreign a call calls, where it takes or returns a sized
    /// number that holds an Int or a Number.
    fn sized_signature(&self, function: &GoExpression) -> Option<&ForeignSignature> {
        let function = match function.unattributed() {
            GoExpression::Instantiation { function, .. } => function.unattributed(),
            function => function,
        };
        let GoExpression::Qualified { package, name } = function else { return None };
        self.signatures.get(&(package.name().to_string(), name.clone()))
    }
}

impl Walk for SizedCalls<'_> {
    /// A call whose result is dropped keeps it as the foreign returns it.
    fn statement(&mut self, statement: &mut GoStatement) {
        let GoStatement::Expression(call) = statement else {
            return go_traversal::statement(self, statement);
        };
        let call = unattributed(call);
        go_traversal::expression(self, call);
        self.convert_arguments(call);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        if let Some(held) = self.convert_arguments(value) {
            convert(value, held);
        }
    }
}

fn unattributed(value: &mut GoExpression) -> &mut GoExpression {
    match value {
        GoExpression::Attributed { value, .. } => unattributed(value),
        value => value,
    }
}

fn convert(value: &mut GoExpression, type_: GoType) {
    let held = std::mem::replace(value, GoExpression::Integer(0));
    *value = GoExpression::Conversion { type_, value: Box::new(held) };
}
