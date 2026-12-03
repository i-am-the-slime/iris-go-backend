//! A project's Go foreign may take or return a sized number, `func Sleep(milliseconds int32)`,
//! where the generated code holds Ints as `int` and Numbers as `float64`: a call converts its
//! arguments to the declared types and its result back.

use crate::foreign::{ForeignPackages, ForeignSignature};
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType};

pub(super) fn convert_sized_foreign_calls(
    declarations: &mut [GoDeclaration],
    foreign_packages: &ForeignPackages,
) {
    let mut signatures =
        foreign_packages.sources.iter().flat_map(|source| source.opacity.signatures.values());
    if !signatures.any(is_sized) {
        return;
    }
    let mut calls = SizedCalls { foreign_packages };
    for declaration in declarations.iter_mut() {
        go_traversal::declaration(&mut calls, declaration);
    }
}

fn is_sized(signature: &ForeignSignature) -> bool {
    signature.sized_result.is_some() || signature.sized_parameters.iter().any(Option::is_some)
}

struct SizedCalls<'p> {
    foreign_packages: &'p ForeignPackages,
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
    /// number.
    fn sized_signature(&self, function: &GoExpression) -> Option<&ForeignSignature> {
        let function = match function.unattributed() {
            GoExpression::Instantiation { function, .. } => function.unattributed(),
            function => function,
        };
        let GoExpression::Qualified { package, name } = function else { return None };
        let source = self
            .foreign_packages
            .sources
            .iter()
            .find(|source| ForeignPackages::package_name(&source.module) == package.name())?;
        source.opacity.signatures.get(name).filter(|signature| is_sized(signature))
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
