use rustc_hash::FxHashMap;

use super::EitherShape;
use super::values::{CALL_MARK, LITERAL_MARK};
use crate::foreign::ForeignPackages;
use crate::go_traversal;
use crate::naming::capitalise;
use crate::primitives::RESULTS_VARIANTS;
use crate::syntax::{GoDeclaration, GoExpression, GoType};

struct Variant {
    package: String,
    foreign: String,
    results: String,
}

/// The runtime functions with a results variant: their package, name and the variant's name.
/// Effect.Exception's `try` and MonadError's `try` for Effect and Aff catch with these, so their
/// result reads as `value, err := direct.CatchExceptionResults(...)`.
const RUNTIME_RESULTS_VARIANTS: &[(&str, &str, &str)] = &[
    ("direct", "CatchException", "CatchExceptionResults"),
    ("direct", "CatchError", "CatchErrorResults"),
];

impl Variant {
    /// The variant's function in place of the call's, in the call's package.
    fn function(&self, function: &GoExpression) -> GoExpression {
        match function.unattributed() {
            GoExpression::Qualified { package, .. } => {
                GoExpression::Qualified { package: package.clone(), name: self.results.clone() }
            }
            GoExpression::Instantiation { function, .. } => self.function(function),
            _ => unreachable!("invariant violated: a results variant is a qualified function"),
        }
    }
}

pub(super) struct Variants {
    variants: Vec<Variant>,
}

impl Variants {
    pub(super) fn provided(foreign: &ForeignPackages) -> Variants {
        let variants = RESULTS_VARIANTS
            .iter()
            .filter(|known| foreign.provides(known.module))
            .map(|known| Variant {
                package: ForeignPackages::package_name(known.module),
                foreign: capitalise(known.foreign),
                results: capitalise(known.results),
            })
            .filter(|variant| foreign.signature(&variant.package, &variant.results).is_some());
        let runtime = RUNTIME_RESULTS_VARIANTS.iter().map(|&(package, foreign, results)| Variant {
            package: package.into(),
            foreign: foreign.into(),
            results: results.into(),
        });
        Variants { variants: variants.chain(runtime).collect() }
    }

    pub(super) fn either_built(
        &self,
        function: &GoExpression,
        arguments: &[GoExpression],
        shapes: &FxHashMap<String, EitherShape>,
    ) -> Option<String> {
        self.variant(function)?;
        either_every_literal_builds(arguments, shapes)
    }

    fn variant(&self, function: &GoExpression) -> Option<&Variant> {
        let (package, name) = qualified_name(function)?;
        self.variants.iter().find(|variant| variant.package == package && variant.foreign == name)
    }

    pub(super) fn call(
        &self,
        declarations: &mut [GoDeclaration],
        shapes: &FxHashMap<String, EitherShape>,
    ) -> bool {
        if self.variants.is_empty() {
            return false;
        }
        let mut called = false;
        for declaration in declarations.iter_mut() {
            go_traversal::each_expression_in_declaration(declaration, |expression| {
                if let Some(call) = self.results_variant_call(expression, shapes) {
                    *expression = call;
                    called = true;
                }
            });
        }
        called
    }

    fn results_variant_call(
        &self,
        expression: &mut GoExpression,
        shapes: &FxHashMap<String, EitherShape>,
    ) -> Option<GoExpression> {
        let GoExpression::Call { function, arguments } = expression else { return None };
        let variant = self.variant(function)?;
        let shape = either_every_literal_builds(arguments, shapes)?;
        let function = variant.function(function);
        let literals = std::mem::take(arguments)
            .into_iter()
            .map(|literal| marked(LITERAL_MARK, &shape, vec![literal]));
        let mut marked_arguments = vec![function];
        marked_arguments.extend(literals);
        Some(marked(CALL_MARK, &shape, marked_arguments))
    }
}

fn qualified_name(function: &GoExpression) -> Option<(&str, &str)> {
    match function.unattributed() {
        GoExpression::Qualified { package, name } => Some((package.name(), name)),
        GoExpression::Instantiation { function, .. } => qualified_name(function),
        _ => None,
    }
}

fn either_every_literal_builds(
    arguments: &[GoExpression],
    shapes: &FxHashMap<String, EitherShape>,
) -> Option<String> {
    let mut built: Option<&str> = None;
    for argument in arguments {
        let GoExpression::Function { result, .. } = argument.unattributed() else { return None };
        let Some(GoType::Named(either)) = result else { return None };
        if !shapes.contains_key(either) || built.is_some_and(|built| built != either) {
            return None;
        }
        built = Some(either);
    }
    built.map(str::to_string)
}

fn marked(mark: &str, shape: &str, arguments: Vec<GoExpression>) -> GoExpression {
    GoExpression::Call {
        function: Box::new(GoExpression::Identifier(format!("{mark}{shape}"))),
        arguments,
    }
}

/// A runtime function that calls back with an `Either Error a`, and its variant whose callbacks
/// take the value and the failure apart, as `func(a A, err ErrorFailure)`, which needs neither
/// the constructors nor the tests of the `Either`.
pub(super) struct CallbackVariant {
    package: &'static str,
    foreign: &'static str,
    arity: usize,
    /// The arguments the variant does without.
    pub(super) dropped: &'static [usize],
    /// The arguments whose types name the `Either` types the callbacks take.
    pub(super) eithers: &'static [usize],
    results: &'static str,
    /// Whether it returns the `Right` value of the `Either` it calls back with.
    pub(super) returns_right: bool,
}

const CALLBACK_VARIANTS: &[CallbackVariant] = &[
    CallbackVariant {
        package: "aff",
        foreign: "MakeAffDirect",
        arity: 4,
        dropped: &[0, 1, 2],
        eithers: &[0],
        results: "MakeAffResults",
        returns_right: true,
    },
    CallbackVariant {
        package: "aff",
        foreign: "FiberFields",
        arity: 5,
        dropped: &[1, 2, 3],
        eithers: &[1, 3],
        results: "FiberFieldsResults",
        returns_right: false,
    },
    CallbackVariant {
        package: "avar",
        foreign: "PutVar",
        arity: 5,
        dropped: &[0, 1],
        eithers: &[0],
        results: "PutVarResults",
        returns_right: false,
    },
    CallbackVariant {
        package: "avar",
        foreign: "TakeVar",
        arity: 4,
        dropped: &[0, 1],
        eithers: &[0],
        results: "TakeVarResults",
        returns_right: false,
    },
    CallbackVariant {
        package: "avar",
        foreign: "ReadVar",
        arity: 4,
        dropped: &[0, 1],
        eithers: &[0],
        results: "ReadVarResults",
        returns_right: false,
    },
];

impl CallbackVariant {
    pub(super) fn of(function: &GoExpression, arity: usize) -> Option<&'static CallbackVariant> {
        let (package, name) = qualified_name(function)?;
        CALLBACK_VARIANTS.iter().find(|variant| {
            variant.package == package && variant.foreign == name && variant.arity == arity
        })
    }

    /// The variant's function, in place of the call's.
    pub(super) fn function(&self, function: &GoExpression) -> GoExpression {
        match function.unattributed() {
            GoExpression::Qualified { package, .. } => {
                GoExpression::Qualified { package: package.clone(), name: self.results.into() }
            }
            GoExpression::Instantiation { function, .. } => self.function(function),
            _ => unreachable!("invariant violated: a callback variant is a qualified function"),
        }
    }
}
