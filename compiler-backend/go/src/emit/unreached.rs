//! Drops the declarations that no code reaches: a function, type or constant is kept only when
//! `main`, `init`, a package variable or support code refers to it, or something they reach does.
//!
//! Emission declares a struct for every data type the program's types mention, and passes after
//! it leave some without a user: `Either`s that functions now return as a value and a failure
//! apart leave their struct, its tags and its converters, the string wrapper of a writer whose
//! callers all append with the writer stays behind, and a helper whose every call was found to
//! build a constant is no longer called.
//!
//! ```go
//! type ErrorOrInt struct {
//!     Error exception.Error
//!     Int   int
//!     Tag   uint8
//! }
//!
//! const (
//!     ErrorOrIntLeft = iota
//!     ErrorOrIntRight
//! )
//! ```
//!
//! is left out when nothing that is kept names `ErrorOrInt`, `ErrorOrIntLeft` or
//! `ErrorOrIntRight`.
//!
//! - **Shape in**: every declaration of the program, in every package.
//! - **Shape out**: the functions, types, aliases, constants and tag constants reached from the
//!   roots, and the roots: `main`, `init`, package variables, whose initialisers may have
//!   effects, and support and written code, whose text is searched for the names it uses.
//! - **Why not earlier**: whether a declaration has a user is known only once every pass that
//!   rewrites calls and types has run.
//! - **Relies on**: declarations referring to each other by their global names, before packages
//!   qualify them.
//! - **Leaves for**: nothing.
//! - **Pays on**: no benchmark; the Go compiler has less to read and the code less to skip.
//! - **Fires on**: every program that tries or attempts an effect, or returns an `Either`.

use rayon::prelude::*;
use rustc_hash::FxHashMap;

use crate::syntax::{GoDeclaration, GoExpression, Reference};

pub(super) fn drop_unreached_declarations(declarations: &mut Vec<GoDeclaration>) {
    let declared = declared_names(declarations);
    let references: Vec<Vec<usize>> = declarations
        .par_iter_mut()
        .map(|declaration| referenced_declarations(declaration, &declared))
        .collect();
    let mut reached = vec![false; declarations.len()];
    let mut pending: Vec<usize> =
        (0..declarations.len()).filter(|&position| is_root(&declarations[position])).collect();
    while let Some(position) = pending.pop() {
        if !std::mem::replace(&mut reached[position], true) {
            pending.extend(references[position].iter().filter(|&&target| !reached[target]));
        }
    }
    let mut reached = reached.into_iter();
    declarations.retain(|_| reached.next().unwrap_or(true));
}

/// The declarations kept whether or not anything refers to them.
fn is_root(declaration: &GoDeclaration) -> bool {
    match declaration {
        GoDeclaration::Function { name, .. } => name == "main" || name == "init",
        GoDeclaration::Type { .. }
        | GoDeclaration::Alias { .. }
        | GoDeclaration::GenericType { .. }
        | GoDeclaration::Constants { .. }
        | GoDeclaration::Constant { .. } => false,
        GoDeclaration::Variable { .. }
        | GoDeclaration::Source { .. }
        | GoDeclaration::Written { .. } => true,
    }
}

/// The position of the declaration of each global name.
fn declared_names(declarations: &[GoDeclaration]) -> FxHashMap<String, Vec<usize>> {
    let mut declared: FxHashMap<String, Vec<usize>> = FxHashMap::default();
    for (position, declaration) in declarations.iter().enumerate() {
        match declaration {
            GoDeclaration::Constants { names, .. } => {
                for name in names {
                    declared.entry(name.clone()).or_default().push(position);
                }
            }
            declaration => {
                if let Some(name) = declaration.name() {
                    declared.entry(name.to_string()).or_default().push(position);
                }
            }
        }
    }
    declared
}

/// The positions of the declarations a declaration names.
fn referenced_declarations(
    declaration: &mut GoDeclaration,
    declared: &FxHashMap<String, Vec<usize>>,
) -> Vec<usize> {
    let mut referenced = vec![];
    let mut refer = |name: &str| {
        if let Some(positions) = declared.get(name) {
            referenced.extend_from_slice(positions);
        }
    };
    match declaration {
        GoDeclaration::Source { template: text, .. } => identifiers(text).for_each(refer),
        GoDeclaration::Written { source: text, .. } => identifiers(text).for_each(refer),
        declaration => declaration.for_each_reference_mut(&mut |reference| match reference {
            Reference::Value(
                GoExpression::Identifier(name) | GoExpression::Qualified { name, .. },
            )
            | Reference::Type(name) => refer(name),
            Reference::Value(_) | Reference::Binder(_) => {}
        }),
    }
    referenced.sort_unstable();
    referenced.dedup();
    referenced
}

/// The words of Go source that may name a declaration.
fn identifiers(text: &str) -> impl Iterator<Item = &str> {
    text.split(|character: char| !(character.is_alphanumeric() || character == '_'))
        .filter(|word| !word.is_empty())
}
