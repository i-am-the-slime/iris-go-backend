//! A typed value that meets an erased slot is converted to its type's erased layout, which
//! remembers the typed value in `Origin`, and the conversion back returns what it remembers. When
//! nothing but that conversion back ever reads the erased layout, the conversion to it builds no
//! more than the remembered value:
//!
//! ```go
//! func Convert10(value FreeVariantFEmpty) *Free {
//!     return &Free{FreeView: Convert6(value.FreeViewVariantFValVal), CatList: Convert9(value.CatList), Origin: value}
//! }
//! ```
//!
//! becomes
//!
//! ```go
//! func Convert10(value FreeVariantFEmpty) *Free {
//!     return &Free{Origin: value}
//! }
//! ```
//!
//! Converting a recursive value builds its whole structure again, so an interpreter loop that
//! hands a `Free` monad's continuation queue through an erased functor (`VariantF`'s `map`, which
//! purescript-run calls at every step) and takes it back converted the queue at every step:
//! quadratic in the queue's length.
//!
//! - **Shape in**: every declaration of the program, with the converters among the support
//!   declarations and the pairs of conversions there and back whose erased layout remembers.
//! - **Shape out**: the same, with the conversion to such an erased layout keeping only the
//!   remembered value, where the erased layout's values are read nowhere but in the conversion
//!   back to that typed layout: no code names its type, a type mentioning it, or their tags,
//!   except to assert an erased value to it for that conversion, no other converter takes it,
//!   and the conversion to it is called only where its result is passed on or returned whole.
//! - **Why not earlier**: whether a layout is read anywhere is known once all code is emitted.
//! - **Relies on**: declarations referring to each other by their global names, before packages
//!   qualify them; every value of an erased layout entering code through a parameter, a result,
//!   a variable or an assertion that names its type.
//! - **Leaves for**: dropping unreached declarations, which removes the conversions of the
//!   erased layout's parts that nothing calls any more.
//! - **Pays on**: purescript-run interpreters (Run.interpret, runState, runReader) over long
//!   programs: a bank simulation of 2,500 commands a day runs in about a second instead of 72.
//! - **Fires on**: programs that pass a typed recursive structure through an erased slot and back,
//!   such as `Run` through `VariantF`.

use rustc_hash::{FxHashMap, FxHashSet};

use crate::go_traversal::{self, Walk};
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType};

/// A typed layout's conversion to an erased layout that remembers it, and the one back.
pub(super) struct RoundTripPair {
    pub(super) erased: String,
    pub(super) typed: String,
    /// The position of the conversion to the erased layout among the support declarations.
    pub(super) erase: usize,
    /// The name of the conversion back.
    pub(super) restore: String,
}

pub(super) fn erase_by_remembering(
    support: &mut [GoDeclaration],
    program: &mut [GoDeclaration],
    pairs: Vec<RoundTripPair>,
    converters: &FxHashSet<String>,
) {
    if pairs.is_empty() {
        return;
    }
    let mentioners = mentioners(support, program);
    let pairs: Vec<(RoundTripPair, FxHashSet<String>)> = pairs
        .into_iter()
        .filter_map(|pair| {
            let names = mentioning(&pair.erased, &mentioners);
            (!names.contains(&pair.typed)).then_some((pair, names))
        })
        .collect();
    let interesting: FxHashSet<String> =
        pairs.iter().flat_map(|(_, names)| names.iter().cloned()).collect();
    let conversions = Conversions::of(support, converters);
    let mut census = Census {
        restores: pairs
            .iter()
            .map(|(pair, _)| (pair.restore.clone(), pair.erased.clone()))
            .collect(),
        producers: conversions
            .results
            .iter()
            .filter(|(_, result)| interesting.contains(*result))
            .map(|(converter, result)| (converter.clone(), result.clone()))
            .collect(),
        interesting,
        ..Census::default()
    };
    for declaration in support.iter_mut().chain(program.iter_mut()) {
        let converter = matches!(declaration, GoDeclaration::Function { name, .. } if converters.contains(name));
        if !converter {
            census.declaration(declaration);
        }
    }
    for (pair, names) in pairs {
        let Some(erase) = support[pair.erase].name().map(str::to_string) else { continue };
        let only_restored = conversions
            .takers
            .get(&pair.erased)
            .is_none_or(|takers| takers.iter().all(|taker| *taker == pair.restore));
        let unread = names.iter().all(|name| !census.mentioned.contains(name));
        let passed_whole = names.iter().all(|name| !census.taken_apart(name));
        if !(only_restored && unread && passed_whole) {
            continue;
        }
        if !remember_only(&mut support[pair.erase]) {
            continue;
        }
        // An erased value no other code builds is always one that remembers its typed value.
        let made_elsewhere = conversions
            .makers
            .get(&pair.erased)
            .is_some_and(|makers| makers.iter().any(|maker| *maker != erase));
        if made_elsewhere || census.built.contains(&pair.erased) {
            continue;
        }
        for declaration in support.iter_mut() {
            match declaration {
                GoDeclaration::Function { name, .. } if *name == pair.restore => {
                    restore_remembered(declaration)
                }
                // The layout holds nothing else any more.
                GoDeclaration::Type { name, type_: GoType::Struct(fields), .. }
                    if *name == pair.erased =>
                {
                    fields.retain(|field| field.name == "Origin")
                }
                _ => {}
            }
        }
    }
}

/// What the converters take and build.
#[derive(Default)]
struct Conversions {
    /// For each type, the converters that take it.
    takers: FxHashMap<String, Vec<String>>,
    /// For each type, the converters that return or build a value of it.
    makers: FxHashMap<String, Vec<String>>,
    /// Each converter's result type.
    results: FxHashMap<String, String>,
}

impl Conversions {
    fn of(support: &mut [GoDeclaration], converters: &FxHashSet<String>) -> Conversions {
        let mut conversions = Conversions::default();
        for declaration in support.iter_mut() {
            let GoDeclaration::Function { name, parameters, result, .. } = &*declaration else {
                continue;
            };
            if !converters.contains(name) {
                continue;
            }
            let name = name.clone();
            if let Some(taken) = parameters.first().and_then(|(_, type_)| named(type_)) {
                conversions.takers.entry(taken.to_string()).or_default().push(name.clone());
            }
            let result = result.as_ref().and_then(named).map(str::to_string);
            let mut made: Vec<String> = result.iter().cloned().collect();
            go_traversal::each_expression_in_declaration(declaration, |expression| {
                if let GoExpression::Composite { type_, .. } = expression
                    && let Some(built) = named(type_)
                {
                    made.push(built.to_string());
                }
            });
            for made in made {
                conversions.makers.entry(made).or_default().push(name.clone());
            }
            if let Some(result) = result {
                conversions.results.insert(name, result);
            }
        }
        conversions
    }
}

/// For each type, the types and tag constants whose declarations name it.
fn mentioners(
    support: &mut [GoDeclaration],
    program: &mut [GoDeclaration],
) -> FxHashMap<String, Vec<String>> {
    let mut mentioners: FxHashMap<String, Vec<String>> = FxHashMap::default();
    for declaration in support.iter_mut().chain(program.iter_mut()) {
        match declaration {
            GoDeclaration::Type { name, type_, .. }
            | GoDeclaration::Alias { name, type_, .. }
            | GoDeclaration::GenericType { name, type_, .. } => {
                each_named(type_, &mut |mentioned| {
                    mentioners.entry(mentioned.to_string()).or_default().push(name.clone())
                });
            }
            GoDeclaration::Constants { type_name: Some(type_name), names, .. } => {
                mentioners.entry(type_name.clone()).or_default().extend(names.iter().cloned());
            }
            _ => {}
        }
    }
    mentioners
}

/// The type, and every type and tag constant that names it, directly or through another.
fn mentioning(type_name: &str, mentioners: &FxHashMap<String, Vec<String>>) -> FxHashSet<String> {
    let mut found = FxHashSet::default();
    let mut pending = vec![type_name.to_string()];
    while let Some(name) = pending.pop() {
        if let Some(by) = mentioners.get(&name) {
            pending.extend(by.iter().filter(|by| !found.contains(*by)).cloned());
        }
        found.insert(name);
    }
    found
}

/// What code outside the converters names among the erased layouts and their mentioners, and how
/// it calls the conversions to them.
#[derive(Default)]
struct Census {
    interesting: FxHashSet<String>,
    /// The conversions back, with the erased layout they take.
    restores: FxHashMap<String, String>,
    /// The converters that return an interesting layout, with that layout.
    producers: FxHashMap<String, String>,
    mentioned: FxHashSet<String>,
    /// For each layout, how often code calls a converter to it, and how often it passes the
    /// result on whole: as an argument, a field of a value it builds, or what it returns.
    produced: FxHashMap<String, usize>,
    passed_whole: FxHashMap<String, usize>,
    /// The layouts among the interesting names that code builds.
    built: FxHashSet<String>,
}

impl Census {
    fn declaration(&mut self, declaration: &mut GoDeclaration) {
        match declaration {
            GoDeclaration::Source { template: text, .. } => self.text(text),
            GoDeclaration::Written { source, .. } => self.text(source),
            GoDeclaration::Function { parameters, result, body, .. } => {
                parameters.iter().for_each(|(_, type_)| self.type_(type_));
                result.iter().for_each(|type_| self.type_(type_));
                self.block(body);
            }
            GoDeclaration::Variable { type_, value, .. }
            | GoDeclaration::Constant { type_, value, .. } => {
                type_.iter().for_each(|type_| self.type_(type_));
                self.expression(value);
            }
            _ => {}
        }
    }

    fn text(&mut self, text: &str) {
        let words =
            text.split(|character: char| !(character.is_alphanumeric() || character == '_'));
        for word in words {
            if self.interesting.contains(word) {
                self.mentioned.insert(word.to_string());
            }
        }
    }

    fn type_(&mut self, type_: &GoType) {
        let interesting = &self.interesting;
        let mentioned = &mut self.mentioned;
        each_named(type_, &mut |name| {
            if interesting.contains(name) {
                mentioned.insert(name.to_string());
            }
        });
    }

    fn name(&mut self, name: &str) {
        if self.interesting.contains(name) {
            self.mentioned.insert(name.to_string());
        }
    }

    /// The layout the converter that `function` names returns, if it returns an interesting one.
    fn produced_by(&self, function: &GoExpression) -> Option<String> {
        match unattributed(function) {
            GoExpression::Identifier(name) => self.producers.get(name).cloned(),
            _ => None,
        }
    }

    /// Whether code reads into a converted value of the layout without naming its type.
    fn taken_apart(&self, layout: &str) -> bool {
        self.produced.get(layout) != self.passed_whole.get(layout)
    }

    /// Counts `value` as passed on whole when it calls a converter to an interesting layout.
    fn pass_whole(&mut self, value: &GoExpression) {
        if let GoExpression::Call { function, .. } = unattributed(value)
            && let Some(layout) = self.produced_by(function)
        {
            *self.passed_whole.entry(layout).or_default() += 1;
        }
    }
}

impl Walk for Census {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Variable { type_, .. } | GoStatement::IfAssert { type_, .. } => {
                self.type_(type_)
            }
            GoStatement::Return(Some(returned)) => match unattributed(returned) {
                GoExpression::Results(values) => {
                    values.iter().for_each(|value| self.pass_whole(value))
                }
                returned => self.pass_whole(returned),
            },
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Identifier(name) => self.name(name),
            GoExpression::Call { function, arguments } => {
                if let Some(layout) = self.produced_by(function) {
                    *self.produced.entry(layout).or_default() += 1;
                }
                for argument in arguments.iter() {
                    self.pass_whole(argument);
                }
                // `restore(value.(*Erased))`: the assertion that hands an erased value back.
                if let GoExpression::Identifier(function_name) = function.as_ref()
                    && let Some(erased) = self.restores.get(function_name)
                    && let [argument] = arguments.as_mut_slice()
                    && let GoExpression::TypeAssertion { value, type_ } = unattributed_mut(argument)
                    && named(type_) == Some(erased.as_str())
                {
                    return self.expression(value);
                }
            }
            GoExpression::Composite { type_, fields } => {
                // Building a value of a layout reads nothing from it.
                if let Some(built) = named(type_)
                    && self.interesting.contains(built)
                {
                    self.built.insert(built.to_string());
                }
                for (_, value) in fields.iter_mut() {
                    self.pass_whole(value);
                    self.expression(value);
                }
                return;
            }
            GoExpression::Type(type_)
            | GoExpression::Conversion { type_, .. }
            | GoExpression::TypeAssertion { type_, .. } => self.type_(type_),
            GoExpression::Function { parameters, result, .. } => {
                parameters.iter().for_each(|(_, type_)| self.type_(type_));
                result.iter().for_each(|type_| self.type_(type_));
            }
            GoExpression::Instantiation { arguments, .. } => {
                arguments.iter().for_each(|type_| self.type_(type_))
            }
            _ => {}
        }
        go_traversal::expression(self, expression);
    }
}

/// Makes a conversion to an erased layout build only the remembered value, after the checks that
/// return early: an absent value, or one that was itself erased from this layout.
fn remember_only(converter: &mut GoDeclaration) -> bool {
    let GoDeclaration::Function { parameters, result: Some(result), body, .. } = converter else {
        return false;
    };
    let Some((parameter, _)) = parameters.first() else { return false };
    let (type_, boxed) = match result {
        GoType::Pointer(inner) => (inner.as_ref().clone(), true),
        type_ => (type_.clone(), false),
    };
    if !matches!(type_, GoType::Named(_)) {
        return false;
    }
    let remembered = (Some("Origin".to_string()), GoExpression::Identifier(parameter.clone()));
    let composite = GoExpression::Composite { type_, fields: vec![remembered] };
    let built = if boxed { GoExpression::Address(Box::new(composite)) } else { composite };
    let early = body
        .iter()
        .take_while(|statement| {
            matches!(statement, GoStatement::IfAssert { .. })
                || returns_absent(statement, parameter)
        })
        .count();
    body.truncate(early);
    body.push(GoStatement::Return(Some(built)));
    true
}

fn unattributed(value: &GoExpression) -> &GoExpression {
    match value {
        GoExpression::Attributed { value, .. } => unattributed(value),
        value => value,
    }
}

fn unattributed_mut(value: &mut GoExpression) -> &mut GoExpression {
    match value {
        GoExpression::Attributed { value, .. } => unattributed_mut(value),
        value => value,
    }
}

/// The name of a named type, or of the named type a pointer points at.
fn named(type_: &GoType) -> Option<&str> {
    match type_ {
        GoType::Named(name) => Some(name),
        GoType::Pointer(inner) => named(inner),
        _ => None,
    }
}

fn each_named(type_: &GoType, visit: &mut impl FnMut(&str)) {
    match type_ {
        GoType::Named(name) => visit(name),
        GoType::Generic { name, arguments } => {
            visit(name);
            arguments.iter().for_each(|argument| each_named(argument, visit));
        }
        GoType::Slice(element) | GoType::Array(_, element) | GoType::Pointer(element) => {
            each_named(element, visit)
        }
        GoType::Map(key, value) => {
            each_named(key, visit);
            each_named(value, visit);
        }
        GoType::Function { parameters, result } => {
            parameters.iter().for_each(|parameter| each_named(parameter, visit));
            if let Some(result) = result {
                each_named(result, visit);
            }
        }
        GoType::Struct(fields) => fields.iter().for_each(|field| each_named(&field.type_, visit)),
        GoType::Results(results) => results.iter().for_each(|result| each_named(result, visit)),
        GoType::Int
        | GoType::Float64
        | GoType::Bool
        | GoType::Rune
        | GoType::String
        | GoType::EmptyStruct
        | GoType::Any
        | GoType::Erased(_) => {}
    }
}

/// Makes a conversion back from an erased layout return the typed value it remembers, which every
/// value of the layout does when nothing but the conversion to it builds one.
fn restore_remembered(converter: &mut GoDeclaration) {
    let GoDeclaration::Function { parameters, result: Some(result), body, .. } = converter else {
        return;
    };
    let Some((parameter, _)) = parameters.first() else { return };
    let remembered = GoExpression::TypeAssertion {
        value: Box::new(GoExpression::Field {
            value: Box::new(GoExpression::Identifier(parameter.clone())),
            name: "Origin".into(),
        }),
        type_: result.clone(),
    };
    let early = body.iter().take_while(|statement| returns_absent(statement, parameter)).count();
    body.truncate(early);
    body.push(GoStatement::Return(Some(remembered)));
}

/// `if value == nil { return nil }`, for the parameter `value`.
fn returns_absent(statement: &GoStatement, parameter: &str) -> bool {
    match statement {
        GoStatement::If { condition, then, otherwise } => {
            let absent = GoExpression::Binary {
                operator: GoBinaryOperator::Equal,
                left: Box::new(GoExpression::Identifier(parameter.to_string())),
                right: Box::new(GoExpression::nil()),
            };
            *unattributed(condition) == absent
                && otherwise.is_empty()
                && matches!(then.as_slice(), [GoStatement::Return(Some(returned))] if *returned == GoExpression::nil())
        }
        _ => false,
    }
}
