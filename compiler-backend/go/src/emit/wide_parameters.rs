//! Wide struct parameters that a function only reads, passed by pointer.
//!
//! A record of a program's state (a trie's arrays, a limiter's tables) is often handed to a
//! helper, and on from it to the next, unchanged. Go copies a struct argument whole, and one of
//! many words does not fit the registers, so each call stores and reloads every word, even of
//! fields the callee never reads. When a function only reads fields of such a parameter, or hands
//! it on to another function that does the same, the parameter becomes a pointer: `p.Field` reads
//! the same through it, and callers pass `&value`.
//!
//! The callee cannot see a later change of the caller's struct through the pointer: it neither
//! keeps the pointer (no closure mentions the parameter, and it is passed on only to functions of
//! the same kind) nor outlives the call. Nor can the caller see a change made by the callee: the
//! callee writes no field, and writes through a field only where a copy of the struct would write
//! to the same place, an element of a slice or the target of a pointer.

use rayon::prelude::*;
use rustc_hash::FxHashSet;

use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator};

/// The fewest words of a struct passed by pointer: Go passes an argument in registers only while
/// all arguments fit in nine.
const WIDE: usize = 8;

/// The parameters a function takes by pointer and only reads through, by function and position.
pub(super) type ReadOnlyPointers = FxHashSet<(String, usize)>;

/// The support functions, as a type's converters, are declared apart and not rewritten: what they
/// call keeps its parameters. Gives back the parameters it passes by pointer.
pub(super) fn pass_wide_structs_by_pointer(
    declarations: &mut [GoDeclaration],
    support: &mut [GoDeclaration],
    structs: &Structs,
) -> ReadOnlyPointers {
    let mut chosen = candidates(declarations, structs);
    let not_only_called = functions_not_only_called(declarations);
    let called_by_support = functions_mentioned(support);
    let globals = global_variables(declarations);
    chosen.retain(|candidate| {
        !not_only_called.contains(&candidate.function)
            && !called_by_support.contains(&candidate.function)
    });
    loop {
        let before = chosen.len();
        let broken = declarations.par_iter_mut().map(|declaration| {
            let mut check =
                Check { chosen: &chosen, globals: &globals, broken: FxHashSet::default() };
            check.declaration(declaration, structs);
            check.broken
        });
        let broken = broken.reduce(FxHashSet::default, |mut broken, more| {
            broken.extend(more);
            broken
        });
        chosen.retain(|candidate| {
            !broken.contains(&(candidate.function.clone(), candidate.position))
        });
        if chosen.len() == before {
            break;
        }
    }
    if chosen.is_empty() {
        return ReadOnlyPointers::default();
    }
    declarations.par_iter_mut().for_each(|declaration| rewrite(declaration, &chosen));
    chosen.into_iter().map(|candidate| (candidate.function, candidate.position)).collect()
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct Candidate {
    function: String,
    position: usize,
    parameter: String,
}

fn candidates(declarations: &[GoDeclaration], structs: &Structs) -> Vec<Candidate> {
    let mut seen = FxHashSet::default();
    let mut twice = FxHashSet::default();
    for declaration in declarations {
        if let Some(name) = declaration.name()
            && !seen.insert(name.to_string())
        {
            twice.insert(name.to_string());
        }
    }
    let mut candidates = vec![];
    for declaration in declarations {
        let GoDeclaration::Function { name, parameters, .. } = declaration else { continue };
        if twice.contains(name) {
            continue;
        }
        for (position, (parameter, type_)) in parameters.iter().enumerate() {
            let GoType::Named(struct_name) = type_ else { continue };
            if !structs.contains_key(struct_name) || words(type_, structs, 0) < WIDE {
                continue;
            }
            candidates.push(Candidate {
                function: name.clone(),
                position,
                parameter: parameter.clone(),
            });
        }
    }
    candidates
}

/// Roughly how many machine words a value of the type takes.
pub(super) fn words(type_: &GoType, structs: &Structs, depth: usize) -> usize {
    match type_ {
        GoType::EmptyStruct => 0,
        GoType::String | GoType::Any | GoType::Erased(_) => 2,
        GoType::Slice(_) => 3,
        GoType::Array(length, element) => length * words(element, structs, depth),
        GoType::Struct(fields) => {
            fields.iter().map(|field| words(&field.type_, structs, depth + 1)).sum()
        }
        GoType::Named(name) if depth < 8 => match structs.get(name) {
            Some(fields) => fields.iter().map(|(_, field)| words(field, structs, depth + 1)).sum(),
            None => 1,
        },
        _ => 1,
    }
}

/// Functions that something other than a direct call mentions: their callers cannot all be
/// changed.
pub(super) fn functions_not_only_called(declarations: &mut [GoDeclaration]) -> FxHashSet<String> {
    let mut mentions = Mentions { names: FxHashSet::default() };
    for declaration in declarations.iter_mut() {
        match declaration {
            GoDeclaration::Written { source, .. } => mentions.names.extend(names_in(source)),
            _ => go_traversal::declaration(&mut mentions, declaration),
        }
    }
    mentions.names
}

/// Every name the declarations mention, called or not.
pub(super) fn functions_mentioned(declarations: &mut [GoDeclaration]) -> FxHashSet<String> {
    let mut mentions = Mentions { names: FxHashSet::default() };
    for declaration in declarations.iter_mut() {
        match declaration {
            GoDeclaration::Written { source, .. } => mentions.names.extend(names_in(source)),
            _ => go_traversal::declaration(&mut AllMentions(&mut mentions), declaration),
        }
    }
    mentions.names
}

struct Mentions {
    names: FxHashSet<String>,
}

/// Mentions, counting a called function's name too.
struct AllMentions<'a>(&'a mut Mentions);

impl Walk for AllMentions<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Identifier(name) = value {
            self.0.names.insert(name.clone());
        }
        go_traversal::expression(self, value);
    }
}

impl Walk for Mentions {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Identifier(name) => {
                self.names.insert(name.clone());
            }
            GoExpression::Call { function, arguments }
                if matches!(function.as_ref(), GoExpression::Identifier(_)) =>
            {
                arguments.iter_mut().for_each(|argument| self.expression(argument));
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

struct Check<'a> {
    chosen: &'a [Candidate],
    globals: &'a FxHashSet<String>,
    broken: FxHashSet<(String, usize)>,
}

impl Check<'_> {
    fn is_chosen(&self, function: &str, position: usize) -> bool {
        self.chosen
            .iter()
            .any(|candidate| candidate.function == function && candidate.position == position)
    }

    fn declaration(&mut self, declaration: &mut GoDeclaration, structs: &Structs) {
        if let GoDeclaration::Function { name, parameters, body, .. } = declaration {
            for (position, (parameter, type_)) in parameters.iter().enumerate() {
                if !self.is_chosen(name, position) {
                    continue;
                }
                let GoType::Named(struct_name) = type_ else { continue };
                let fields = structs.get(struct_name);
                let mut reads = OnlyReads {
                    parameter,
                    fields,
                    chosen: self.chosen,
                    in_function: false,
                    only_reads: true,
                };
                reads.block(body);
                if !reads.only_reads {
                    self.broken.insert((name.clone(), position));
                }
            }
        }
        let mut shared = captured(declaration);
        shared.extend(self.globals.iter().cloned());
        let mut arguments = Arguments { chosen: self.chosen, shared, broken: &mut self.broken };
        go_traversal::declaration(&mut arguments, declaration);
    }
}

/// Whether a function body uses the parameter only by reading its fields and passing it on to
/// chosen parameters.
struct OnlyReads<'a> {
    parameter: &'a str,
    fields: Option<&'a Vec<(String, GoType)>>,
    chosen: &'a [Candidate],
    in_function: bool,
    only_reads: bool,
}

impl OnlyReads<'_> {
    fn is_parameter(&self, value: &GoExpression) -> bool {
        matches!(peeled(value), GoExpression::Identifier(name) if name == self.parameter)
    }

    /// A write to the target writes to the same place through a copy of the struct.
    fn writes_through_a_copy_alike(&self, target: &GoExpression) -> bool {
        match target {
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, .. } => true,
            GoExpression::Index { value, .. } | GoExpression::Field { value, .. } => {
                match peeled(value) {
                    GoExpression::Field { value: record, name } if self.is_parameter(record) => {
                        matches!(
                            self.field_type(name),
                            Some(GoType::Slice(_) | GoType::Map(..) | GoType::Pointer(_))
                        )
                    }
                    value => self.writes_through_a_copy_alike(value),
                }
            }
            _ => false,
        }
    }

    fn field_type(&self, name: &str) -> Option<&GoType> {
        let fields = self.fields?;
        fields.iter().find(|(field, _)| field == name).map(|(_, type_)| type_)
    }
}

impl Walk for OnlyReads<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        let bound: Vec<&String> = match &*statement {
            GoStatement::Define { names, .. } => names.iter().collect(),
            GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. } => vec![name],
            GoStatement::Range { element, index, .. } => index.iter().chain([element]).collect(),
            GoStatement::Counting { variable, .. } | GoStatement::CountingDown { variable, .. } => {
                vec![variable]
            }
            _ => vec![],
        };
        if bound.iter().any(|name| name.as_str() == self.parameter) {
            self.only_reads = false;
        }
        if let GoStatement::Assign { targets, .. } = &*statement {
            for target in targets {
                let mentioned = mentions_name(target, self.parameter);
                if mentioned && !self.writes_through_a_copy_alike(peeled(target)) {
                    self.only_reads = false;
                }
            }
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Function { parameters, .. } => {
                if parameters.iter().any(|(name, _)| name == self.parameter) {
                    self.only_reads = false;
                }
                let outer = std::mem::replace(&mut self.in_function, true);
                go_traversal::expression(self, value);
                self.in_function = outer;
            }
            GoExpression::Field { value: record, .. } if self.is_parameter(record) => {
                if self.in_function {
                    self.only_reads = false;
                }
            }
            GoExpression::Call { function, arguments }
                if let GoExpression::Identifier(callee) = function.as_ref() =>
            {
                for (position, argument) in arguments.iter_mut().enumerate() {
                    let handed_on = self.chosen.iter().any(|candidate| {
                        &candidate.function == callee && candidate.position == position
                    });
                    if self.is_parameter(argument) && handed_on && !self.in_function {
                        continue;
                    }
                    self.expression(argument);
                }
            }
            GoExpression::Identifier(name) if name == self.parameter => self.only_reads = false,
            GoExpression::Address(inner) if mentions_name(inner, self.parameter) => {
                self.only_reads = false
            }
            _ => go_traversal::expression(self, value),
        }
    }
}

/// Whether every argument passed to a chosen parameter can be passed by address: a variable
/// that nothing else changes while the callee runs, since no other argument mentions it.
struct Arguments<'a> {
    chosen: &'a [Candidate],
    /// Variables something else may change while the callee runs: globals, and locals a closure
    /// mentions.
    shared: FxHashSet<String>,
    broken: &'a mut FxHashSet<(String, usize)>,
}

impl Walk for Arguments<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Call { function, arguments } = &*value
            && let GoExpression::Identifier(callee) = function.as_ref()
        {
            // An argument that is a call of several results stands for several parameters.
            let chosen = self.chosen.iter().filter(|candidate| &candidate.function == callee);
            for candidate in chosen {
                let alone = match arguments.get(candidate.position).map(peeled) {
                    Some(GoExpression::Identifier(name)) => {
                        let others = arguments.iter().enumerate();
                        let mut others = others.filter(|(at, _)| *at != candidate.position);
                        !self.shared.contains(name)
                            && !others.any(|(_, other)| mentions_name(other, name))
                    }
                    _ => false,
                };
                if !alone {
                    self.broken.insert((callee.clone(), candidate.position));
                }
            }
        }
        go_traversal::expression(self, value);
    }
}

fn rewrite(declaration: &mut GoDeclaration, chosen: &[Candidate]) {
    let mut pointers = FxHashSet::default();
    if let GoDeclaration::Function { name, parameters, .. } = declaration {
        for (position, (parameter, type_)) in parameters.iter_mut().enumerate() {
            let is_chosen = chosen
                .iter()
                .any(|candidate| &candidate.function == name && candidate.position == position);
            if is_chosen {
                *type_ = GoType::Pointer(Box::new(type_.clone()));
                pointers.insert(parameter.clone());
            }
        }
    }
    let mut addresses = Addresses { chosen, pointers };
    go_traversal::declaration(&mut addresses, declaration);
}

/// `&value` for each argument of a chosen parameter, unless it already is such a pointer.
struct Addresses<'a> {
    chosen: &'a [Candidate],
    pointers: FxHashSet<String>,
}

impl Walk for Addresses<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        let GoExpression::Call { function, arguments } = value else { return };
        let GoExpression::Identifier(callee) = function.as_ref() else { return };
        for (position, argument) in arguments.iter_mut().enumerate() {
            let chosen = self
                .chosen
                .iter()
                .any(|candidate| &candidate.function == callee && candidate.position == position);
            if !chosen {
                continue;
            }
            let passed_on = matches!(peeled(argument), GoExpression::Identifier(name) if self.pointers.contains(name));
            if !passed_on {
                *argument = GoExpression::Address(Box::new(peeled(argument).clone()));
            }
        }
    }
}

fn peeled(value: &GoExpression) -> &GoExpression {
    match value {
        GoExpression::Attributed { value, .. } => peeled(value),
        value => value,
    }
}

fn mentions_name(value: &GoExpression, name: &str) -> bool {
    let mut value = value.clone();
    let mut mentions = Mentions { names: FxHashSet::default() };
    mentions.expression(&mut value);
    mentions.names.contains(name)
}

fn global_variables(declarations: &[GoDeclaration]) -> FxHashSet<String> {
    let variables = declarations.iter().filter_map(|declaration| match declaration {
        GoDeclaration::Variable { name, .. } => Some(name.clone()),
        _ => None,
    });
    variables.collect()
}

/// The names the function literals in a declaration mention.
fn captured(declaration: &mut GoDeclaration) -> FxHashSet<String> {
    let mut captured = Captured { names: FxHashSet::default() };
    go_traversal::declaration(&mut captured, declaration);
    captured.names
}

struct Captured {
    names: FxHashSet<String>,
}

impl Walk for Captured {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Function { .. } = value {
            let mut mentions = Mentions { names: FxHashSet::default() };
            mentions.expression(value);
            self.names.extend(mentions.names);
            return;
        }
        go_traversal::expression(self, value);
    }
}

/// The words of written Go source, among them every name it mentions.
fn names_in(source: &str) -> impl Iterator<Item = String> + '_ {
    source
        .split(|character: char| !character.is_alphanumeric() && character != '_')
        .map(str::to_string)
}
