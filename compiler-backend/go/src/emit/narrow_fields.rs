use crate::naming::slot_key;
use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::headers::Effects;
use super::intervals;
use crate::go_traversal::{self, Walk};
use crate::syntax::tokens::{Token, tokens};
use crate::syntax::{GoDeclaration, GoExpression, GoStatement, GoType, StructField};

pub(super) fn narrow_int_fields(
    declarations: &mut [GoDeclaration],
    data_structs: &FxHashSet<String>,
    effects: &Effects,
    helpers: &FxHashSet<String>,
) {
    let candidates = candidate_fields(declarations, data_structs);
    if candidates.is_empty() {
        return;
    }
    let narrowed = intervals::fields_that_fit(declarations, effects, helpers, &candidates);
    if narrowed.is_empty() {
        return;
    }
    declarations.par_iter_mut().for_each(|declaration| {
        narrow_declared_fields(declaration, data_structs, &narrowed);
        let mut storage = Storage { narrowed: &narrowed, data_structs };
        go_traversal::declaration(&mut storage, declaration);
    });
    pack_narrowed_fields(declarations, data_structs, &narrowed);
}

/// Moves each narrowed field of a data struct past the 8-byte fields after it, to where the
/// struct's narrower fields start, so that the `int32` leaves no padding before an `int` or
/// `float64`. A data struct declares its fields by descending alignment ([`super::layout`]), and
/// this keeps that order. No literal of a struct with a narrowed field lists its fields by
/// position (the census leaves such structs' fields wide), so nothing depends on their order.
fn pack_narrowed_fields(
    declarations: &mut [GoDeclaration],
    data_structs: &FxHashSet<String>,
    narrowed: &FxHashSet<String>,
) {
    let types: FxHashMap<&str, &GoType> = declarations
        .iter()
        .filter_map(|declaration| match declaration {
            GoDeclaration::Type { name, type_, .. } => Some((name.as_str(), type_)),
            _ => None,
        })
        .collect();
    let orders: Vec<(usize, Vec<usize>)> = declarations
        .iter()
        .enumerate()
        .filter_map(|(index, declaration)| {
            let (GoDeclaration::Type { name, type_: GoType::Struct(fields), .. }
            | GoDeclaration::GenericType { name, type_: GoType::Struct(fields), .. }) = declaration
            else {
                return None;
            };
            if !data_structs.contains(name.as_str()) {
                return None;
            }
            Some((index, packed_order(fields, narrowed, &types)?))
        })
        .collect();
    for (index, order) in orders {
        let (GoDeclaration::Type { type_: GoType::Struct(fields), .. }
        | GoDeclaration::GenericType { type_: GoType::Struct(fields), .. }) =
            &mut declarations[index]
        else {
            unreachable!("invariant violated: a packed declaration is a struct")
        };
        let mut taken: Vec<Option<StructField>> = fields.drain(..).map(Some).collect();
        fields.extend(order.into_iter().filter_map(|position| taken[position].take()));
    }
}

/// The order of a struct's fields with each narrowed one moved past the 8-byte fields after it,
/// or `None` when none moves. A field of unknown alignment stops a move.
fn packed_order(
    fields: &[StructField],
    narrowed: &FxHashSet<String>,
    types: &FxHashMap<&str, &GoType>,
) -> Option<Vec<usize>> {
    let mut order: Vec<usize> = (0..fields.len()).collect();
    let mut moved = false;
    for start in (0..order.len()).rev() {
        if !narrowed.contains(slot_key(&fields[order[start]].name)) {
            continue;
        }
        let mut at = start;
        while at + 1 < order.len() && alignment(&fields[order[at + 1]].type_, types, 0) == Some(8) {
            order.swap(at, at + 1);
            at += 1;
            moved = true;
        }
    }
    moved.then_some(order)
}

/// The alignment Go gives a value of the type, where the declarations tell it.
fn alignment(type_: &GoType, types: &FxHashMap<&str, &GoType>, depth: usize) -> Option<usize> {
    const DEPTH_LIMIT: usize = 16;
    if depth > DEPTH_LIMIT {
        return None;
    }
    match type_ {
        GoType::Int
        | GoType::Float64
        | GoType::String
        | GoType::Any
        | GoType::Erased(_)
        | GoType::Slice(_)
        | GoType::Pointer(_)
        | GoType::Map(..)
        | GoType::Function { .. } => Some(8),
        GoType::Rune => Some(4),
        GoType::Bool | GoType::EmptyStruct => Some(1),
        GoType::Array(_, element) => alignment(element, types, depth + 1),
        GoType::Struct(fields) => fields.iter().try_fold(1, |widest, field| {
            Some(widest.max(alignment(&field.type_, types, depth + 1)?))
        }),
        GoType::Named(name) => match crate::foreign::scalar_size(name) {
            Some(size) => Some(size),
            None => alignment(types.get(name.as_str())?, types, depth + 1),
        },
        GoType::Generic { .. } | GoType::Results(_) => None,
    }
}

fn candidate_fields(
    declarations: &mut [GoDeclaration],
    data_structs: &FxHashSet<String>,
) -> FxHashSet<String> {
    let census = declarations.par_iter_mut().fold(Census::default, |mut census, declaration| {
        census.declaration(declaration, data_structs);
        census
    });
    let census = census.reduce(Census::default, Census::merge);
    let Census { mut int_fields, other_fields, excluded, positional } = census;
    int_fields.retain(|field, structs| {
        !other_fields.contains(field)
            && !excluded.contains(field)
            && !structs.iter().any(|name| positional.contains(name))
    });
    let mut candidates: FxHashSet<String> = int_fields.into_keys().collect();
    let texts = declarations.par_iter().filter_map(|declaration| match declaration {
        GoDeclaration::Source { template, .. } => Some(*template),
        GoDeclaration::Written { source, .. } => Some(source.as_str()),
        _ => None,
    });
    // The words of each text, or none where a text does not split into Go's tokens.
    let words = texts.map(|text| {
        let tokens = tokens(text).ok()?;
        Some(tokens.iter().filter_map(Token::word).collect::<FxHashSet<&str>>())
    });
    let words: Vec<Option<FxHashSet<&str>>> = words.collect();
    for words in words {
        match words {
            Some(words) => candidates.retain(|field| !words.contains(field.as_str())),
            None => candidates.clear(),
        }
    }
    candidates
}

#[derive(Default)]
struct Census {
    int_fields: FxHashMap<String, FxHashSet<String>>,
    other_fields: FxHashSet<String>,
    excluded: FxHashSet<String>,
    positional: FxHashSet<String>,
}

impl Census {
    /// What two censuses of different declarations found together.
    fn merge(mut self, other: Census) -> Census {
        for (field, structs) in other.int_fields {
            self.int_fields.entry(field).or_default().extend(structs);
        }
        self.other_fields.extend(other.other_fields);
        self.excluded.extend(other.excluded);
        self.positional.extend(other.positional);
        self
    }

    fn declaration(&mut self, declaration: &mut GoDeclaration, data_structs: &FxHashSet<String>) {
        match declaration {
            GoDeclaration::Type { name, type_, .. }
            | GoDeclaration::GenericType { name, type_, .. } => match type_ {
                GoType::Struct(fields) if data_structs.contains(name.as_str()) => {
                    for field in fields.iter() {
                        if field.type_ == GoType::Int {
                            let structs = self
                                .int_fields
                                .entry(slot_key(&field.name).to_string())
                                .or_default();
                            structs.insert(name.clone());
                        } else {
                            self.other_fields.insert(slot_key(&field.name).to_string());
                        }
                        self.type_(&field.type_);
                    }
                }
                type_ => self.type_(type_),
            },
            GoDeclaration::Alias { type_, .. } => self.type_(type_),
            GoDeclaration::Constant { type_, .. } => {
                type_.iter().for_each(|type_| self.type_(type_))
            }
            GoDeclaration::Variable { type_, .. } => {
                type_.iter().for_each(|type_| self.type_(type_))
            }
            GoDeclaration::Function { parameters, result, .. } => {
                parameters.iter().for_each(|(_, type_)| self.type_(type_));
                result.iter().for_each(|type_| self.type_(type_));
            }
            GoDeclaration::Source { .. }
            | GoDeclaration::Constants { .. }
            | GoDeclaration::Written { .. } => {}
        }
        go_traversal::declaration(self, declaration);
    }

    fn type_(&mut self, type_: &GoType) {
        match type_ {
            GoType::Struct(fields) => {
                for field in fields {
                    self.other_fields.insert(slot_key(&field.name).to_string());
                    self.type_(&field.type_);
                }
            }
            GoType::Slice(inner) | GoType::Array(_, inner) | GoType::Pointer(inner) => {
                self.type_(inner)
            }
            GoType::Map(key, value) => {
                self.type_(key);
                self.type_(value);
            }
            GoType::Function { parameters, result } => {
                parameters.iter().for_each(|parameter| self.type_(parameter));
                result.iter().for_each(|result| self.type_(result));
            }
            GoType::Generic { arguments, .. } | GoType::Results(arguments) => {
                arguments.iter().for_each(|argument| self.type_(argument));
            }
            GoType::Named(_)
            | GoType::Int
            | GoType::Float64
            | GoType::Bool
            | GoType::Rune
            | GoType::String
            | GoType::EmptyStruct
            | GoType::Any
            | GoType::Erased(_) => {}
        }
    }
}

impl Walk for Census {
    fn statement(&mut self, statement: &mut GoStatement) {
        match statement {
            GoStatement::Variable { type_, .. } | GoStatement::IfAssert { type_, .. } => {
                self.type_(type_)
            }
            _ => {}
        }
        go_traversal::statement(self, statement);
    }

    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Address(inner) => {
                if let GoExpression::Field { name, .. } = inner.unattributed() {
                    self.excluded.insert(slot_key(name).to_string());
                }
            }
            GoExpression::Composite { type_, fields } => {
                self.type_(type_);
                if fields.iter().any(|(label, _)| label.is_none())
                    && let GoType::Named(name) | GoType::Generic { name, .. } = type_
                {
                    self.positional.insert(name.clone());
                }
            }
            GoExpression::Function { parameters, result, .. } => {
                parameters.iter().for_each(|(_, type_)| self.type_(type_));
                result.iter().for_each(|type_| self.type_(type_));
            }
            GoExpression::Conversion { type_, .. }
            | GoExpression::TypeAssertion { type_, .. }
            | GoExpression::Type(type_) => self.type_(type_),
            GoExpression::Instantiation { arguments, .. } => {
                arguments.iter().for_each(|argument| self.type_(argument))
            }
            _ => {}
        }
        go_traversal::expression(self, value);
    }
}

fn narrow_declared_fields(
    declaration: &mut GoDeclaration,
    data_structs: &FxHashSet<String>,
    narrowed: &FxHashSet<String>,
) {
    let (GoDeclaration::Type { name, type_: GoType::Struct(fields), .. }
    | GoDeclaration::GenericType { name, type_: GoType::Struct(fields), .. }) = declaration
    else {
        return;
    };
    if !data_structs.contains(name.as_str()) {
        return;
    }
    for StructField { name, type_, .. } in fields.iter_mut() {
        if narrowed.contains(slot_key(name)) {
            *type_ = int32();
        }
    }
}

struct Storage<'n> {
    narrowed: &'n FxHashSet<String>,
    data_structs: &'n FxHashSet<String>,
}

impl Storage<'_> {
    fn is_narrowed(&self, value: &GoExpression) -> bool {
        matches!(value.unattributed(), GoExpression::Field { name, .. } if self.narrowed.contains(slot_key(name)))
    }

    fn stored(&self, value: GoExpression) -> GoExpression {
        match value {
            GoExpression::Integer(_) => value,
            GoExpression::Attributed { line, value } => {
                GoExpression::Attributed { line, value: Box::new(self.stored(*value)) }
            }
            GoExpression::Conversion { type_: GoType::Int, value } if self.is_narrowed(&value) => {
                *value
            }
            value => GoExpression::Conversion { type_: int32(), value: Box::new(value) },
        }
    }

    fn store(&self, value: &mut GoExpression) {
        let taken = std::mem::replace(value, GoExpression::Integer(0));
        *value = self.stored(taken);
    }
}

impl Walk for Storage<'_> {
    fn statement(&mut self, statement: &mut GoStatement) {
        let GoStatement::Assign { targets, values } = statement else {
            return go_traversal::statement(self, statement);
        };
        for target in targets.iter_mut() {
            match target {
                GoExpression::Field { value, name } if self.narrowed.contains(slot_key(name)) => {
                    self.expression(value)
                }
                target => self.expression(target),
            }
        }
        values.iter_mut().for_each(|value| self.expression(value));
        if targets.len() == values.len() {
            for (target, value) in targets.iter().zip(values.iter_mut()) {
                if self.is_narrowed(target) {
                    self.store(value);
                }
            }
        }
    }

    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        match value {
            GoExpression::Field { name, .. } if self.narrowed.contains(slot_key(name)) => {
                let read = std::mem::replace(value, GoExpression::Integer(0));
                *value = GoExpression::Conversion { type_: GoType::Int, value: Box::new(read) };
            }
            GoExpression::Composite {
                type_: GoType::Named(name) | GoType::Generic { name, .. },
                fields,
            } if self.data_structs.contains(name.as_str()) => {
                for (label, field) in fields.iter_mut() {
                    if label.as_ref().is_some_and(|label| self.narrowed.contains(slot_key(label))) {
                        self.store(field);
                    }
                }
            }
            _ => {}
        }
    }
}

fn int32() -> GoType {
    GoType::Named("int32".to_string())
}
