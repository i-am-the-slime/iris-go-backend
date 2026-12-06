use rustc_hash::{FxHashMap, FxHashSet};

use super::names::{NamePart, PendingSpelling};
use super::packages::Spelling;
use super::{
    ConstructorLayout, DataKind, DataLayout, Emitter, binary, call, composite, field,
    identifier_expression, is_simple,
};
use crate::error::GoResult;
use crate::go_traversal::{self, Walk};
use crate::monomorphic::{Literal, Pattern, PatternKind};
use crate::monotype::{DataConstructor, DataType, Failure, Monotype, MonotypeId};
use crate::naming::identifier;
use crate::primitives::{KnownType, known_type};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType, GoUnaryOperator,
    StructField,
};
use files::FileId;

#[derive(Clone, Debug)]
pub(super) enum MaybeLayout {
    Char { just: String, nothing: String },
    Boolean { just: String, true_: String, false_: String, nothing: String },
    Pointer { just: String, payload: MonotypeId },
    Boxed { just: String, payload: MonotypeId },
    Struct { just: String, nothing: String, literal: bool },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Representation {
    Char,
    Boolean,
    Pointer,
    Boxed,
    Struct,
}

impl MaybeLayout {
    pub(super) fn is_struct(&self) -> bool {
        matches!(self, MaybeLayout::Struct { .. })
    }

    fn is_nothing(&self, value: &GoExpression) -> bool {
        let GoExpression::Identifier(name) = value else { return false };
        match self {
            MaybeLayout::Char { nothing, .. }
            | MaybeLayout::Boolean { nothing, .. }
            | MaybeLayout::Struct { nothing, .. } => name == nothing,
            MaybeLayout::Pointer { .. } | MaybeLayout::Boxed { .. } => value.is_nil(),
        }
    }

    fn just(&self) -> &str {
        match self {
            MaybeLayout::Char { just, .. }
            | MaybeLayout::Boolean { just, .. }
            | MaybeLayout::Pointer { just, .. }
            | MaybeLayout::Boxed { just, .. }
            | MaybeLayout::Struct { just, .. } => just,
        }
    }
}

pub(super) struct MaybeHelpers {
    tags: Option<(String, String)>,
    declared: FxHashSet<String>,
}

impl MaybeHelpers {
    pub(super) fn new() -> MaybeHelpers {
        MaybeHelpers { tags: None, declared: FxHashSet::default() }
    }
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn maybe_payload(&mut self, data: &DataType) -> GoResult<Option<MonotypeId>> {
        if data.arguments.len() != 1 {
            return Ok(None);
        }
        let module = self.context.module(data.file_id)?.name.clone();
        let name = self.context.type_name(data.file_id, data.item)?;
        if known_type(&module, &name) != Some(KnownType::Maybe) {
            return Ok(None);
        }
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(Failure::in_code_generation)?;
        Ok(constructors.iter().find_map(|constructor| match constructor.fields[..] {
            [payload] => Some(payload),
            _ => None,
        }))
    }

    pub(super) fn maybe_representation(&mut self, payload: MonotypeId) -> GoResult<Representation> {
        Ok(match self.monotypes.get(payload).clone() {
            Monotype::Char => Representation::Char,
            Monotype::Boolean => Representation::Boolean,
            Monotype::Data(data) if self.is_boxed(&data)? => match self.may_be_nil(&data)? {
                true => Representation::Struct,
                false => Representation::Pointer,
            },
            Monotype::Function(..)
            | Monotype::Effect(_)
            | Monotype::Reference(_)
            | Monotype::Lazy(_) => Representation::Pointer,
            Monotype::Recursive(data) => {
                let unfolded = self.unfold(&data)?;
                let unfolds_to_maybe = match self.monotypes.get(unfolded).clone() {
                    Monotype::Recursive(_) => true,
                    Monotype::Data(inner) => self.maybe_payload(&inner)?.is_some(),
                    _ => false,
                };
                if unfolds_to_maybe {
                    return Ok(Representation::Struct);
                }
                match self.maybe_representation(unfolded)? {
                    Representation::Pointer => Representation::Pointer,
                    Representation::Boxed => Representation::Boxed,
                    _ => Representation::Struct,
                }
            }
            Monotype::Record(fields) if !fields.is_empty() => Representation::Boxed,
            _ => Representation::Struct,
        })
    }

    pub(super) fn maybe_pointer_payload(
        &mut self,
        data: &DataType,
    ) -> GoResult<Option<MonotypeId>> {
        let Some(payload) = self.maybe_payload(data)? else { return Ok(None) };
        Ok((self.maybe_representation(payload)? == Representation::Pointer).then_some(payload))
    }

    pub(super) fn maybe_layout(
        &mut self,
        data: &DataType,
        payload: MonotypeId,
        constructors: &[DataConstructor],
    ) -> GoResult<DataLayout> {
        let representation = self.maybe_representation(payload)?;
        let just = self.maybe_global(data, "Just")?;
        let fields_of = |constructor: &DataConstructor| -> Vec<(String, MonotypeId)> {
            constructor.fields.iter().map(|&field| ("Just".to_string(), field)).collect()
        };
        let scalar = |emitter: &mut Emitter<'_, '_, '_, Q>,
                      name: String,
                      maybe: MaybeLayout|
         -> DataLayout {
            let constructors = constructors.iter().map(|constructor| ConstructorLayout {
                tag: String::new(),
                fields: fields_of(constructor),
            });
            let constructors = constructors.collect();
            let layout = DataLayout {
                name,
                kind: DataKind::Tagged,
                constructors,
                erases_arguments: false,
                boxed: false,
                declaration: None,
                origin_position: 0,
                maybe: Some(maybe),
                edges: None,
                pointed: Default::default(),
            };
            emitter.data_layouts.insert(data.clone(), layout.clone());
            layout
        };
        match representation {
            Representation::Char => {
                let name = self.maybe_global(data, "")?;
                let nothing = self.maybe_global(data, "No")?;
                self.type_declarations.push(GoDeclaration::Type {
                    name: name.clone(),
                    type_: GoType::Named("int64".into()),
                    line: None,
                    member_lines: vec![],
                });
                let outside_runes = binary(
                    GoBinaryOperator::ShiftLeft,
                    GoExpression::Integer(1),
                    GoExpression::Integer(32),
                );
                self.type_declarations.push(GoDeclaration::Constant {
                    name: nothing.clone(),
                    type_: Some(GoType::Named(name.clone())),
                    value: outside_runes,
                });
                let maybe = MaybeLayout::Char { just, nothing };
                Ok(scalar(self, name, maybe))
            }
            Representation::Boolean => {
                let name = self.maybe_global(data, "")?;
                let nothing = self.maybe_global(data, "No")?;
                let false_ = self.global_name(Spelling::Base("False".into()));
                let true_ = self.global_name(Spelling::Base("True".into()));
                for constant in [&false_, &true_] {
                    self.homes.insert(constant.clone(), data.file_id);
                }
                self.type_declarations.push(GoDeclaration::Type {
                    name: name.clone(),
                    type_: GoType::Named("uint8".into()),
                    line: None,
                    member_lines: vec![],
                });
                self.type_declarations.push(GoDeclaration::Constants {
                    type_name: Some(name.clone()),
                    names: vec![false_.clone(), true_.clone(), nothing.clone()],
                    line: None,
                    member_lines: vec![],
                });
                let maybe = MaybeLayout::Boolean { just, true_, false_, nothing };
                Ok(scalar(self, name, maybe))
            }
            Representation::Pointer => {
                let name = self.maybe_full_name(data)?;
                Ok(scalar(self, name, MaybeLayout::Pointer { just, payload }))
            }
            Representation::Boxed => {
                let name = self.maybe_full_name(data)?;
                Ok(scalar(self, name, MaybeLayout::Boxed { just, payload }))
            }
            Representation::Struct => self.maybe_struct(data, constructors, just),
        }
    }

    fn maybe_struct(
        &mut self,
        data: &DataType,
        constructors: &[DataConstructor],
        just: String,
    ) -> GoResult<DataLayout> {
        let name = self.maybe_global(data, "")?;
        let nothing = self.maybe_global(data, "No")?;
        let (tag_nothing, tag_just) = self.maybe_tags(data.file_id);
        let plan = self.plan_slots(constructors)?;
        let mut layouts = vec![];
        for (index, constructor) in constructors.iter().enumerate() {
            let tag = if constructor.fields.is_empty() { &tag_nothing } else { &tag_just };
            let slots = plan.constructors[index].iter().cloned();
            let fields = slots.zip(constructor.fields.iter().copied()).collect();
            layouts.push(ConstructorLayout { tag: tag.clone(), fields });
        }
        let erases_arguments = self.erases_arguments(data)?;
        let payloads = constructors.iter().flat_map(|constructor| constructor.fields.iter());
        let erased_payload = payloads
            .map(|&payload| self.monotypes.get(payload))
            .any(|payload| matches!(payload, Monotype::Erased(_) | Monotype::Opaque));
        let literal = erases_arguments || erased_payload;
        let layout = DataLayout {
            name: name.clone(),
            kind: DataKind::Tagged,
            constructors: layouts,
            erases_arguments,
            boxed: self.is_boxed(data)?,
            declaration: None,
            origin_position: plan.pointer_prefix,
            maybe: Some(MaybeLayout::Struct { just, nothing, literal }),
            edges: None,
            pointed: Default::default(),
        };
        self.data_layouts.insert(data.clone(), layout.clone());
        let mut fields = vec![];
        for slot in plan.slots {
            fields.push(match slot {
                super::layout::Slot::Tag => StructField::new("Tag", super::layout::tag_type(2)),
                super::layout::Slot::Unique => {
                    StructField::new("Unique", super::layout::unique_type())
                }
                super::layout::Slot::Field { name, monotype } => {
                    StructField::new(name, self.go_type(monotype)?)
                }
            });
        }
        if let Some(layout) = self.data_layouts.get_mut(data) {
            layout.declaration = Some(self.type_declarations.len());
        }
        self.type_declarations.push(GoDeclaration::Type {
            name,
            type_: GoType::Struct(fields),
            line: None,
            member_lines: vec![],
        });
        Ok(self.data_layouts.get(data).cloned().unwrap_or(layout))
    }

    fn maybe_global(&mut self, data: &DataType, prefix: &str) -> GoResult<String> {
        let mut full = format!("{prefix}Maybe");
        let mut parts = vec![];
        if !prefix.is_empty() {
            parts.push(NamePart::Text(prefix.into()));
        }
        parts.push(NamePart::Stutter("Maybe".into()));
        for &argument in data.arguments.iter() {
            self.context.type_suffix(argument, &mut full)?;
            self.type_parts(argument, &mut parts)?;
        }
        let name = self.pending_global(identifier(&full), PendingSpelling::Parts(parts));
        self.homes.insert(name.clone(), data.file_id);
        Ok(name)
    }

    fn maybe_full_name(&mut self, data: &DataType) -> GoResult<String> {
        let mut full = "Maybe".to_string();
        for &argument in data.arguments.iter() {
            self.context.type_suffix(argument, &mut full)?;
        }
        Ok(identifier(&full))
    }

    fn maybe_tags(&mut self, file_id: FileId) -> (String, String) {
        if let Some(tags) = &self.maybe_helpers.tags {
            return tags.clone();
        }
        let nothing = self.global_name(Spelling::Base("TagNothing".into()));
        let just = self.global_name(Spelling::Base("TagJust".into()));
        for (name, value) in [(&nothing, 0), (&just, 1)] {
            self.homes.insert(name.clone(), file_id);
            self.type_declarations.push(GoDeclaration::Constant {
                name: name.clone(),
                type_: None,
                value: GoExpression::Integer(value),
            });
        }
        self.maybe_helpers.tags = Some((nothing.clone(), just.clone()));
        (nothing, just)
    }

    pub(super) fn construct_maybe(
        &mut self,
        layout: &DataLayout,
        maybe: &MaybeLayout,
        constructor: usize,
        mut values: Vec<GoExpression>,
    ) -> GoResult<GoExpression> {
        let is_just = !layout.constructors[constructor].fields.is_empty();
        Ok(match maybe {
            MaybeLayout::Char { nothing, .. } => {
                if is_just {
                    let type_ = GoType::Named(layout.name.clone());
                    GoExpression::Conversion { type_, value: Box::new(values.remove(0)) }
                } else {
                    identifier_expression(nothing)
                }
            }
            MaybeLayout::Boolean { nothing, .. } => {
                if is_just {
                    let just = self.maybe_just_function(layout, maybe)?;
                    call(identifier_expression(&just), values)
                } else {
                    identifier_expression(nothing)
                }
            }
            MaybeLayout::Pointer { .. } => {
                if is_just {
                    values.remove(0)
                } else {
                    GoExpression::nil()
                }
            }
            MaybeLayout::Boxed { .. } => {
                if is_just {
                    let just = self.maybe_just_function(layout, maybe)?;
                    call(identifier_expression(&just), values)
                } else {
                    GoExpression::nil()
                }
            }
            MaybeLayout::Struct { nothing, literal, .. } => {
                if is_just && *literal {
                    let composite = composite(layout, constructor, values);
                    if layout.boxed {
                        GoExpression::Address(Box::new(composite))
                    } else {
                        composite
                    }
                } else if is_just {
                    let just = self.maybe_just_function(layout, maybe)?;
                    call(identifier_expression(&just), values)
                } else {
                    self.declare_maybe_nothing(layout, nothing, constructor);
                    identifier_expression(nothing)
                }
            }
        })
    }

    pub(super) fn maybe_just_function(
        &mut self,
        layout: &DataLayout,
        maybe: &MaybeLayout,
    ) -> GoResult<String> {
        let name = maybe.just().to_string();
        if !self.maybe_helpers.declared.insert(name.clone()) {
            return Ok(name);
        }
        let (just, constructor) = layout
            .constructors
            .iter()
            .enumerate()
            .find(|(_, constructor)| !constructor.fields.is_empty())
            .expect("invariant violated: Maybe has a Just constructor");
        let (_, payload) = constructor.fields[0];
        let parameter = identifier_expression("just");
        let body = match maybe {
            MaybeLayout::Char { .. } => {
                let type_ = GoType::Named(layout.name.clone());
                vec![GoStatement::Return(Some(GoExpression::Conversion {
                    type_,
                    value: Box::new(parameter),
                }))]
            }
            MaybeLayout::Boolean { true_, false_, .. } => vec![
                GoStatement::If {
                    condition: parameter,
                    then: vec![GoStatement::Return(Some(identifier_expression(true_)))],
                    otherwise: vec![],
                },
                GoStatement::Return(Some(identifier_expression(false_))),
            ],
            MaybeLayout::Pointer { .. } => vec![GoStatement::Return(Some(parameter))],
            MaybeLayout::Boxed { .. } => {
                vec![GoStatement::Return(Some(GoExpression::Address(Box::new(parameter))))]
            }
            MaybeLayout::Struct { .. } => {
                let composite = composite(layout, just, vec![parameter]);
                let built = if layout.boxed {
                    GoExpression::Address(Box::new(composite))
                } else {
                    composite
                };
                vec![GoStatement::Return(Some(built))]
            }
        };
        let parameters = vec![("just".into(), self.go_type(payload)?)];
        let result = Some(self.layout_type(layout)?);
        self.type_declarations.push(GoDeclaration::Function {
            name: name.clone(),
            parameters,
            result,
            body,
        });
        Ok(name)
    }

    /// The function building each Maybe of a record that is a pointer to it, with the record's
    /// type: what [`super::carried_maybes`] reads a local's `Just`s by.
    pub(super) fn boxed_justs(&self) -> super::carried_maybes::Justs {
        let boxed: FxHashSet<&str> = self
            .data_layouts
            .values()
            .filter_map(|layout| match &layout.maybe {
                Some(MaybeLayout::Boxed { just, .. }) => Some(just.as_str()),
                _ => None,
            })
            .collect();
        let declared = self.type_declarations.iter().filter_map(|declaration| match declaration {
            GoDeclaration::Function { name, parameters, .. } if boxed.contains(name.as_str()) => {
                let [(_, payload)] = parameters.as_slice() else { return None };
                Some((name.clone(), payload.clone()))
            }
            _ => None,
        });
        declared.collect()
    }

    fn declare_maybe_nothing(&mut self, layout: &DataLayout, nothing: &str, constructor: usize) {
        if !self.maybe_helpers.declared.insert(nothing.to_string()) {
            return;
        }
        let mut value = composite(layout, constructor, vec![]);
        if layout.boxed {
            value = GoExpression::Address(Box::new(value));
        }
        self.type_declarations.push(GoDeclaration::Variable {
            name: nothing.to_string(),
            type_: None,
            value,
            line: None,
        });
    }

    pub(super) fn layout_type(&mut self, layout: &DataLayout) -> GoResult<GoType> {
        match &layout.maybe {
            Some(MaybeLayout::Pointer { payload, .. }) => self.go_type(*payload),
            Some(MaybeLayout::Boxed { payload, .. }) => {
                Ok(GoType::Pointer(Box::new(self.go_type(*payload)?)))
            }
            _ => Ok(layout.go_type()),
        }
    }

    pub(super) fn constructor_test(
        &self,
        layout: &DataLayout,
        constructor: usize,
        path: GoExpression,
    ) -> Option<GoExpression> {
        let is_just = !layout.constructors[constructor].fields.is_empty();
        if layout.maybe.as_ref().is_some_and(|maybe| maybe.is_nothing(&path)) {
            return Some(GoExpression::Boolean(!is_just));
        }
        let absent = match &layout.maybe {
            None | Some(MaybeLayout::Struct { .. }) => {
                let tag = identifier_expression(&layout.constructors[constructor].tag);
                return match layout.kind {
                    DataKind::Enumeration => Some(binary(GoBinaryOperator::Equal, path, tag)),
                    DataKind::Tagged => {
                        Some(binary(GoBinaryOperator::Equal, field(path, "Tag"), tag))
                    }
                    DataKind::Product => None,
                    DataKind::Sentinel => Some(self.sentinel_test(layout, constructor, path)),
                };
            }
            Some(MaybeLayout::Char { nothing, .. } | MaybeLayout::Boolean { nothing, .. }) => {
                identifier_expression(nothing)
            }
            Some(MaybeLayout::Pointer { .. } | MaybeLayout::Boxed { .. }) => GoExpression::nil(),
        };
        Some(binary(
            if is_just { GoBinaryOperator::NotEqual } else { GoBinaryOperator::Equal },
            path,
            absent,
        ))
    }

    /// A nullary constructor of a `Sentinel` type is `nil` or its shared cell; the constructor
    /// with fields is every other cell.
    fn sentinel_test(
        &self,
        layout: &DataLayout,
        constructor: usize,
        path: GoExpression,
    ) -> GoExpression {
        let shared = |index: usize, tag: &str| {
            if layout.is_nil_nullary(index) {
                return GoExpression::nil();
            }
            let name = self.shared_nullaries.get(tag).unwrap_or_else(|| {
                unreachable!("invariant violated: a Sentinel nullary has no shared cell")
            });
            identifier_expression(name)
        };
        let this = &layout.constructors[constructor];
        if this.fields.is_empty() {
            return binary(GoBinaryOperator::Equal, path, shared(constructor, &this.tag));
        }
        layout
            .constructors
            .iter()
            .enumerate()
            .filter(|(_, other)| other.fields.is_empty())
            .map(|(index, other)| {
                binary(GoBinaryOperator::NotEqual, path.clone(), shared(index, &other.tag))
            })
            .reduce(|left, right| binary(GoBinaryOperator::LogicalAnd, left, right))
            .unwrap_or(GoExpression::Boolean(true))
    }
}

pub(super) fn maybe_boolean_test(
    layout: &DataLayout,
    arguments: &[Pattern],
    path: GoExpression,
) -> Option<GoExpression> {
    let Some(MaybeLayout::Boolean { true_, false_, .. }) = &layout.maybe else { return None };
    let [Pattern { kind: PatternKind::Literal(Literal::Boolean(value)), .. }] = arguments else {
        return None;
    };
    let constant = if *value { true_ } else { false_ };
    Some(binary(GoBinaryOperator::Equal, path, identifier_expression(constant)))
}

pub(super) fn constructor_field(
    layout: &DataLayout,
    constructor: usize,
    position: usize,
    path: GoExpression,
) -> GoExpression {
    match &layout.maybe {
        None | Some(MaybeLayout::Struct { .. }) => {
            layout.read_slot(&layout.constructors[constructor].fields[position].0, path)
        }
        Some(MaybeLayout::Char { .. }) => {
            GoExpression::Conversion { type_: GoType::Rune, value: Box::new(path) }
        }
        Some(MaybeLayout::Boolean { true_, .. }) => {
            binary(GoBinaryOperator::Equal, path, identifier_expression(true_))
        }
        Some(MaybeLayout::Pointer { .. }) => path,
        Some(MaybeLayout::Boxed { .. }) => {
            GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand: Box::new(path) }
        }
    }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn mentioned_maybe(&mut self, monotype: MonotypeId) -> GoResult<Option<MonotypeId>> {
        match self.monotypes.get(monotype).clone() {
            Monotype::Data(data) => {
                if self.maybe_payload(&data)?.is_some() {
                    return Ok(Some(monotype));
                }
                Ok(None)
            }
            Monotype::Array(element) => self.mentioned_maybe(element),
            Monotype::Function(argument, result) => match self.mentioned_maybe(argument)? {
                Some(maybe) => Ok(Some(maybe)),
                None => self.mentioned_maybe(result),
            },
            _ => Ok(None),
        }
    }

    pub(super) fn just_function(&mut self, maybe: MonotypeId) -> GoResult<GoExpression> {
        self.constructor_function(maybe, "Just")
    }

    pub(super) fn nothing_value(&mut self, maybe: MonotypeId) -> GoResult<GoExpression> {
        let (data, nothing) = self.constructor_named(maybe, "Nothing")?;
        self.construct(&data, nothing, vec![])
    }

    /// The `Maybe b` of a `Maybe (Array (Maybe b))`.
    pub(super) fn array_payload_maybe(&mut self, maybe: MonotypeId) -> GoResult<MonotypeId> {
        let (data, just) = self.constructor_named(maybe, "Just")?;
        let layout = self.data_layout(&data)?;
        let [(_, payload)] = &layout.constructors[just].fields[..] else {
            unreachable!("invariant violated: Just has one field")
        };
        let Monotype::Array(element) = self.monotypes.get(*payload).clone() else {
            unreachable!("invariant violated: the Maybe holds an array")
        };
        Ok(element)
    }

    pub(super) fn is_just_function(&mut self, maybe: MonotypeId) -> GoResult<GoExpression> {
        let (data, just) = self.constructor_named(maybe, "Just")?;
        let layout = self.data_layout(&data)?;
        let parameter = self.temporary("maybe");
        let is_just = self
            .constructor_test(&layout, just, identifier_expression(&parameter))
            .expect("invariant violated: Just is one of two constructors");
        Ok(GoExpression::Function {
            parameters: vec![(parameter, self.go_type(maybe)?)],
            result: Some(GoType::Bool),
            body: vec![GoStatement::Return(Some(is_just))],
        })
    }

    pub(super) fn just_value_function(&mut self, maybe: MonotypeId) -> GoResult<GoExpression> {
        let (data, just) = self.constructor_named(maybe, "Just")?;
        let layout = self.data_layout(&data)?;
        let [(_, payload_monotype)] = layout.constructors[just].fields[..] else {
            unreachable!("invariant violated: Just has one field")
        };
        let parameter = self.temporary("maybe");
        let value = identifier_expression(&parameter);
        let is_just = self
            .constructor_test(&layout, just, value.clone())
            .expect("invariant violated: Just is one of two constructors");
        let payload = constructor_field(&layout, just, 0, value);
        let mut then = vec![];
        let addressed = if is_simple(&payload) {
            payload
        } else {
            let name = self.temporary("payload");
            then.push(GoStatement::Define { names: vec![name.clone()], values: vec![payload] });
            identifier_expression(&name)
        };
        then.push(GoStatement::Return(Some(GoExpression::Address(Box::new(addressed)))));
        let payload_type = self.go_type(payload_monotype)?;
        Ok(GoExpression::Function {
            parameters: vec![(parameter, self.go_type(maybe)?)],
            result: Some(GoType::Pointer(Box::new(payload_type))),
            body: vec![
                GoStatement::If { condition: is_just, then, otherwise: vec![] },
                GoStatement::Return(Some(GoExpression::nil())),
            ],
        })
    }
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn char_nothings(&self) -> FxHashMap<String, String> {
        let layouts = self.data_layouts.values().filter_map(|layout| match &layout.maybe {
            Some(MaybeLayout::Char { nothing, .. }) => Some((nothing.clone(), layout.name.clone())),
            _ => None,
        });
        layouts.collect()
    }
}

pub(super) fn compare_chars_whole(
    declarations: &mut [GoDeclaration],
    nothings: &FxHashMap<String, String>,
) {
    if nothings.is_empty() {
        return;
    }
    let mut whole = WholeChars { nothings };
    for declaration in declarations {
        go_traversal::declaration(&mut whole, declaration);
    }
}

struct WholeChars<'n> {
    nothings: &'n FxHashMap<String, String>,
}

impl Walk for WholeChars<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        go_traversal::expression(self, value);
        if let Some(whole) = self.whole_comparison(value) {
            *value = whole;
        }
    }
}

impl WholeChars<'_> {
    fn whole_comparison(&self, value: &GoExpression) -> Option<GoExpression> {
        let GoExpression::Binary { operator, left, right } = value else { return None };
        let (presence, payload) = match operator {
            GoBinaryOperator::LogicalAnd => (GoBinaryOperator::NotEqual, GoBinaryOperator::Equal),
            GoBinaryOperator::LogicalOr => (GoBinaryOperator::Equal, GoBinaryOperator::NotEqual),
            _ => return None,
        };
        let (before, tested) = match &**left {
            GoExpression::Binary { operator: inner, left: before, right: tested }
                if inner == operator =>
            {
                (Some(&**before), &**tested)
            }
            tested => (None, tested),
        };
        let (char, type_name) = self.nothing_test(tested, presence)?;
        let compared = payload_comparison(right, payload, char)?;
        let compared = match compared {
            GoExpression::Rune(_) => compared.clone(),
            _ => GoExpression::Conversion {
                type_: GoType::Named(type_name.to_string()),
                value: Box::new(compared.clone()),
            },
        };
        let whole = binary(payload, char.clone(), compared);
        Some(match before {
            Some(before) => binary(*operator, before.clone(), whole),
            None => whole,
        })
    }

    fn nothing_test<'e>(
        &self,
        tested: &'e GoExpression,
        presence: GoBinaryOperator,
    ) -> Option<(&'e GoExpression, &str)> {
        let GoExpression::Binary { operator, left, right } = tested else { return None };
        if *operator != presence {
            return None;
        }
        let GoExpression::Identifier(nothing) = &**right else { return None };
        let type_name = self.nothings.get(nothing)?;
        matches!(**left, GoExpression::Identifier(_)).then_some((&**left, type_name.as_str()))
    }
}

fn payload_comparison<'e>(
    comparison: &'e GoExpression,
    operator: GoBinaryOperator,
    char: &GoExpression,
) -> Option<&'e GoExpression> {
    let GoExpression::Binary { operator: compared, left, right } = comparison else { return None };
    if *compared != operator {
        return None;
    }
    let is_payload = |side: &GoExpression| matches!(side, GoExpression::Conversion { type_: GoType::Rune, value } if **value == *char);
    if is_payload(left) && !is_payload(right) {
        return Some(right);
    }
    is_payload(right).then_some(&**left)
}
