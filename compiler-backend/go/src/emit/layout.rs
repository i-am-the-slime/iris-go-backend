//! The Go struct of a data type with fields.
//!
//! Go's allocator charges for every byte of a cell and the garbage collector
//! scans a cell only up to its last pointer, so the struct is kept small and
//! its pointers come first:
//!
//! - The tag is a `uint8` when the constructors fit in one.
//! - Constructors store fields of one type in the same slots, since a value
//!   holds one constructor at a time ([`Assignment`]). `Add Expr Expr | Mul
//!   Expr Expr` needs two slots, not four, and `Restock Sku Int | Rename Sku
//!   String` two strings and an int.
//! - Slots are declared in an order that leaves no padding between them, with
//!   every slot that holds a pointer before every slot that holds none.
//! - A boxed type of several constructors whose struct grows past a few hundred bytes holds its
//!   largest records and structs through pointers ([`Emitter::held_by_pointer`]), so that one
//!   constructor's cell does not pay for every other's values.
//!
//! The same plan sizes a data type that is small enough to be held by value,
//! so the size limit is applied to the struct Go actually lays out.

use std::rc::Rc;

use rustc_hash::{FxHashMap, FxHashSet};

mod keys;

use super::Emitter;
use crate::error::GoResult;
use crate::monotype::{DataConstructor, DataType, Failure, Monotype, MonotypeId, Monotypes};
use crate::naming::TypeNoun;
use crate::syntax::GoType;

/// The size and alignment Go gives a value, and whether the collector scans it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Shape {
    size: usize,
    align: usize,
    pointers: bool,
}

impl Shape {
    const POINTER: Shape = Shape { size: 8, align: 8, pointers: true };

    fn scalar(size: usize) -> Shape {
        Shape { size, align: size.max(1), pointers: false }
    }

    fn words(words: usize) -> Shape {
        Shape { size: 8 * words, align: 8, pointers: true }
    }

    /// A struct of fields declared in the given order.
    fn of_struct(fields: impl IntoIterator<Item = Shape>) -> Shape {
        let mut size: usize = 0;
        let mut align = 1;
        let mut pointers = false;
        let mut last_is_empty = false;
        for field in fields {
            size = size.next_multiple_of(field.align) + field.size;
            align = align.max(field.align);
            pointers |= field.pointers;
            last_is_empty = field.size == 0;
        }
        // Go pads a trailing empty field, so that its address stays inside the struct.
        if last_is_empty && size > 0 {
            size += 1;
        }
        Shape { size: size.next_multiple_of(align), align, pointers }
    }

    pub(super) fn size(self) -> usize {
        self.size
    }

    /// Empty slots first, then slots holding pointers, then the rest, each
    /// group from the widest alignment down, which leaves no padding between
    /// slots of one group.
    pub(super) fn declaration_rank(self) -> (u8, std::cmp::Reverse<usize>) {
        let group = if self.size == 0 {
            0
        } else if self.pointers {
            1
        } else {
            2
        };
        (group, std::cmp::Reverse(self.align))
    }
}

/// The tag of a data type with this many constructors.
pub(super) fn tag_type(constructors: usize) -> GoType {
    if constructors <= 256 { GoType::Named("uint8".into()) } else { GoType::Int }
}

pub(super) fn unique_type() -> GoType {
    GoType::Named("uint8".into())
}

const EDGE_LIMIT: usize = 8;

/// The largest struct of a type of several constructors that holds every slot by value.
const POINTED_STRUCT_LIMIT: usize = 256;
/// The largest slot that is held by value however large its struct: a pointer would save little
/// and cost an allocation.
const POINTED_SLOT_MINIMUM: usize = 24;

pub(super) struct EdgeBits {
    bits: Vec<Vec<Option<u8>>>,
}

impl EdgeBits {
    pub(super) fn bit(&self, constructor: usize, field: usize) -> Option<u8> {
        self.bits[constructor].get(field).copied().flatten()
    }
}

fn tag_shape(constructors: usize) -> Shape {
    if constructors <= 256 { Shape::scalar(1) } else { Shape::scalar(8) }
}

/// Where each constructor keeps its fields in its data type's struct.
pub(super) struct SlotPlan {
    /// The slot of each field of each constructor.
    pub constructors: Vec<Vec<String>>,
    /// The struct's fields in declaration order.
    pub slots: Vec<Slot>,
    /// How many of the slots come before the first slot without pointers.
    pub pointer_prefix: usize,
    /// The size and alignment of the struct.
    pub shape: Shape,
}

pub(super) enum Slot {
    Tag,
    Unique,
    Field { name: String, monotype: MonotypeId },
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// Plans the struct of a data type whose constructors have fields.
    pub(super) fn plan_slots(&mut self, constructors: &[DataConstructor]) -> GoResult<SlotPlan> {
        self.plan_tracked_slots(constructors, false)
    }

    pub(super) fn plan_tracked_slots(
        &mut self,
        constructors: &[DataConstructor],
        tracked: bool,
    ) -> GoResult<SlotPlan> {
        let reserved = Reserved { tagged: constructors.len() > 1 };
        let keys =
            keys::keys(constructors, Assignment::by_type(constructors, self.monotypes), tracked);
        let mut nouns = vec![];
        for constructor in constructors {
            let mut fields = vec![];
            for &field in &constructor.fields {
                fields.push(self.slot_noun(field)?);
            }
            nouns.push(fields);
        }
        let named = NamedSlots::new(constructors, &keys, &nouns, reserved);
        self.arrange_tracked_slots(constructors.len(), named.constructors, named.fields, tracked)
    }

    /// The name of a slot holding a value of the monotype, after its type, or `None` when no
    /// name describes the type.
    fn slot_noun(&mut self, monotype: MonotypeId) -> GoResult<Option<String>> {
        Ok(self.type_noun(monotype)?.map(|noun| noun.slot_name()))
    }

    fn type_noun(&mut self, monotype: MonotypeId) -> GoResult<Option<TypeNoun>> {
        let applied = |emitter: &mut Self, head: &str, arguments: &[MonotypeId]| {
            let mut nouns = vec![];
            for &argument in arguments {
                nouns.push(emitter.type_noun(argument)?);
            }
            GoResult::Ok(Some(TypeNoun::applied(head, nouns)))
        };
        let plain = |name: &str| Ok(Some(TypeNoun::plain(name)));
        match self.monotypes.get(monotype).clone() {
            Monotype::Int => plain("Int"),
            Monotype::Number => plain("Number"),
            Monotype::Boolean => plain("Boolean"),
            Monotype::Char => plain("Char"),
            Monotype::String => plain("String"),
            Monotype::Unit => plain("Unit"),
            Monotype::Error => plain("Error"),
            Monotype::Regex => plain("Regex"),
            Monotype::Mutex => plain("Mutex"),
            Monotype::BigInt => plain("BigInt"),
            Monotype::Int64 => plain("Int64"),
            Monotype::UInt64 => plain("UInt64"),
            Monotype::Array(element) | Monotype::FixedArray(_, element) => {
                Ok(Some(TypeNoun::array(self.type_noun(element)?)))
            }
            Monotype::MutableArray(element) => applied(self, "STArray", &[element]),
            Monotype::Reference(element) => applied(self, "Ref", &[element]),
            Monotype::Effect(element) => applied(self, "Effect", &[element]),
            Monotype::Lazy(element) => applied(self, "Lazy", &[element]),
            Monotype::ConsList(element) => applied(self, "List", &[element]),
            Monotype::Object(element) => applied(self, "Object", &[element]),
            Monotype::Nullable(element) => applied(self, "Nullable", &[element]),
            Monotype::HashMap(key, value) | Monotype::OrderedMap(key, value) => {
                applied(self, "Map", &[key, value])
            }
            Monotype::Data(data) | Monotype::ForeignData(data) | Monotype::Recursive(data) => {
                let head = self.context.type_name(data.file_id, data.item)?;
                let mut nouns = vec![];
                for &argument in data.arguments.iter() {
                    nouns.push(self.context.type_noun(argument)?);
                }
                let either =
                    self.context.is_type(data.file_id, data.item, "Data.Either", "Either")?;
                Ok(Some(if nouns.is_empty() {
                    TypeNoun::plain(&head)
                } else if let [left, right] = nouns.as_slice()
                    && either
                {
                    TypeNoun::either(left.clone(), right.clone())
                } else {
                    TypeNoun::applied(&head, nouns)
                }))
            }
            Monotype::Record(_)
            | Monotype::Function(..)
            | Monotype::Erased(_)
            | Monotype::Opaque => Ok(None),
        }
    }

    pub(super) fn edge_bits(&mut self, data: &DataType) -> GoResult<Option<Rc<EdgeBits>>> {
        if let Some(bits) = self.edge_bits.get(data) {
            return Ok(bits.clone());
        }
        let bits = self.plan_edge_bits(data)?.map(Rc::new);
        self.edge_bits.insert(data.clone(), bits.clone());
        Ok(bits)
    }

    fn plan_edge_bits(&mut self, data: &DataType) -> GoResult<Option<EdgeBits>> {
        if !self.has_unique_room(data)? {
            return Ok(None);
        }
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(Failure::in_code_generation)?;
        let (_, Some(plan)) = self.slot_plan(data, &constructors, true)? else { return Ok(None) };
        let mut slot_bits: FxHashMap<String, u8> = FxHashMap::default();
        for slot in &plan.slots {
            let Slot::Field { name, monotype } = slot else { continue };
            let Monotype::Data(target) = self.monotypes.get(*monotype).clone() else { continue };
            if !self.reaches(&target, data)? || !self.has_unique_room(&target)? {
                continue;
            }
            if slot_bits.len() == EDGE_LIMIT {
                return Ok(None);
            }
            slot_bits.insert(name.clone(), 1 << slot_bits.len());
        }
        if slot_bits.is_empty() {
            return Ok(None);
        }
        let bits = plan
            .constructors
            .iter()
            .map(|slots| slots.iter().map(|slot| slot_bits.get(slot).copied()).collect())
            .collect();
        Ok(Some(EdgeBits { bits }))
    }

    fn has_unique_room(&mut self, data: &DataType) -> GoResult<bool> {
        if let Some(&room) = self.unique_rooms.get(data) {
            return Ok(room);
        }
        self.unique_rooms.insert(data.clone(), false);
        let room = self.is_cell(data) && self.maybe_payload(data)?.is_none() && {
            let constructors = self
                .monotypes
                .constructors(&mut self.context, data)
                .map_err(Failure::in_code_generation)?;
            let (_, untracked) = self.slot_plan(data, &constructors, false)?;
            let (_, tracked) = self.slot_plan(data, &constructors, true)?;
            match (untracked, tracked) {
                (Some(untracked), Some(tracked)) => untracked.shape.size() == tracked.shape.size(),
                _ => false,
            }
        };
        self.unique_rooms.insert(data.clone(), room);
        Ok(room)
    }

    /// The slots of a boxed type of several constructors that hold a pointer to their value.
    ///
    /// Every cell is as large as the struct, whichever constructor it holds, so a struct that
    /// keeps a record or a struct held by value for each of many constructors charges each of
    /// them for all the others: language-cst-parser's `Expr` is over three kilobytes, and an
    /// identifier pays for it all. Once a struct is larger than [`POINTED_STRUCT_LIMIT`], its
    /// largest such slots hold a pointer instead, until it is no larger than
    /// [`super::INLINE_DATA_LIMIT`]: a cell pays one word for each, and only the constructor
    /// that has the value allocates it.
    pub(super) fn held_by_pointer(&mut self, plan: &SlotPlan) -> GoResult<FxHashSet<String>> {
        let mut pointed = FxHashSet::default();
        if plan.shape.size() <= POINTED_STRUCT_LIMIT {
            return Ok(pointed);
        }
        let mut candidates = vec![];
        for slot in &plan.slots {
            let Slot::Field { name, monotype } = slot else { continue };
            if self.is_struct_value(*monotype)? {
                let shape = self.value_shape(*monotype)?;
                if shape.size() > POINTED_SLOT_MINIMUM {
                    candidates.push((shape.size(), name.clone()));
                }
            }
        }
        candidates.sort_by(|left, right| right.0.cmp(&left.0).then_with(|| left.1.cmp(&right.1)));
        let mut size = plan.shape.size();
        for (slot_size, name) in candidates {
            if size <= super::INLINE_DATA_LIMIT {
                break;
            }
            size -= slot_size - Shape::POINTER.size();
            pointed.insert(name);
        }
        Ok(pointed)
    }

    /// Whether Go holds a value of the monotype as a struct, which a pointer can stand for.
    fn is_struct_value(&mut self, monotype: MonotypeId) -> GoResult<bool> {
        Ok(match self.monotypes.get(monotype).clone() {
            Monotype::Record(fields) => !fields.is_empty(),
            Monotype::Data(data) => {
                !self.is_boxed(&data)?
                    && self.maybe_payload(&data)?.is_none()
                    && !self.erases_arguments(&data)?
                    && self.inline_shape(&data)?.is_some()
            }
            _ => false,
        })
    }

    /// Plans the struct of a `Sentinel` type, which has one constructor with fields and no tag.
    pub(super) fn plan_untagged_slots(
        &mut self,
        constructors: &[DataConstructor],
        tracked: bool,
    ) -> GoResult<SlotPlan> {
        let plan = self.plan_tracked_slots(constructors, tracked)?;
        let fields = plan.slots.into_iter().filter_map(|slot| match slot {
            Slot::Tag | Slot::Unique => None,
            Slot::Field { name, monotype } => Some((name, monotype)),
        });
        let fields = fields.collect();
        self.arrange_tracked_slots(1, plan.constructors, fields, tracked)
    }

    fn arrange_tracked_slots(
        &mut self,
        tags: usize,
        constructors: Vec<Vec<String>>,
        fields: Vec<(String, MonotypeId)>,
        tracked: bool,
    ) -> GoResult<SlotPlan> {
        let mut slots = vec![];
        if tags > 1 {
            slots.push((Slot::Tag, tag_shape(tags)));
        }
        for (name, monotype) in fields {
            let shape = self.value_shape(monotype)?;
            slots.push((Slot::Field { name, monotype }, shape));
        }
        if tracked {
            slots.push((Slot::Unique, Shape::scalar(1)));
        }
        slots.sort_by_key(|(_, shape)| shape.declaration_rank());
        let shape = Shape::of_struct(slots.iter().map(|(_, shape)| *shape));
        let pointers = slots.iter().filter(|(_, shape)| shape.declaration_rank().0 < 2);
        let pointer_prefix = pointers.count();
        let slots = slots.into_iter().map(|(slot, _)| slot).collect();
        Ok(SlotPlan { constructors, slots, pointer_prefix, shape })
    }

    /// The shape of a data type held by value, or `None` when it cannot be:
    /// it contains itself or erases its arguments.
    pub(super) fn inline_shape(&mut self, data: &DataType) -> GoResult<Option<Shape>> {
        if let Some(&shape) = self.inline_shapes.get(data) {
            return Ok(shape);
        }
        let maybe = match self.maybe_payload(data)? {
            Some(payload) => Some(self.maybe_representation(payload)?),
            None => None,
        };
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(Failure::in_code_generation)?;
        let erases_arguments = self.erases_arguments(data)?;
        let shape = if let Some(shape) = maybe.and_then(maybe_shape) {
            Some(shape)
        } else if erases_arguments || self.contains_itself(data)? {
            None
        } else if constructors.iter().all(|constructor| constructor.fields.is_empty()) {
            Some(tag_shape(constructors.len()))
        } else {
            Some(self.plan_slots(&constructors)?.shape)
        };
        self.inline_shapes.insert(data.clone(), shape);
        Ok(shape)
    }

    /// The data types held by value, through records and other data, in a
    /// field of a recursive data type or in an array's elements: copying the
    /// cell or the array copies them. Computed before any layout, since
    /// whether a type is boxed depends on it.
    pub(super) fn data_copied_by_containers(&mut self) -> GoResult<FxHashSet<DataType>> {
        let mut pending = vec![];
        for monotype in self.monotypes.ids() {
            match self.monotypes.get(monotype).clone() {
                Monotype::Array(element)
                | Monotype::FixedArray(_, element)
                | Monotype::MutableArray(element) => pending.push(element),
                Monotype::Data(data) if self.contains_itself(&data)? => {
                    pending.extend(self.constructor_fields(&data)?)
                }
                _ => {}
            }
        }
        let mut copied = FxHashSet::default();
        while let Some(monotype) = pending.pop() {
            match self.monotypes.get(monotype).clone() {
                Monotype::Data(data) if copied.insert(data.clone()) => {
                    pending.extend(self.constructor_fields(&data)?)
                }
                Monotype::Record(fields) => {
                    pending.extend(fields.iter().map(|field| field.monotype))
                }
                _ => {}
            }
        }
        Ok(copied)
    }

    pub(super) fn value_shape(&mut self, monotype: MonotypeId) -> GoResult<Shape> {
        Ok(match self.monotypes.get(monotype).clone() {
            Monotype::Unit => Shape::scalar(0),
            Monotype::Boolean => Shape::scalar(1),
            Monotype::Char => Shape::scalar(4),
            Monotype::Int | Monotype::Number | Monotype::Int64 | Monotype::UInt64 => {
                Shape::scalar(8)
            }
            // A foreign type's size is the foreign package's choice; one it
            // declares as a number is that number, and any other is counted
            // as an interface value.
            Monotype::ForeignData(data) => match self.foreign_scalar_size(&data)? {
                Some(size) => Shape::scalar(size),
                None => Shape::words(2),
            },
            Monotype::String | Monotype::Erased(_) | Monotype::Opaque => Shape::words(2),
            Monotype::Error => Shape::words(4),
            Monotype::Array(_) => Shape::words(3),
            Monotype::FixedArray(length, element) => {
                let element = self.value_shape(element)?;
                Shape::of_struct(vec![element; length])
            }
            Monotype::Record(fields) => {
                let mut shapes = vec![];
                for field in fields.iter() {
                    shapes.push(self.value_shape(field.monotype)?);
                }
                shapes.sort_by_key(|shape| shape.declaration_rank());
                Shape::of_struct(shapes)
            }
            Monotype::Data(data) => {
                if self.is_boxed(&data)? {
                    Shape::POINTER
                } else {
                    self.inline_shape(&data)?.unwrap_or(Shape::POINTER)
                }
            }
            Monotype::Function(..)
            | Monotype::Effect(_)
            | Monotype::Reference(_)
            | Monotype::MutableArray(_)
            | Monotype::Object(_)
            | Monotype::Nullable(_)
            | Monotype::Regex
            | Monotype::Mutex
            | Monotype::BigInt
            | Monotype::Lazy(_)
            | Monotype::ConsList(_)
            | Monotype::HashMap(..)
            | Monotype::OrderedMap(..)
            | Monotype::Recursive(_) => Shape::POINTER,
        })
    }

    /// The size of a foreign type that the Go next to its module declares as one of Go's
    /// numbers or `bool`, `type Int32 = int32`.
    fn foreign_scalar_size(&mut self, data: &DataType) -> GoResult<Option<usize>> {
        if !data.arguments.is_empty() {
            return Ok(None);
        }
        let module = self.context.module(data.file_id)?;
        let module_name = module.name.clone();
        let type_name = self.context.type_name(data.file_id, data.item)?;
        if crate::foreign::support_data(&module_name, &type_name).is_some() {
            return Ok(None);
        }
        let go_name = self.context.module(data.file_id)?.foreign_type_name(&type_name);
        let declared = self
            .foreign_packages
            .scalar_types
            .iter()
            .find(|(owner, name, _)| *owner == module_name && *name == go_name);
        Ok(declared.and_then(|(_, _, basic)| crate::foreign::scalar_size(basic)))
    }
}

fn maybe_shape(representation: super::maybe::Representation) -> Option<Shape> {
    use super::maybe::Representation;
    match representation {
        Representation::Char => Some(Shape::scalar(8)),
        Representation::Boolean => Some(Shape::scalar(1)),
        Representation::Pointer | Representation::Boxed => Some(Shape::POINTER),
        Representation::Struct => None,
    }
}

/// Which slot each field of each constructor keeps its value in.
///
/// A value holds one constructor at a time, so constructors share slots by type: a
/// constructor's first field of a type takes that type's first slot, its second field of the
/// type the second, and so on. The struct then holds, of each type, as many slots as the
/// constructor with the most fields of it needs: `Restock Sku Int | Rename Sku String | Pay
/// Int` needs two strings and an int, whatever order the fields come in. `Add Expr Expr | Mul
/// Expr Expr` shares both slots.
#[derive(Clone)]
pub(super) struct Assignment {
    /// Each slot, as the constructor and position that first use it, in order of first use.
    pub slots: Vec<(usize, usize)>,
    /// The slot of each field of each constructor.
    pub constructors: Vec<Vec<usize>>,
}

impl Assignment {
    fn by_type(constructors: &[DataConstructor], monotypes: &Monotypes) -> Assignment {
        let mut assignment = Assignment { slots: vec![], constructors: vec![] };
        let mut slot_types: Vec<MonotypeId> = vec![];
        for (index, constructor) in constructors.iter().enumerate() {
            let mut taken = vec![];
            for (position, &field) in constructor.fields.iter().enumerate() {
                let free = (0..slot_types.len()).find(|slot| {
                    !taken.contains(slot) && monotypes.same_without_causes(slot_types[*slot], field)
                });
                let slot = free.unwrap_or_else(|| {
                    slot_types.push(field);
                    assignment.slots.push((index, position));
                    slot_types.len() - 1
                });
                taken.push(slot);
            }
            assignment.constructors.push(taken);
        }
        assignment
    }

    /// Every field in a slot of its own.
    pub(super) fn unshared(constructors: &[DataConstructor]) -> Assignment {
        let mut assignment = Assignment { slots: vec![], constructors: vec![] };
        for (index, constructor) in constructors.iter().enumerate() {
            let start = assignment.slots.len();
            assignment
                .slots
                .extend((0..constructor.fields.len()).map(|position| (index, position)));
            assignment.constructors.push((start..assignment.slots.len()).collect());
        }
        assignment
    }

    /// How many constructors use each slot.
    pub(super) fn users(&self) -> Vec<usize> {
        let mut users = vec![0; self.slots.len()];
        for &slot in self.constructors.iter().flatten() {
            users[slot] += 1;
        }
        users
    }
}

/// The names of the slots, each constructor's and every slot's once.
struct NamedSlots {
    constructors: Vec<Vec<String>>,
    fields: Vec<(String, MonotypeId)>,
}

/// Field names a data type's struct declares beside its constructors' slots.
const RESERVED_SLOTS: &[&str] = &["Tag", "Origin", "Unique"];

impl NamedSlots {
    /// Every slot is named after the type it holds, `Number`, `Ints`, `MaybeString`, so that
    /// constructors sharing a slot share its name too. A type no name describes, a record or a
    /// function, names its slot after the constructor that first uses it: `Link` for its only
    /// field, else `Link0`, `Link1` by position. Names that several slots take, or that the
    /// struct declares besides, such as `Tag`, are numbered from 1 in slot order: `Number1`,
    /// `Number2`, `Tag1`, and `Int64_1` after a digit.
    fn new(
        constructors: &[DataConstructor],
        keys: &keys::Keys,
        nouns: &[Vec<Option<String>>],
        reserved: Reserved,
    ) -> NamedSlots {
        let assignment = &keys.assignment;
        let mut fields = vec![];
        let mut bases = vec![];
        for &(constructor, position) in &assignment.slots {
            let first = &constructors[constructor];
            let base = match &nouns[constructor][position] {
                Some(noun) => noun.clone(),
                None => constructor_slot(first, position),
            };
            bases.push(base.clone());
            fields.push((base, first.fields[position]));
        }
        let mut counts: FxHashMap<&str, usize> = FxHashMap::default();
        for base in &bases {
            *counts.entry(base.as_str()).or_default() += 1;
        }
        let repeated = |base: &str| counts[base] > 1 || reserved.contains(base);
        let mut taken: FxHashSet<String> =
            bases.iter().filter(|base| !repeated(base)).cloned().collect();
        taken.extend(
            RESERVED_SLOTS
                .iter()
                .filter(|&&name| reserved.contains(name))
                .map(|name| name.to_string()),
        );
        for (field, base) in fields.iter_mut().zip(&bases) {
            if repeated(base) {
                let separator = if base.ends_with(|character: char| character.is_ascii_digit()) {
                    "_"
                } else {
                    ""
                };
                let mut number = 1;
                while taken.contains(&format!("{base}{separator}{number}")) {
                    number += 1;
                }
                field.0 = format!("{base}{separator}{number}");
                taken.insert(field.0.clone());
            }
        }
        for (field, key) in fields.iter_mut().zip(&keys.fields) {
            field.0 = crate::naming::slot_name(key, &field.0);
        }
        let constructors = assignment
            .constructors
            .iter()
            .map(|slots| slots.iter().map(|&slot| fields[slot].0.clone()).collect())
            .collect();
        NamedSlots { constructors, fields }
    }
}

#[derive(Clone, Copy)]
struct Reserved {
    tagged: bool,
}

impl Reserved {
    fn contains(self, name: &str) -> bool {
        match name {
            "Tag" => self.tagged,
            name => RESERVED_SLOTS.contains(&name),
        }
    }
}

/// The slot of a field whose type no name describes, after its constructor: `Link` when it is
/// the only field, else `Link0`, `Link1` by position.
fn constructor_slot(constructor: &DataConstructor, position: usize) -> String {
    let name = crate::naming::go_field(&constructor.name);
    if constructor.fields.len() == 1 { name } else { format!("{name}{position}") }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// Which of the offered record fields of the data type's constructors to spread into slots
    /// of their own, which other constructors' fields of their types share: those that make its
    /// struct smaller than holding each record whole does, even where its largest records would
    /// be held through pointers ([`Self::held_by_pointer`]). A record whose spreading saves
    /// nothing stays whole, and keeps the names of its fields. `None` when spreading saves
    /// nothing at all.
    pub(super) fn records_worth_spreading(
        &mut self,
        data: &DataType,
        offered: Vec<Vec<bool>>,
    ) -> GoResult<Option<Vec<Vec<bool>>>> {
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(Failure::in_code_generation)?;
        let with_fields = constructors.iter().filter(|constructor| !constructor.fields.is_empty());
        if with_fields.count() < 2 || self.erases_arguments(data)? {
            return Ok(None);
        }
        let whole = self.held_size(data, &constructors)?;
        let mut chosen = offered;
        let mut size = self.spread_size(&constructors, &chosen)?;
        if size >= whole {
            return Ok(None);
        }
        for constructor in 0..chosen.len() {
            for field in 0..chosen[constructor].len() {
                if !chosen[constructor][field] {
                    continue;
                }
                chosen[constructor][field] = false;
                let kept_whole = self.spread_size(&constructors, &chosen)?;
                if kept_whole <= size {
                    size = kept_whole;
                } else {
                    chosen[constructor][field] = true;
                }
            }
        }
        Ok(chosen.iter().flatten().any(|&spread| spread).then_some(chosen))
    }

    fn spread_size(
        &mut self,
        constructors: &[DataConstructor],
        chosen: &[Vec<bool>],
    ) -> GoResult<usize> {
        let spread = self.monotypes.spread_records(constructors, chosen);
        Ok(self.plan_slots(&spread)?.shape.size())
    }

    /// The size of the data type's struct as it holds its records, after the largest are held
    /// through pointers where it is a boxed type grown past [`POINTED_STRUCT_LIMIT`].
    fn held_size(&mut self, data: &DataType, constructors: &[DataConstructor]) -> GoResult<usize> {
        let plan = self.plan_slots(constructors)?;
        let mut size = plan.shape.size();
        if !self.is_boxed(data)? {
            return Ok(size);
        }
        let pointed = self.held_by_pointer(&plan)?;
        for slot in &plan.slots {
            if let Slot::Field { name, monotype } = slot
                && pointed.contains(name)
            {
                size -= self.value_shape(*monotype)?.size() - Shape::POINTER.size();
            }
        }
        Ok(size)
    }
}
