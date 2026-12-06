//! The keys the analyses of a struct's slots know them by, which are the names slots had before
//! they were named after their types ([`super::NamedSlots`]).
//!
//! Passes such as int narrowing ([`super::super::narrow_fields`]) tell slots apart only by name.
//! Named after their types, every struct's `Int` would be one slot to them, and a single write
//! they cannot bound would keep every `Int` an `int`. Each slot's internal name holds its key
//! beside its Go name ([`crate::naming::slot_name`]); the analyses read the key and the printer
//! the Go name, so the slots are told apart as they always were.

use rustc_hash::FxHashSet;

use super::Assignment;
use crate::monotype::DataConstructor;

/// The slots' keys, in slot order, and the assignment of fields to slots they hold for.
pub(super) struct Keys {
    pub assignment: Assignment,
    pub fields: Vec<String>,
}

pub(super) fn keys(
    constructors: &[DataConstructor],
    mut assignment: Assignment,
    tracked: bool,
) -> Keys {
    let reserved = Reserved { tagged: constructors.len() > 1, tracked };
    let mut named = named_slots(constructors, &assignment, Naming::Readable);
    if !are_distinct(&named, reserved) {
        // A constructor named like another's field or the tag, such as
        // `Tag`, numbers its fields after itself.
        named = named_slots(constructors, &assignment, Naming::Positional);
    }
    if !are_distinct(&named, reserved) {
        // A constructor named like a shared slot, such as `Field`, keeps its own slots.
        assignment = Assignment::unshared(constructors);
        named = named_slots(constructors, &assignment, Naming::Positional);
    }
    if !are_distinct(&named, reserved) {
        // Labels with one Go spelling, such as a Variant's `a` and `A`, number their slots.
        number_repeats(&mut named, reserved);
    }
    Keys { assignment, fields: named }
}

/// How the slots a constructor keeps to itself are named.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Naming {
    /// After the constructor when it has one field, `Just`; by ordinal when
    /// the type has one constructor, `First`, `Second`; else by position.
    Readable,
    /// After the constructor and the position, `Cons0`, `Cons1`.
    Positional,
}

/// Field names a data type's struct declares beside its constructors' slots.
const RESERVED_SLOTS: &[&str] = &["Tag", "Origin", "Unique"];

const ORDINALS: &[&str] = &[
    "First", "Second", "Third", "Fourth", "Fifth", "Sixth", "Seventh", "Eighth", "Ninth", "Tenth",
    "Eleventh", "Twelfth",
];

/// A slot only one constructor uses is named after it; slots several constructors share are
/// `Field0`, `Field1` in slot order.
fn named_slots(
    constructors: &[DataConstructor],
    assignment: &Assignment,
    naming: Naming,
) -> Vec<String> {
    let users = assignment.users();
    let mut shared = 0;
    let mut names = vec![];
    for (slot, &(constructor, position)) in assignment.slots.iter().enumerate() {
        if users[slot] > 1 {
            names.push(format!("Field{shared}"));
            shared += 1;
        } else {
            names.push(own_slot(&constructors[constructor], position, constructors.len(), naming));
        }
    }
    names
}

/// Gives each slot that repeats an earlier slot's name, or a name the struct declares
/// besides, the lowest number that is free.
fn number_repeats(names: &mut [String], reserved: Reserved) {
    let mut taken: FxHashSet<String> = RESERVED_SLOTS
        .iter()
        .filter(|&&name| reserved.contains(name))
        .map(|name| name.to_string())
        .collect();
    for name in names.iter_mut() {
        if taken.contains(name.as_str()) {
            *name = crate::naming::numbered(name, |candidate| taken.contains(candidate));
        }
        taken.insert(name.clone());
    }
}

/// Whether no two slots share a name, nor a slot a name the struct
/// declares besides, such as the tag of a type of several constructors.
fn are_distinct(names: &[String], reserved: Reserved) -> bool {
    let mut seen = FxHashSet::default();
    names.iter().all(|name| !reserved.contains(name) && seen.insert(name.as_str()))
}

#[derive(Clone, Copy)]
struct Reserved {
    tagged: bool,
    tracked: bool,
}

impl Reserved {
    fn contains(self, name: &str) -> bool {
        match name {
            "Tag" => self.tagged,
            "Unique" => self.tracked,
            name => RESERVED_SLOTS.contains(&name),
        }
    }
}

/// The slot of a constructor's field that no other constructor shares.
fn own_slot(
    constructor: &DataConstructor,
    position: usize,
    constructors: usize,
    naming: Naming,
) -> String {
    let name = crate::naming::go_field(&constructor.name);
    let count = constructor.fields.len();
    match naming {
        Naming::Readable if count == 1 => name,
        Naming::Readable if constructors == 1 && count <= ORDINALS.len() => {
            ORDINALS[position].to_string()
        }
        _ => format!("{name}{position}"),
    }
}
