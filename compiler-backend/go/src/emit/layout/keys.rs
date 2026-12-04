//! The keys the analyses of a struct's slots know them by, which are the names slots had before
//! they were named after their types ([`super::NamedSlots`]).
//!
//! Passes such as int narrowing ([`super::super::narrow_fields`]) tell slots apart only by name.
//! Named after their types, every struct's `Int` would be one slot to them, and a single write
//! they cannot bound would keep every `Int` an `int`. Each slot's internal name holds its key
//! beside its Go name ([`crate::naming::slot_name`]); the analyses read the key and the printer
//! the Go name, so the slots are told apart as they always were.

use rustc_hash::FxHashSet;

use crate::monotype::{DataConstructor, MonotypeId};

/// The slots' keys, in slot order, and the groups of constructors sharing slots they imply.
pub(super) struct Keys {
    pub groups: Vec<Vec<usize>>,
    pub fields: Vec<String>,
}

pub(super) fn keys(
    constructors: &[DataConstructor],
    mut groups: Vec<Vec<usize>>,
    tracked: bool,
) -> Keys {
    let reserved = Reserved { tagged: constructors.len() > 1, tracked };
    let mut named = NamedSlots::new(constructors, &groups, Naming::Readable);
    if !named.are_distinct(reserved) {
        // A constructor named like another's field or the tag, such as
        // `Tag`, numbers its fields after itself.
        named = NamedSlots::new(constructors, &groups, Naming::Positional);
    }
    if !named.are_distinct(reserved) {
        // A constructor named like a shared slot, such as `Field`, keeps its own slots.
        groups = (0..constructors.len()).map(|index| vec![index]).collect();
        named = NamedSlots::new(constructors, &groups, Naming::Positional);
    }
    if !named.are_distinct(reserved) {
        // Labels with one Go spelling, such as a Variant's `a` and `A`, number their slots.
        named.number_repeats(reserved);
    }
    Keys { groups, fields: named.fields.into_iter().map(|(name, _)| name).collect() }
}

/// The names of the slots, each constructor's and every slot's once.
struct NamedSlots {
    constructors: Vec<Vec<String>>,
    fields: Vec<(String, MonotypeId)>,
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

impl NamedSlots {
    /// A constructor with slots of its own names them after itself;
    /// constructors that share slots name them after the position, `Field0`.
    fn new(constructors: &[DataConstructor], groups: &[Vec<usize>], naming: Naming) -> NamedSlots {
        let shared_groups = groups.iter().filter(|group| group.len() > 1).count();
        let constructor_slots = vec![vec![]; constructors.len()];
        let mut named = NamedSlots { constructors: constructor_slots, fields: vec![] };
        let mut shared_index = 0;
        for group in groups {
            let first = &constructors[group[0]];
            let names: Vec<String> = if group.len() > 1 {
                shared_index += 1;
                let prefix = shared_prefix(shared_index, shared_groups);
                (0..first.fields.len()).map(|position| format!("{prefix}{position}")).collect()
            } else {
                own_slots(first, constructors.len(), naming)
            };
            for &constructor in group {
                let count = constructors[constructor].fields.len();
                named.constructors[constructor] = names[..count].to_vec();
            }
            named.fields.extend(names.into_iter().zip(first.fields.iter().copied()));
        }
        named
    }

    /// Gives each slot that repeats an earlier slot's name, or a name the struct declares
    /// besides, the lowest number that is free. Every constructor keeps slots of its own.
    fn number_repeats(&mut self, reserved: Reserved) {
        let mut taken: FxHashSet<String> = RESERVED_SLOTS
            .iter()
            .filter(|&&name| reserved.contains(name))
            .map(|name| name.to_string())
            .collect();
        let mut field = 0;
        for slots in &mut self.constructors {
            for slot in slots.iter_mut() {
                if taken.contains(slot.as_str()) {
                    *slot = crate::naming::numbered(slot, |name| taken.contains(name));
                }
                taken.insert(slot.clone());
                self.fields[field].0 = slot.clone();
                field += 1;
            }
        }
    }

    /// Whether no two slots share a name, nor a slot a name the struct
    /// declares besides, such as the tag of a type of several constructors.
    fn are_distinct(&self, reserved: Reserved) -> bool {
        let mut seen = FxHashSet::default();
        self.fields.iter().all(|(name, _)| !reserved.contains(name) && seen.insert(name.as_str()))
    }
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

/// The slots of a constructor that shares them with no other.
fn own_slots(constructor: &DataConstructor, constructors: usize, naming: Naming) -> Vec<String> {
    let name = crate::naming::go_field(&constructor.name);
    let count = constructor.fields.len();
    match naming {
        Naming::Readable if count == 1 => vec![name],
        Naming::Readable if constructors == 1 && count <= ORDINALS.len() => {
            ORDINALS[..count].iter().map(|ordinal| ordinal.to_string()).collect()
        }
        _ => (0..count).map(|position| format!("{name}{position}")).collect(),
    }
}

/// The prefix of the slots that several constructors share: `Field`, or
/// `FieldA`, `FieldB` when a type has more than one set of shared slots.
fn shared_prefix(index: usize, count: usize) -> String {
    if count == 1 {
        return "Field".into();
    }
    let mut letters = String::new();
    let mut remaining = index;
    while remaining > 0 {
        remaining -= 1;
        letters.insert(0, (b'A' + (remaining % 26) as u8) as char);
        remaining /= 26;
    }
    format!("Field{letters}")
}
