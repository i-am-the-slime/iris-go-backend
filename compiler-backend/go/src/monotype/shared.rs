//! Interning from several threads at once, as the simplifier does while it simplifies the
//! functions of a program side by side. A type met for the first time then waits under an id of
//! its own until the work is done, and takes the id it would have had had the work been done
//! one function after another: the types are numbered in the order of the work that first asked
//! for them, the order each piece of work asked in, as one thread doing all of it would number
//! them.

use std::cell::Cell;
use std::sync::Mutex;

use rustc_hash::FxHashMap;

use super::{Monotype, MonotypeId, Monotypes, RecordField};

/// The types interned while interning is shared, by the id they wait under.
#[derive(Default)]
pub(super) struct Pending {
    /// The id the first waiting type takes, the number of types interned before sharing began.
    first: u32,
    types: boxcar::Vec<Monotype>,
    index: Mutex<PendingIndex>,
}

#[derive(Default)]
struct PendingIndex {
    ids: FxHashMap<Monotype, MonotypeId>,
    /// For each waiting type, the earliest place in the work that asked for it.
    first_asked: Vec<Asked>,
}

/// A place in the work done one piece after another: the piece, and how many types it had asked
/// for that were not interned before sharing began.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Asked {
    pub work: u32,
    pub request: u32,
}

thread_local! {
    static ASKING: Cell<Asked> = const { Cell::new(Asked { work: 0, request: 0 }) };
}

/// Marks the types the current thread interns as asked for by the piece of work `work`, until the
/// guard is dropped: a thread that helps with other work while it waits takes up its own again.
pub struct AskingAs {
    enclosing: Asked,
}

impl AskingAs {
    pub fn work(work: u32) -> AskingAs {
        AskingAs { enclosing: ASKING.replace(Asked { work, request: 0 }) }
    }
}

impl Drop for AskingAs {
    fn drop(&mut self) {
        ASKING.set(self.enclosing);
    }
}

fn next_request() -> Asked {
    let asked = ASKING.get();
    ASKING.set(Asked { request: asked.request + 1, ..asked });
    asked
}

impl Pending {
    pub(super) fn get(&self, id: MonotypeId) -> &Monotype {
        let index = (id.0 - self.first) as usize;
        self.types.get(index).expect("invariant violated: a monotype id is interned")
    }
}

impl Monotypes {
    /// Lets [`Monotypes::intern_shared`] intern from any thread until [`Monotypes::settle_shared`].
    pub fn share_interning(&mut self) {
        self.pending = Pending { first: self.interned.len() as u32, ..Pending::default() };
    }

    /// The id of the type, interning it if it is new, through a shared reference.
    pub fn intern_shared(&self, monotype: Monotype) -> MonotypeId {
        if let Some(&id) = self.lookup.get(&monotype) {
            return id;
        }
        let asked = next_request();
        let mut index = self.pending.index.lock().expect("invariant violated: interning panicked");
        if let Some(&id) = index.ids.get(&monotype) {
            let position = (id.0 - self.pending.first) as usize;
            let first = &mut index.first_asked[position];
            *first = (*first).min(asked);
            return id;
        }
        let position = self.pending.types.push(monotype.clone());
        let id = MonotypeId(self.pending.first + position as u32);
        index.ids.insert(monotype, id);
        index.first_asked.push(asked);
        id
    }

    pub fn function_shared(&self, argument: MonotypeId, result: MonotypeId) -> MonotypeId {
        self.intern_shared(Monotype::Function(argument, result))
    }

    /// Ends sharing: each type interned through [`Monotypes::intern_shared`] takes the id that
    /// the order of the work that first asked for it gives. The ids the types waited under map to
    /// these, `None` when no type was new.
    pub fn settle_shared(&mut self) -> Option<SettledTypes> {
        let pending = std::mem::take(&mut self.pending);
        let index = pending.index.into_inner().expect("invariant violated: interning panicked");
        if index.first_asked.is_empty() {
            return None;
        }
        let mut order: Vec<usize> = (0..index.first_asked.len()).collect();
        order.sort_by_key(|&position| index.first_asked[position]);
        let first = pending.first;
        let mut settled = vec![MonotypeId(0); order.len()];
        for (rank, &position) in order.iter().enumerate() {
            settled[position] = MonotypeId(first + rank as u32);
        }
        let settled = SettledTypes { first, settled };
        let mut types: Vec<Option<Monotype>> = pending.types.into_iter().map(Some).collect();
        for &position in &order {
            let monotype = types[position].take().expect("invariant violated: settled twice");
            let monotype = settled.monotype(monotype);
            let id = MonotypeId(self.interned.len() as u32);
            self.interned.push(monotype.clone());
            self.lookup.insert(monotype, id);
        }
        Some(settled)
    }
}

/// Where the types interned while sharing settled.
pub struct SettledTypes {
    first: u32,
    settled: Vec<MonotypeId>,
}

impl SettledTypes {
    /// Whether every type already waited under the id it settled at.
    pub fn changes_nothing(&self) -> bool {
        let in_place = |(position, id): (usize, &MonotypeId)| id.0 == self.first + position as u32;
        self.settled.iter().enumerate().all(in_place)
    }

    pub fn id(&self, id: MonotypeId) -> MonotypeId {
        match id.0.checked_sub(self.first) {
            Some(position) => self.settled[position as usize],
            None => id,
        }
    }

    pub fn monotype(&self, monotype: Monotype) -> Monotype {
        let id = |id: MonotypeId| self.id(id);
        match monotype {
            Monotype::Array(element) => Monotype::Array(id(element)),
            Monotype::FixedArray(length, element) => Monotype::FixedArray(length, id(element)),
            Monotype::Record(fields) => {
                let fields = fields.iter().map(|field| RecordField {
                    label: field.label.clone(),
                    monotype: id(field.monotype),
                });
                Monotype::Record(fields.collect())
            }
            Monotype::Function(argument, result) => Monotype::Function(id(argument), id(result)),
            Monotype::Effect(result) => Monotype::Effect(id(result)),
            Monotype::Reference(element) => Monotype::Reference(id(element)),
            Monotype::MutableArray(element) => Monotype::MutableArray(id(element)),
            Monotype::Object(element) => Monotype::Object(id(element)),
            Monotype::Nullable(element) => Monotype::Nullable(id(element)),
            Monotype::Lazy(element) => Monotype::Lazy(id(element)),
            Monotype::ConsList(element) => Monotype::ConsList(id(element)),
            Monotype::HashMap(key, value) => Monotype::HashMap(id(key), id(value)),
            Monotype::OrderedMap(key, value) => Monotype::OrderedMap(id(key), id(value)),
            Monotype::Int
            | Monotype::Number
            | Monotype::Boolean
            | Monotype::Char
            | Monotype::String
            | Monotype::Unit
            | Monotype::Error
            | Monotype::Opaque
            | Monotype::Regex
            | Monotype::Mutex
            | Monotype::BigInt
            | Monotype::Int64
            | Monotype::UInt64
            | Monotype::Data(_)
            | Monotype::ForeignData(_)
            | Monotype::Recursive(_)
            | Monotype::Erased(_) => monotype,
        }
    }
}
