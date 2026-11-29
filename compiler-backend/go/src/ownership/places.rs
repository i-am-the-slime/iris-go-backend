//! Places: where a value holds the heap containers that ownership follows.
//!
//! A container is a value whose memory a write could change in place: an array, an object, a
//! string, a map of any representation, or a data type of cells. A record or a product, a data
//! type of one constructor, is no container: Go keeps it by value, so it holds the containers of
//! its fields, each at a place of its own. A place is the path of fields that leads to one, empty
//! for the value itself; a value of a type that holds no container has no places, and one that
//! holds too many, or too deep, has more than ownership follows.

use smol_str::SmolStr;

use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// How deep a place may lead into records and products.
pub(crate) const DEPTH_LIMIT: usize = 3;

/// How many places a value may have, one bit each in a mask.
pub(crate) const PLACE_LIMIT: usize = 64;

/// One field on the way to a container.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) enum Step {
    Field(SmolStr),
    Constructor { constructor: usize, field: usize },
}

/// The fields that lead from a value to one of its containers; none for the value itself.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) struct Place(pub(crate) Vec<Step>);

impl Place {
    /// The value itself.
    pub(crate) fn whole() -> Place {
        Place(vec![])
    }

    /// The labels of a place that only records lead to.
    pub(crate) fn labels(&self) -> Option<Vec<SmolStr>> {
        let label = |step: &Step| match step {
            Step::Field(label) => Some(label.clone()),
            Step::Constructor { .. } => None,
        };
        self.0.iter().map(label).collect()
    }

    /// Whether the place is this one or lies inside it.
    pub(crate) fn within(&self, outer: &Place) -> bool {
        self.0.starts_with(&outer.0)
    }
}

/// The places of a type's values.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Layout {
    /// It holds no container.
    Untracked,
    Tracked(Vec<Place>),
    /// It holds more containers, or holds them deeper, than ownership follows.
    Overflowing,
}

impl Layout {
    pub(crate) fn of(monotypes: &Monotypes, monotype: MonotypeId) -> Layout {
        let mut places = vec![];
        match collect(monotypes, monotype, &mut vec![], &mut places) {
            Err(Overflow) => Layout::Overflowing,
            Ok(()) if places.is_empty() => Layout::Untracked,
            Ok(()) => Layout::Tracked(places),
        }
    }

    pub(crate) fn is_tracked(&self) -> bool {
        !matches!(self, Layout::Untracked)
    }
}

struct Overflow;

fn collect(
    monotypes: &Monotypes,
    monotype: MonotypeId,
    steps: &mut Vec<Step>,
    places: &mut Vec<Place>,
) -> Result<(), Overflow> {
    let push = |places: &mut Vec<Place>, steps: &[Step]| {
        places.push(Place(steps.to_vec()));
        if places.len() > PLACE_LIMIT { Err(Overflow) } else { Ok(()) }
    };
    match monotypes.get(monotype) {
        Monotype::Int
        | Monotype::Number
        | Monotype::Boolean
        | Monotype::Char
        | Monotype::Unit
        | Monotype::Int64
        | Monotype::UInt64
        | Monotype::BigInt
        | Monotype::Regex
        | Monotype::Mutex
        | Monotype::Error
        // A cell of a mutable value changes in place by design, and what a closure, an effect or a
        // lazy value captures is shared where it is captured.
        | Monotype::Reference(_)
        | Monotype::MutableArray(_)
        | Monotype::Function(..)
        | Monotype::Effect(_)
        | Monotype::Lazy(_) => Ok(()),
        Monotype::Record(fields) => {
            if steps.len() == DEPTH_LIMIT {
                return Err(Overflow);
            }
            for field in fields.iter() {
                steps.push(Step::Field(field.label.clone()));
                let collected = collect(monotypes, field.monotype, steps, places);
                steps.pop();
                collected?;
            }
            Ok(())
        }
        Monotype::Data(data) => match monotypes.known_constructors(data) {
            Some(constructors) if constructors.iter().all(|c| c.fields.is_empty()) => Ok(()),
            Some(constructors) if constructors.len() == 1 => {
                if steps.len() == DEPTH_LIMIT {
                    return Err(Overflow);
                }
                for (field, &monotype) in constructors[0].fields.iter().enumerate() {
                    steps.push(Step::Constructor { constructor: 0, field });
                    let collected = collect(monotypes, monotype, steps, places);
                    steps.pop();
                    collected?;
                }
                Ok(())
            }
            _ => push(places, steps),
        },
        Monotype::Nullable(inner) => match Layout::of(monotypes, *inner) {
            Layout::Untracked => Ok(()),
            _ => push(places, steps),
        },
        Monotype::String
        | Monotype::Array(_)
        | Monotype::FixedArray(..)
        | Monotype::Object(_)
        | Monotype::ConsList(_)
        | Monotype::Recursive(_)
        | Monotype::ForeignData(_)
        | Monotype::HashMap(..)
        | Monotype::OrderedMap(..)
        | Monotype::Opaque
        | Monotype::Erased(_) => push(places, steps),
    }
}
