//! Ownership: which values a function may change in place because nothing else sees them.
//!
//! Every value of PureScript is persistent, and the Go program keeps it so wherever a change
//! could be seen. A function that holds the only reference to an array, a map or a string may
//! change it in place instead of copying it, and the backend decides where that is so in a few
//! places: Go maps for `Data.Map`, owned writes into arrays, objects and hash maps, reused cells,
//! thawed arrays and recycled buffers. [`Writes::Persistent`] turns every one of those decisions
//! off, so that a program compiled with `IRIS_GO_PERSISTENT=1` must print what it prints
//! otherwise: a differential oracle for them.

/// Whether the backend changes values in place where it proves nothing else sees them.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Writes {
    InPlace,
    Persistent,
}

impl Writes {
    /// `IRIS_GO_PERSISTENT=1` keeps every value persistent.
    pub(crate) fn from_environment() -> Writes {
        match std::env::var_os("IRIS_GO_PERSISTENT") {
            Some(value) if value == "1" => Writes::Persistent,
            _ => Writes::InPlace,
        }
    }

    pub(crate) fn in_place(self) -> bool {
        self == Writes::InPlace
    }
}

mod owned;
mod places;
mod summaries;
#[cfg(test)]
mod tests;

pub(crate) use owned::{Ownership, Purchase};
pub(crate) use places::{Layout, Step};
pub(crate) use summaries::{Summaries, borrows_every_argument};
