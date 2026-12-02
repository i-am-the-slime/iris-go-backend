//! Ownership: which values a function may change in place because nothing else sees them.
//!
//! Every value of PureScript is persistent, and the Go program keeps it so wherever a change
//! could be seen. A function that holds the only reference to an array, a map or a string may
//! change it in place instead of copying it, and the backend decides where that is so in a few
//! places: Go maps for `Data.Map`, owned writes into arrays, objects and hash maps, reused cells,
//! thawed arrays and recycled buffers. [`Writes::Persistent`] turns every one of those decisions
//! off, so that a program compiled with `IRIS_GO_PERSISTENT=1`, or `IRIS_GO_DISABLE=@in-place` as
//! [`crate::passes`] says, must print what it prints otherwise: a differential oracle for them.

/// Whether the backend changes values in place where it proves nothing else sees them.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Writes {
    InPlace,
    Persistent,
}

impl Writes {
    pub(crate) fn in_place(self) -> bool {
        self == Writes::InPlace
    }
}

mod owned;
mod places;
mod summaries;
mod takes;
#[cfg(test)]
mod tests;

pub(crate) use owned::{Ownership, Purchase};
pub(crate) use places::{Layout, Step};
pub(crate) use summaries::{Summaries, borrows_every_argument};
