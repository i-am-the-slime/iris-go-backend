//! Foreign imports that only hand their work on: each answers one of its arguments applied to
//! the arguments after a position, or a constant. The gopurs fork of argonaut-codecs declares
//! such hooks, which its own backend fills with typed decoding plans and JavaScript with
//! the identity; here each is that identity, written out as a lambda the simplifier
//! applies away.

/// What a forwarding foreign answers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Forwarding {
    /// The argument at `function` applied to the arguments from `from` on.
    Apply { function: usize, from: usize },
    /// The argument at `function` applied to the empty record.
    ApplyEmptyRecord { function: usize },
    /// An Int, the version of a handshake between a library and its backend.
    Int(i64),
}

const RECORD: &str = "Data.Argonaut.Decode.Internal.Record";
const PARSER: &str = "Data.Argonaut.Decode.Parser";

const fn apply(function: usize, from: usize) -> Forwarding {
    Forwarding::Apply { function, from }
}

const FORWARDING: &[(&str, &str, Forwarding)] = &[
    (RECORD, "recordNilImpl", Forwarding::ApplyEmptyRecord { function: 2 }),
    (RECORD, "recordConsImpl", apply(3, 11)),
    (RECORD, "typedInt", apply(1, 2)),
    (RECORD, "typedJson", apply(1, 2)),
    (RECORD, "typedNumber", apply(1, 2)),
    (RECORD, "typedString", apply(1, 2)),
    (RECORD, "typedBoolean", apply(1, 2)),
    (RECORD, "typedMaybe", apply(2, 3)),
    (RECORD, "typedArray", apply(2, 3)),
    (RECORD, "typedRecord", apply(2, 3)),
    (RECORD, "typedObject", apply(1, 3)),
    (RECORD, "typedFieldId", apply(1, 2)),
    (RECORD, "typedFieldMaybe", apply(1, 2)),
    (RECORD, "fieldStep", apply(1, 2)),
    (RECORD, "decodeFieldFast", apply(0, 1)),
    (RECORD, "borrowObject", apply(0, 1)),
    (RECORD, "getFieldImpl", apply(0, 1)),
    (RECORD, "getFieldOptionalImpl", apply(0, 1)),
    (RECORD, "getFieldOptionalNullableImpl", apply(0, 1)),
    (RECORD, "schemaDecoderABI1", Forwarding::Int(1)),
    (PARSER, "textDecoderABI1", Forwarding::Int(1)),
    (PARSER, "streamDecoderABI1", Forwarding::Int(1)),
    (PARSER, "streamDecoderABI2", Forwarding::Int(1)),
];

pub fn forwarding(module_name: &str, name: &str) -> Option<Forwarding> {
    FORWARDING
        .iter()
        .find(|(module, item, _)| *module == module_name && *item == name)
        .map(|&(_, _, forwarding)| forwarding)
}
