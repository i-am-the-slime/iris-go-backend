use crate::syntax::GoPackage;
use std::sync::OnceLock;

use super::{
    Boundary, CONS_LIST_ACCUMULATOR, Comparison, Constructed, DebugForeign, Foreign, GoFunction,
    INSTANTIATE, Iteration, MaybeDestructor, Operator, PLAIN, RECORD, RESULT_PARAMETER,
    RecordOperation, Signature, Spelled, UNIT_VALUES, Utility, found, ignoring, maybe_of_maybes,
    maybe_search, maybe_witnessed,
};

const fn call(package: GoPackage, name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    let function = GoFunction { package, name };
    Foreign::Call { function, arity, boundary }
}

const fn prim(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::Prim, name, arity, PLAIN)
}

const fn prim_with(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Prim, name, arity, boundary)
}

const fn regex(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Regex, name, arity, boundary)
}

const fn array(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::Array, name, arity, PLAIN)
}

const fn array_with(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Array, name, arity, boundary)
}

const fn iteration(
    package: GoPackage,
    name: &'static str,
    arity: usize,
    iteration: Iteration,
) -> Foreign {
    call(package, name, arity, Boundary { iteration: Some(iteration), ..PLAIN })
}

const fn uncurried(foreign: Foreign, callbacks: &'static [(usize, usize)]) -> Foreign {
    match foreign {
        Foreign::Call { function, arity, boundary } => Foreign::Call {
            function,
            arity,
            boundary: Boundary { uncurried: callbacks, ..boundary },
        },
        Foreign::Perform { function, arity, boundary } => Foreign::Perform {
            function,
            arity,
            boundary: Boundary { uncurried: callbacks, ..boundary },
        },
        foreign => foreign,
    }
}

const fn direct(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::Direct, name, arity, PLAIN)
}

const fn direct_with(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Direct, name, arity, boundary)
}

const fn js_bigint(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::JsBigInt, name, arity, PLAIN)
}

const fn js_bigint_with(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::JsBigInt, name, arity, boundary)
}

const fn js_bigint_constant(name: &'static str) -> Foreign {
    Foreign::Constant(GoFunction { package: GoPackage::JsBigInt, name })
}

pub const SEQUENCE_ARRAY: Foreign = perform("SequenceArray", 1);

const fn perform(name: &'static str, arity: usize) -> Foreign {
    let function = GoFunction { package: GoPackage::Direct, name };
    Foreign::Perform { function, arity, boundary: PLAIN }
}

const fn perform_in(
    package: GoPackage,
    name: &'static str,
    arity: usize,
    boundary: Boundary,
) -> Foreign {
    let function = GoFunction { package, name };
    Foreign::Perform { function, arity, boundary }
}

const fn perform_with(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    let function = GoFunction { package: GoPackage::Direct, name };
    Foreign::Perform { function, arity, boundary }
}

const fn object(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Object, name, arity, boundary)
}

const fn exception(name: &'static str, arity: usize, boundary: Boundary) -> Foreign {
    call(GoPackage::Exception, name, arity, boundary)
}

const fn foreign_value(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::ForeignValue, name, arity, PLAIN)
}

/// js-date's `jsdate` and `jsdateLocal` take a record of a date's components, which the Go
/// helper takes as its fields in label order: day, hour, millisecond, minute, month, second, year.
const DATE_COMPONENTS: Boundary = Boundary { record_arguments: &[0], ..PLAIN };

const fn uint(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::UInt, name, arity, PLAIN)
}

/// A js-uri foreign, `Fn3 (String -> Maybe String) (String -> Maybe String) String (Maybe String)`,
/// which JSURI calls with `const Nothing` and `Just`: the Go helper answers the result and whether
/// JavaScript returns one rather than throwing a URIError.
const fn js_uri(name: &'static str) -> Foreign {
    call(GoPackage::JsUri, name, 3, found(1, 0))
}

const fn argonaut(name: &'static str, arity: usize) -> Foreign {
    call(GoPackage::Argonaut, name, arity, PLAIN)
}

/// An `Effect.AVar` foreign, which receives the constructors it uses in place
/// of its `FFIUtil` record, the first argument.
const fn avar(name: &'static str, arity: usize, constructors: &'static [Constructed]) -> Foreign {
    let utility = Some(Utility { position: 0, constructors });
    perform_in(GoPackage::AVar, name, arity, Boundary { utility, ..ignoring(&[0]) })
}

const AVAR_PUT_CALLBACK: &[Constructed] =
    &[Constructed::CallbackParameter(3, "Left"), Constructed::CallbackParameter(3, "Right")];

const AVAR_CALLBACK: &[Constructed] =
    &[Constructed::CallbackParameter(2, "Left"), Constructed::CallbackParameter(2, "Right")];

const AVAR_MAYBE: &[Constructed] = &[Constructed::Result("Just"), Constructed::Result("Nothing")];

const fn constant(name: &'static str) -> Foreign {
    Foreign::Constant(GoFunction { package: GoPackage::Prim, name })
}

const fn compare(comparison: Comparison) -> Foreign {
    Foreign::Operator(Operator::Compare(comparison))
}

pub const ARRAY_FOLD: Foreign =
    uncurried(iteration(GoPackage::Array, "Foldl", 3, Iteration::FoldLeft), &[(0, 2)]);

pub const ARRAY_ANY: Foreign = iteration(GoPackage::Array, "Any", 2, Iteration::Any);

pub const ARRAY_ALL: Foreign = iteration(GoPackage::Direct, "All", 2, Iteration::All);

pub const EFFECT_FOLD: Foreign = direct_with(
    "FoldlEffect",
    3,
    Boundary { uncurried: &[(0, 2)], uncurried_perform: true, ..PLAIN },
);

pub fn array_fold() -> &'static Foreign {
    static FOLD: OnceLock<Foreign> = OnceLock::new();
    static SIGNATURE: OnceLock<Signature> = OnceLock::new();
    FOLD.get_or_init(|| {
        with_signature(ARRAY_FOLD, SIGNATURE.get_or_init(|| fold_signature(Spelled::Opaque)))
    })
}

pub const ARRAY_FOLD_RIGHT: Foreign =
    uncurried(iteration(GoPackage::Array, "Foldr", 3, Iteration::FoldRight), &[(0, 2)]);

pub fn array_fold_right() -> &'static Foreign {
    static FOLD: OnceLock<Foreign> = OnceLock::new();
    static SIGNATURE: OnceLock<Signature> = OnceLock::new();
    FOLD.get_or_init(|| {
        with_signature(ARRAY_FOLD_RIGHT, SIGNATURE.get_or_init(|| fold_signature(Spelled::Opaque)))
    })
}

pub fn effect_fold() -> &'static Foreign {
    static FOLD: OnceLock<Foreign> = OnceLock::new();
    static SIGNATURE: OnceLock<Signature> = OnceLock::new();
    let effect = || Spelled::Effect(Box::new(Spelled::Opaque));
    FOLD.get_or_init(|| {
        with_signature(EFFECT_FOLD, SIGNATURE.get_or_init(|| fold_signature(effect())))
    })
}

fn fold_signature(result: Spelled) -> Signature {
    let element = Box::new(Spelled::Function(Box::new(Spelled::Opaque), Box::new(result.clone())));
    let step = Spelled::Function(Box::new(Spelled::Opaque), element);
    let array = Spelled::Array(Box::new(Spelled::Opaque));
    Signature { parameters: vec![step, Spelled::Opaque, array], result }
}

fn with_signature(foreign: Foreign, signature: &'static Signature) -> Foreign {
    match foreign {
        Foreign::Call { function, arity, boundary } => Foreign::Call {
            function,
            arity,
            boundary: Boundary { signature: Some(signature), ..boundary },
        },
        foreign => foreign,
    }
}

pub const OBJECT_KEYS: Foreign = object("Keys", 1, PLAIN);

pub const OBJECT_INDEX: Foreign = object("UnsafeIndex", 2, PLAIN);

pub const OBJECT_FROM_ENTRIES: Foreign = object("FromEntries", 2, PLAIN);

pub const OBJECT_INSERT: Foreign = object("Insert", 3, PLAIN);

pub const OBJECT_DELETE: Foreign = object("Remove", 2, PLAIN);

pub const OBJECT_LOOKUP: Foreign = object("Lookup", 4, found(1, 0));
pub const CASE_JSON: Foreign = argonaut("CaseJson", 7);

pub const OBJECT_SIZE: Foreign = object("Size", 1, PLAIN);

pub const OBJECT_MAP: Foreign = object("FmapObject", 2, PLAIN);

pub const OBJECT_MAP_WITH_KEY: Foreign = uncurried(object("MapWithKey", 2, PLAIN), &[(1, 2)]);

pub const OBJECT_FILTER: Foreign = object("Filter", 2, PLAIN);

pub const OBJECT_FILTER_WITH_KEY: Foreign = uncurried(object("FilterWithKey", 2, PLAIN), &[(0, 2)]);

pub const ARRAY_SLICE: Foreign = array_with("Slice", 3, PLAIN);

pub const ARRAY_SORT_BY: Foreign = uncurried(direct("SortBy", 3), &[(0, 2)]);

pub const ARRAY_SCANL: Foreign = uncurried(array("Scanl", 3), &[(0, 2)]);

pub const ARRAY_REPLICATE: Foreign = array_with("Replicate", 2, PLAIN);

pub const FOREIGN_RECORD: Foreign = direct("ForeignRecord", 2);

pub const FROM_CHAR_ARRAY: Foreign = prim("CharArrayToString", 1);

pub const TO_CHAR_ARRAY: Foreign = prim("StringToCharArray", 1);

pub const WELL_FORMED_STRING: Foreign = prim("WellFormedString", 1);

pub const INT_DIVIDE: Foreign = prim_with("IntDiv", 2, PLAIN);

pub const INT_MODULO: Foreign = prim_with("IntMod", 2, PLAIN);

pub const SHOW_NUMBER: Foreign = prim("ShowNumber", 1);

pub const STRING_TO_UPPER: Foreign = prim("StringToUpper", 1);

pub const STRING_TO_LOWER: Foreign = prim("StringToLower", 1);

pub const STRING_TRIM: Foreign = prim("StringTrim", 1);

pub const STRING_JOIN_WITH: Foreign = prim("StringJoinWith", 2);

pub const STRING_REPLACE_ALL: Foreign = prim("StringReplaceAll", 3);

pub const CODE_UNIT_CONTAINS: Foreign = prim("CodeUnitContains", 2);

pub const ARRAY_APPEND: Foreign = array("Append", 2);

pub const ARRAY_INSERT_AT: Foreign = array_with("InsertAt", 5, found(0, 1));

pub const ARRAY_DELETE_AT: Foreign = direct_with("DeleteAt", 4, found(0, 1));

pub const ARRAY_CONCAT: Foreign = array("Concat", 1);

pub const ARRAY_REVERSE: Foreign = array("Reverse", 1);

pub const ARRAY_FILTER: Foreign = iteration(GoPackage::Array, "Filter", 2, Iteration::Filter);

pub const ARRAY_MAP: Foreign = iteration(GoPackage::Array, "Map", 2, Iteration::Map);

pub const ARRAY_THAW: Foreign = perform_in(GoPackage::Array, "Thaw", 1, PLAIN);

pub const ARRAY_THAW_OWNED: Foreign = perform_in(GoPackage::Array, "ThawOwned", 1, PLAIN);

pub const ARRAY_UNSAFE_THAW: Foreign = perform_in(GoPackage::Array, "UnsafeThaw", 1, PLAIN);

pub const ARRAY_UNZIP: Foreign = array("Unzip", 1);

pub const ARRAY_APPLY: Foreign = array("Apply", 2);

pub const ARRAY_UNCONS: Foreign = uncurried(direct("Uncons", 3), &[(1, 2)]);

pub const ARRAY_TAIL: Foreign = array("Tail", 1);

pub const ARRAY_FROM_LIST: Foreign = array("FromList", 1);

pub const ARRAY_MAP_WITH_INDEX: Foreign =
    uncurried(iteration(GoPackage::Direct, "MapWithIndex", 2, Iteration::MapWithIndex), &[(0, 2)]);
/// Data.Array.ST.Partial's peek, read without a bounds test.
pub const MUTABLE_PEEK_UNSAFE: Foreign = perform_in(GoPackage::Array, "PeekUnsafe", 2, PLAIN);
/// Whether an index is within a mutable array: the bounds test of Data.Array.ST's peek, which
/// the simplifier makes explicit (simplify/choice.rs) and the emitter writes in place.
pub const MUTABLE_WITHIN: Foreign = perform_in(GoPackage::Array, "Within", 2, PLAIN);
pub const TRAVERSE_BALANCED: Foreign = direct_with(
    "TraverseBalanced",
    7,
    Boundary { uncurried: &[(2, 1), (3, 2), (4, 3), (5, 1), (6, 2)], lazy: &[1], ..PLAIN },
);

pub const TRAVERSAL_FOLD: Foreign =
    direct_with("TraversalFold", 4, Boundary { uncurried: &[(0, 2)], ..PLAIN });

pub const APPENDER: Foreign = perform_in(GoPackage::Direct, "Appender", 0, INSTANTIATE);

/// purescript-debug's prints, which the simplifier performs where a Debug foreign is evaluated
/// (simplify/debug.rs). Trace and Spy take the value in Foreign's representation.
pub const DEBUG_TRACE: Foreign =
    perform_in(GoPackage::Debug, "Trace", 1, Boundary { foreign_arguments: &[0], ..PLAIN });
pub const DEBUG_SPY: Foreign =
    perform_in(GoPackage::Debug, "Spy", 2, Boundary { foreign_arguments: &[1], ..PLAIN });
pub const DEBUG_NOW: Foreign = perform_in(GoPackage::Debug, "Now", 0, PLAIN);
pub const DEBUG_TOOK: Foreign = perform_in(GoPackage::Debug, "Took", 2, PLAIN);

pub(super) const FOREIGN_IMPORTS: &[(&str, &str, Foreign)] = &[
    ("Data.Semiring", "intAdd", Foreign::Operator(Operator::IntAdd)),
    ("Data.Semiring", "intMul", Foreign::Operator(Operator::IntMultiply)),
    ("Data.Semiring", "numAdd", Foreign::Operator(Operator::NumberAdd)),
    ("Data.Semiring", "numMul", Foreign::Operator(Operator::NumberMultiply)),
    ("Data.Ring", "intSub", Foreign::Operator(Operator::IntSubtract)),
    ("Data.Ring", "numSub", Foreign::Operator(Operator::NumberSubtract)),
    ("Data.EuclideanRing", "intDiv", INT_DIVIDE),
    ("Data.EuclideanRing", "intMod", INT_MODULO),
    ("Data.EuclideanRing", "numDiv", Foreign::Operator(Operator::NumberDivide)),
    ("Data.EuclideanRing", "intDegree", prim_with("IntDegree", 1, PLAIN)),
    ("Data.Eq", "eqBooleanImpl", compare(Comparison::Equal)),
    ("Data.Eq", "eqIntImpl", compare(Comparison::Equal)),
    ("Data.Eq", "eqNumberImpl", compare(Comparison::Equal)),
    ("Data.Eq", "eqCharImpl", compare(Comparison::Equal)),
    ("Data.Eq", "eqStringImpl", compare(Comparison::Equal)),
    ("Data.Eq", "eqArrayImpl", uncurried(array("Eq", 3), &[(0, 2)])),
    ("Data.Ord", "ordBooleanImpl", prim("OrdBoolean", 5)),
    ("Data.Ord", "ordIntImpl", Foreign::Ordering),
    ("Data.Ord", "ordNumberImpl", Foreign::Ordering),
    ("Data.Ord", "ordStringImpl", Foreign::Ordering),
    ("Data.Ord", "ordCharImpl", Foreign::Ordering),
    ("Data.Ord", "ordArrayImpl", uncurried(direct("CompareArray", 3), &[(0, 2)])),
    ("Data.Show", "intercalate", STRING_JOIN_WITH),
    ("Data.Show.Generic", "intercalate", STRING_JOIN_WITH),
    ("Control.Apply", "arrayApply", ARRAY_APPLY),
    ("Record.Unsafe", "unsafeGet", Foreign::RecordGet),
    // Whether a record has a field of a label; `Data.Variant` asks it before
    // reading a handler with `unsafeGet`.
    ("Record.Unsafe", "unsafeHas", Foreign::RecordHas),
    ("Record.Unsafe", "unsafeSet", Foreign::Record(RecordOperation::Insert)),
    ("Record.Unsafe", "unsafeDelete", Foreign::Record(RecordOperation::Delete)),
    ("Record.Unsafe.Union", "unsafeUnionFn", Foreign::Record(RecordOperation::Union)),
    ("Record.Studio.Shrink", "shrinkImpl", Foreign::Record(RecordOperation::Shrink)),
    ("Record.Studio.SingletonRecord", "unsafeGetFirstField", Foreign::RecordOnlyField),
    ("Debug", "_trace", Foreign::Debug(DebugForeign::Trace)),
    ("Debug", "_spy", Foreign::Debug(DebugForeign::Spy)),
    ("Debug", "_traceTime", Foreign::Debug(DebugForeign::TraceTime)),
    ("Debug", "_debugger", Foreign::Debug(DebugForeign::Debugger)),
    ("Record.Builder", "copyRecord", Foreign::Identity),
    ("Record.Builder", "unsafeInsert", Foreign::Record(RecordOperation::Insert)),
    ("Record.Builder", "unsafeModify", Foreign::Record(RecordOperation::Modify)),
    ("Record.Builder", "unsafeDelete", Foreign::Record(RecordOperation::Delete)),
    ("Record.Builder", "unsafeRename", Foreign::Record(RecordOperation::Rename)),
    ("Data.HeytingAlgebra", "boolConj", Foreign::Operator(Operator::BooleanAnd)),
    ("Data.HeytingAlgebra", "boolDisj", Foreign::Operator(Operator::BooleanOr)),
    ("Data.HeytingAlgebra", "boolNot", Foreign::Operator(Operator::BooleanNot)),
    ("Data.Semigroup", "concatString", Foreign::Operator(Operator::StringAppend)),
    ("Data.Semigroup", "concatArray", ARRAY_APPEND),
    ("Data.Show", "showIntImpl", prim_with("ShowInt", 1, PLAIN)),
    ("Data.Show", "showNumberImpl", SHOW_NUMBER),
    ("Data.Show", "showCharImpl", prim("ShowChar", 1)),
    ("Data.Show", "showStringImpl", prim("ShowString", 1)),
    ("Data.Show", "showArrayImpl", prim("ShowArray", 2)),
    ("Data.Unit", "unit", Foreign::Unit),
    ("Literals.Undefined", "_undefined", Foreign::Unit),
    // undefined-is-not-a-problem's `undefined :: forall a. Opt a`: JavaScript's undefined, which `Opt`,
    // a type without a Go representation, holds as a Foreign does.
    (
        "Data.Undefined.NoProblem",
        "undefined",
        Foreign::Constant(GoFunction { package: GoPackage::ForeignValue, name: "Undefined" }),
    ),
    ("Data.Functor", "arrayMap", ARRAY_MAP),
    ("Data.Bounded", "topInt", constant("TopInt")),
    ("Data.Bounded", "bottomInt", constant("BottomInt")),
    ("Data.Bounded", "topNumber", constant("TopNumber")),
    ("Data.Bounded", "bottomNumber", constant("BottomNumber")),
    ("Data.Bounded", "topChar", constant("TopChar")),
    ("Data.Bounded", "bottomChar", constant("BottomChar")),
    ("Data.Foldable", "foldrArray", ARRAY_FOLD_RIGHT),
    ("Data.Foldable", "foldlArray", ARRAY_FOLD),
    ("Data.Array", "length", Foreign::Operator(Operator::ArrayLength)),
    ("Data.Array", "reverse", ARRAY_REVERSE),
    ("Data.Array", "concat", ARRAY_CONCAT),
    ("Data.Array", "indexImpl", Foreign::MaybeIndex),
    ("Data.Array", "unsafeIndexImpl", Foreign::Operator(Operator::ArrayIndex)),
    ("Data.Array", "filterImpl", ARRAY_FILTER),
    ("Data.Array", "sliceImpl", array_with("Slice", 3, PLAIN)),
    ("Data.Array", "rangeImpl", Foreign::Range),
    ("Data.Array", "replicateImpl", ARRAY_REPLICATE),
    (
        "Data.Array",
        "zipWithImpl",
        uncurried(iteration(GoPackage::Array, "ZipWith", 3, Iteration::ZipWith), &[(0, 2)]),
    ),
    ("Data.Array", "anyImpl", ARRAY_ANY),
    ("Data.Array", "partitionImpl", direct_with("Partition", 2, RECORD)),
    ("Data.Array", "fromFoldableImpl", direct_with("FromFoldable", 2, CONS_LIST_ACCUMULATOR)),
    ("Data.Array", "allImpl", ARRAY_ALL),
    ("Data.Array", "scanlImpl", ARRAY_SCANL),
    ("Data.Array", "scanrImpl", uncurried(array("Scanr", 3), &[(0, 2)])),
    ("Data.Array", "unconsImpl", ARRAY_UNCONS),
    ("Data.Array", "sortByImpl", ARRAY_SORT_BY),
    ("Data.Array", "findMapImpl", direct_with("FindMap", 4, maybe_search(0, 1))),
    ("Data.Array.Parallel", "parallelMap", array("ParallelMap", 2)),
    (
        "Data.Array",
        "findIndexImpl",
        array_with(
            "FindIndex",
            4,
            Boundary { iteration: Some(Iteration::FindIndex), ..found(0, 1) },
        ),
    ),
    (
        "Data.Array",
        "findLastIndexImpl",
        array_with(
            "FindLastIndex",
            4,
            Boundary { iteration: Some(Iteration::FindLastIndex), ..found(0, 1) },
        ),
    ),
    ("Data.Array", "_insertAt", ARRAY_INSERT_AT),
    ("Data.Array", "_deleteAt", ARRAY_DELETE_AT),
    ("Data.Array", "_updateAt", Foreign::UpdateAt),
    ("Data.FastVect.FastVect", "indexImpl", Foreign::FixedArrayIndex),
    ("Data.FastVect.FastVect", "modifyImpl", Foreign::FixedArrayModify),
    ("Data.Array.NonEmpty.Internal", "foldr1Impl", uncurried(array("Foldr1", 2), &[(0, 2)])),
    ("Data.Array.NonEmpty.Internal", "foldl1Impl", uncurried(array("Foldl1", 2), &[(0, 2)])),
    ("Data.Array.ST", "new", Foreign::MutableArrayNew),
    ("Data.Array.ST", "unsafeFreezeImpl", perform_in(GoPackage::Array, "UnsafeFreeze", 1, PLAIN)),
    ("Data.Array.ST", "unsafeThawImpl", ARRAY_UNSAFE_THAW),
    ("Data.Array.ST", "thawImpl", ARRAY_THAW),
    ("Data.Array.ST", "freezeImpl", perform_in(GoPackage::Array, "Freeze", 1, PLAIN)),
    ("Data.Array.ST", "cloneImpl", perform_in(GoPackage::Array, "Clone", 1, PLAIN)),
    ("Data.Array.ST", "peekImpl", perform_in(GoPackage::Array, "Peek", 4, found(0, 1))),
    ("Data.Array.ST", "pokeImpl", perform_in(GoPackage::Array, "Poke", 3, PLAIN)),
    ("Data.Array.ST", "lengthImpl", perform_in(GoPackage::Array, "Length", 1, PLAIN)),
    ("Data.Array.ST", "popImpl", perform_in(GoPackage::Array, "Pop", 3, found(0, 1))),
    ("Data.Array.ST", "shiftImpl", perform_in(GoPackage::Array, "Shift", 3, found(0, 1))),
    ("Data.Array.ST", "pushImpl", perform_in(GoPackage::Array, "Push", 2, PLAIN)),
    ("Data.Array.ST", "pushAllImpl", perform_in(GoPackage::Array, "PushAll", 2, PLAIN)),
    ("Data.Array.ST", "unshiftAllImpl", perform_in(GoPackage::Array, "UnshiftAll", 2, PLAIN)),
    ("Data.Array.ST", "spliceImpl", perform_in(GoPackage::Array, "Splice", 4, PLAIN)),
    ("Data.Array.ST", "sortByImpl", uncurried(perform("SortByMutable", 3), &[(0, 2)])),
    ("Data.Array.ST", "toAssocArrayImpl", Foreign::AssocArray),
    ("Data.Array.ST.Partial", "peekImpl", MUTABLE_PEEK_UNSAFE),
    ("Data.Array.ST.Partial", "pokeImpl", perform_in(GoPackage::Array, "PokeUnsafe", 3, PLAIN)),
    ("Effect.Exception", "showErrorImpl", exception("ShowErrorImpl", 1, PLAIN)),
    ("Effect.Exception", "error", exception("NewError", 1, PLAIN)),
    ("Effect.Exception", "errorWithCause", exception("ErrorWithCause", 2, PLAIN)),
    ("Effect.Exception", "errorWithName", exception("ErrorWithName", 2, PLAIN)),
    ("Effect.Exception", "message", exception("Message", 1, PLAIN)),
    ("Effect.Exception", "name", exception("Name", 1, PLAIN)),
    ("Effect.Exception", "stackImpl", exception("StackImpl", 3, found(0, 1))),
    ("Effect.Exception", "throwException", Foreign::Throw),
    ("Effect.Exception", "catchException", perform_with("CatchException", 2, UNIT_VALUES)),
    ("Effect.Aff", "_pure", Foreign::EffectPure),
    ("Effect.Aff", "_bind", Foreign::EffectBind),
    ("Effect.Aff", "_map", Foreign::EffectMap),
    ("Effect.Aff", "_liftEffect", Foreign::Identity),
    ("Effect.Aff", "_throwError", Foreign::Throw),
    ("Effect.Aff", "_catchError", perform_with("CatchError", 2, UNIT_VALUES)),
    ("Effect.Aff", "_delay", perform_in(GoPackage::Aff, "DelayDirect", 2, ignoring(&[0]))),
    ("Effect.Aff", "_parAffMap", Foreign::EffectMap),
    ("Effect.Aff", "_parAffApply", perform_in(GoPackage::Aff, "ParApplyDirect", 2, UNIT_VALUES)),
    ("Effect.Aff", "_parAffAlt", perform_in(GoPackage::Aff, "ParAltDirect", 2, UNIT_VALUES)),
    ("Effect.Aff", "_sequential", Foreign::Identity),
    (
        "Effect.Aff",
        "generalBracket",
        perform_in(
            GoPackage::Aff,
            "GeneralBracketDirect",
            3,
            Boundary { record_arguments: &[1], ..UNIT_VALUES },
        ),
    ),
    ("Effect.Aff", "makeAff", Foreign::MakeAff),
    ("Effect.Aff", "_fork", Foreign::ForkFiber),
    ("Effect.Aff", "_makeFiber", Foreign::NewFiber),
    ("Effect.Aff", "_makeSupervisedFiber", Foreign::NewSupervisedFiber),
    ("Effect.Aff", "_killAll", perform_in(GoPackage::Aff, "KillAllDirect", 3, PLAIN)),
    ("Promise.Internal", "resolve", call(GoPackage::Promise, "Resolve", 1, PLAIN)),
    ("Promise.Internal", "reject", call(GoPackage::Promise, "Reject", 1, PLAIN)),
    ("Promise.Internal", "then_", perform_in(GoPackage::Promise, "Then", 2, PLAIN)),
    ("Promise.Internal", "thenOrCatch", perform_in(GoPackage::Promise, "ThenOrCatch", 3, PLAIN)),
    ("Promise.Internal", "catch", perform_in(GoPackage::Promise, "Catch", 2, PLAIN)),
    ("Promise.Internal", "all", perform_in(GoPackage::Promise, "All", 1, PLAIN)),
    ("Promise.Internal", "race", perform_in(GoPackage::Promise, "Race", 1, PLAIN)),
    ("Promise.Rejection", "fromError", call(GoPackage::Promise, "FromError", 1, PLAIN)),
    ("Promise.Rejection", "_toError", call(GoPackage::Promise, "ToError", 3, found(0, 1))),
    ("Foreign", "typeOf", foreign_value("TypeOf", 1)),
    ("Foreign", "tagOf", foreign_value("TagOf", 1)),
    ("Foreign", "isNull", foreign_value("IsNull", 1)),
    ("Foreign", "isUndefined", foreign_value("IsUndefined", 1)),
    ("Foreign", "isArray", foreign_value("IsArray", 1)),
    (
        "Foreign.Index",
        "unsafeReadPropImpl",
        call(GoPackage::ForeignValue, "UnsafeReadPropImpl", 4, Boundary { lazy: &[0], ..PLAIN }),
    ),
    ("Foreign.Index", "unsafeHasOwnProperty", foreign_value("UnsafeHasOwnProperty", 2)),
    ("Foreign.Index", "unsafeHasProperty", foreign_value("UnsafeHasProperty", 2)),
    (
        "Untagged.TypeCheck",
        "isInt",
        call(GoPackage::ForeignValue, "IsInt", 1, Boundary { foreign_arguments: &[0], ..PLAIN }),
    ),
    ("Untagged.TypeCheck", "getProperty", foreign_value("GetProperty", 2)),
    (
        "Yoga.JSON",
        "_undefined",
        Foreign::Constant(GoFunction { package: GoPackage::ForeignValue, name: "Undefined" }),
    ),
    (
        "Yoga.JSON",
        "_unsafeStringify",
        call(
            GoPackage::ForeignValue,
            "UnsafeStringify",
            1,
            Boundary { foreign_arguments: &[0], ..PLAIN },
        ),
    ),
    (
        "Yoga.JSON",
        "_unsafePrettyStringify",
        call(
            GoPackage::ForeignValue,
            "UnsafePrettyStringify",
            2,
            Boundary { foreign_arguments: &[1], ..PLAIN },
        ),
    ),
    ("Yoga.JSON", "_parseJSON", perform_in(GoPackage::ForeignValue, "ParseJSON", 1, PLAIN)),
    ("Data.Argonaut.Core", "fromBoolean", argonaut("FromBoolean", 1)),
    ("Data.Argonaut.Core", "fromNumber", argonaut("FromNumber", 1)),
    ("Data.Argonaut.Core", "fromString", argonaut("FromString", 1)),
    ("Data.Argonaut.Core", "fromArray", argonaut("FromArray", 1)),
    ("Data.Argonaut.Core", "fromObject", argonaut("FromObject", 1)),
    (
        "Data.Argonaut.Core",
        "jsonNull",
        Foreign::Constant(GoFunction { package: GoPackage::Argonaut, name: "JsonNull" }),
    ),
    ("Data.Argonaut.Core", "stringify", argonaut("Stringify", 1)),
    (
        "Data.Argonaut.Core",
        "stringifyWithIndent",
        call(GoPackage::Argonaut, "StringifyWithIndent", 2, PLAIN),
    ),
    ("Data.Argonaut.Core", "_caseJson", CASE_JSON),
    ("Data.Argonaut.Core", "_compare", argonaut("Compare", 5)),
    ("Data.Argonaut.Parser", "_jsonParser", argonaut("JsonParser", 3)),
    ("Effect.AVar", "empty", perform_in(GoPackage::AVar, "Empty", 0, INSTANTIATE)),
    ("Effect.AVar", "_newVar", perform_in(GoPackage::AVar, "NewVar", 1, PLAIN)),
    ("Effect.AVar", "_killVar", avar("KillVar", 3, &[])),
    ("Effect.AVar", "_putVar", avar("PutVar", 4, AVAR_PUT_CALLBACK)),
    ("Effect.AVar", "_tryPutVar", avar("TryPutVar", 3, &[])),
    ("Effect.AVar", "_takeVar", avar("TakeVar", 3, AVAR_CALLBACK)),
    ("Effect.AVar", "_tryTakeVar", avar("TryTakeVar", 2, AVAR_MAYBE)),
    ("Effect.AVar", "_readVar", avar("ReadVar", 3, AVAR_CALLBACK)),
    ("Effect.AVar", "_tryReadVar", avar("TryReadVar", 2, AVAR_MAYBE)),
    (
        "Effect.AVar",
        "_status",
        avar(
            "Status",
            2,
            &[
                Constructed::Result("Killed"),
                Constructed::Result("Filled"),
                Constructed::Result("Empty"),
            ],
        ),
    ),
    ("Yoga.Om.Error", "newParallelError", call(GoPackage::YogaOm, "NewParallelError", 1, PLAIN)),
    (
        "Yoga.Om.Error",
        "getParallelError",
        call(GoPackage::YogaOm, "GetParallelError", 1, RESULT_PARAMETER),
    ),
    (
        "Yoga.Om.Error",
        "toParallelErrorImpl",
        call(GoPackage::YogaOm, "ToParallelErrorImpl", 3, found(0, 1)),
    ),
    ("Data.Nullable", "null", call(GoPackage::Nullable, "Null", 0, INSTANTIATE)),
    ("Data.Nullable", "notNull", call(GoPackage::Nullable, "NotNull", 1, PLAIN)),
    ("Data.Nullable", "nullable", call(GoPackage::Nullable, "Nullable", 3, PLAIN)),
    ("Foreign.Object", "empty", object("Empty", 0, INSTANTIATE)),
    ("Foreign.Object", "_copyST", perform_in(GoPackage::Object, "CopyST", 1, PLAIN)),
    ("Foreign.Object", "runST", Foreign::RunEffect),
    ("Foreign.Object", "_fmapObject", OBJECT_MAP),
    ("Foreign.Object", "_mapWithKey", OBJECT_MAP_WITH_KEY),
    ("Foreign.Object", "_foldM", Foreign::ObjectFoldM),
    (
        "Foreign.Object",
        "_foldSCObject",
        direct_with(
            "FoldSCObject",
            4,
            Boundary {
                ignored: &[3],
                maybe_destructor: Some(MaybeDestructor { position: 3, witness: 2 }),
                uncurried: &[(2, 3)],
                ..PLAIN
            },
        ),
    ),
    ("Foreign.Object", "all", uncurried(object("All", 2, PLAIN), &[(0, 2)])),
    ("Foreign.Object", "size", OBJECT_SIZE),
    ("Foreign.Object", "_lookup", OBJECT_LOOKUP),
    ("Foreign.Object", "_lookupST", perform_in(GoPackage::Object, "LookupST", 4, found(1, 0))),
    ("Foreign.Object", "toArrayWithKey", uncurried(object("ToArrayWithKey", 2, PLAIN), &[(0, 2)])),
    ("Foreign.Object", "keys", object("Keys", 1, PLAIN)),
    ("Foreign.Object.Unsafe", "unsafeIndex", OBJECT_INDEX),
    ("Foreign.Keys", "unsafeKeys", foreign_value("Keys", 1)),
    ("Control.Extend", "arrayExtend", array("Extend", 2)),
    ("Effect.Random", "random", perform_in(GoPackage::Random, "Random", 0, PLAIN)),
    ("Effect.Ref", "newWithSelf", Foreign::ReferenceNewWithSelf),
    ("Foreign.Object.ST", "new", perform_in(GoPackage::Object, "New", 0, INSTANTIATE)),
    ("Foreign.Object.ST", "peekImpl", perform_in(GoPackage::Object, "PeekImpl", 4, found(0, 1))),
    ("Foreign.Object.ST", "poke", perform_in(GoPackage::Object, "Poke", 3, PLAIN)),
    ("Foreign.Object.ST", "delete", perform_in(GoPackage::Object, "Delete", 2, PLAIN)),
    (
        "Foreign.Object.ST.Unsafe",
        "unsafeFreeze",
        perform_in(GoPackage::Object, "UnsafeFreeze", 1, PLAIN),
    ),
    ("Data.FunctorWithIndex", "mapWithIndexArray", ARRAY_MAP_WITH_INDEX),
    ("Data.Unfoldable", "unfoldrArrayImpl", Foreign::Unfoldr),
    ("Data.Unfoldable1", "unfoldr1ArrayImpl", Foreign::Unfoldr1),
    ("Control.Bind", "arrayBind", iteration(GoPackage::Array, "Bind", 2, Iteration::Bind)),
    ("Data.String.Common", "joinWith", STRING_JOIN_WITH),
    ("Data.String.Common", "split", prim("StringSplit", 2)),
    ("Data.String.Common", "toUpper", STRING_TO_UPPER),
    ("Data.String.Common", "toLower", STRING_TO_LOWER),
    ("Data.String.Common", "trim", STRING_TRIM),
    ("Data.String.Common", "replace", prim("StringReplace", 3)),
    ("Data.String.Common", "replaceAll", STRING_REPLACE_ALL),
    ("Data.String.CodeUnits", "singleton", prim("CharSingleton", 1)),
    ("Data.String.CodeUnits", "fromCharArray", FROM_CHAR_ARRAY),
    ("Data.String.CodeUnits", "toCharArray", TO_CHAR_ARRAY),
    ("Data.String.CodeUnits", "length", prim_with("CodeUnitLength", 1, PLAIN)),
    ("Data.String.CodeUnits", "countPrefix", prim_with("CodeUnitCountPrefix", 2, PLAIN)),
    ("Data.String.CodeUnits", "take", prim_with("CodeUnitTake", 2, PLAIN)),
    ("Data.String.CodeUnits", "drop", prim_with("CodeUnitDrop", 2, PLAIN)),
    ("Data.String.CodeUnits", "slice", prim_with("CodeUnitSlice", 3, PLAIN)),
    ("Data.String.CodeUnits", "splitAt", direct_with("SplitAt", 2, RECORD)),
    ("Data.String.CodeUnits", "_charAt", prim_with("CodeUnitCharAt", 4, found(0, 1))),
    ("Data.String.CodeUnits", "_toChar", prim_with("CodeUnitToChar", 3, found(0, 1))),
    ("Data.String.CodeUnits", "_indexOf", prim_with("CodeUnitIndexOf", 4, found(0, 1))),
    (
        "Data.String.CodeUnits",
        "_indexOfStartingAt",
        prim_with("CodeUnitIndexOfStartingAt", 5, found(0, 1)),
    ),
    ("Data.String.CodeUnits", "_lastIndexOf", prim_with("CodeUnitLastIndexOf", 4, found(0, 1))),
    (
        "Data.String.CodeUnits",
        "_lastIndexOfStartingAt",
        prim_with("CodeUnitLastIndexOfStartingAt", 5, found(0, 1)),
    ),
    ("Data.String.CodePoints", "_singleton", direct_with("CodePointSingleton", 2, ignoring(&[0]))),
    (
        "Data.String.CodePoints",
        "_fromCodePointArray",
        direct_with("CodePointsFromArray", 2, ignoring(&[0])),
    ),
    (
        "Data.String.CodePoints",
        "_toCodePointArray",
        direct_with("ToCodePointArray", 3, ignoring(&[0, 1])),
    ),
    (
        "Data.String.CodePoints",
        "_codePointAt",
        direct_with("CodePointAt", 6, Boundary { ignored: &[0, 3], ..found(1, 2) }),
    ),
    (
        "Data.String.CodePoints",
        "_countPrefix",
        direct_with("CodePointCountPrefix", 4, ignoring(&[0, 1])),
    ),
    ("Data.String.CodePoints", "_take", direct_with("CodePointTake", 3, ignoring(&[0]))),
    (
        "Data.String.CodePoints",
        "_unsafeCodePointAt0",
        direct_with("CodePointAt0", 2, ignoring(&[0])),
    ),
    ("Data.String.Unsafe", "char", prim("CharFromString", 1)),
    ("Data.String.Unsafe", "charAt", prim_with("CharAt", 2, PLAIN)),
    ("Data.Number", "nan", constant("NumberNaN")),
    ("Data.Number", "infinity", constant("NumberInfinity")),
    ("Data.Number", "isNaN", prim("NumberIsNaN", 1)),
    ("Data.Number", "isFinite", prim("NumberIsFinite", 1)),
    ("Data.Number", "fromStringImpl", prim_with("NumberFromString", 4, found(2, 3))),
    ("Data.Number", "abs", prim("NumberAbs", 1)),
    ("Data.Number", "acos", prim("NumberAcos", 1)),
    ("Data.Number", "asin", prim("NumberAsin", 1)),
    ("Data.Number", "atan", prim("NumberAtan", 1)),
    ("Data.Number", "atan2", prim("NumberAtan2", 2)),
    ("Data.Number", "ceil", prim("NumberCeil", 1)),
    ("Data.Number", "cos", prim("NumberCos", 1)),
    ("Data.Number", "exp", prim("NumberExp", 1)),
    ("Data.Number", "floor", prim("NumberFloor", 1)),
    ("Data.Number", "log", prim("NumberLog", 1)),
    ("Data.Number", "max", prim("NumberMax", 2)),
    ("Data.Number", "min", prim("NumberMin", 2)),
    ("Data.Number", "pow", prim("NumberPow", 2)),
    ("Data.Number", "remainder", prim("NumberRemainder", 2)),
    ("Data.Number", "round", prim("NumberRound", 1)),
    ("Data.Number", "sign", prim("NumberSign", 1)),
    ("Data.Number", "sin", prim("NumberSin", 1)),
    ("Data.Number", "sqrt", prim("NumberSqrt", 1)),
    ("Data.Number", "tan", prim("NumberTan", 1)),
    ("Data.Number", "trunc", prim("NumberTrunc", 1)),
    ("Data.Number.Format", "toPrecisionNative", prim_with("NumberToPrecision", 2, PLAIN)),
    ("Data.Number.Format", "toFixedNative", prim_with("NumberToFixed", 2, PLAIN)),
    ("Data.Number.Format", "toExponentialNative", prim_with("NumberToExponential", 2, PLAIN)),
    ("Data.Number.Format", "toString", prim("NumberToString", 1)),
    ("Data.Int", "fromNumberImpl", Foreign::IntFromNumber),
    ("Data.Int", "fromStringAsImpl", prim_with("IntFromStringAs", 4, found(0, 1))),
    ("Data.Int", "toStringAs", prim_with("IntToStringAs", 2, PLAIN)),
    ("Data.Int.Bits", "and", Foreign::Operator(Operator::IntAnd)),
    ("Data.Int.Bits", "or", Foreign::Operator(Operator::IntOr)),
    ("Data.Int.Bits", "xor", Foreign::Operator(Operator::IntXor)),
    ("Data.Int.Bits", "shl", Foreign::Operator(Operator::IntShiftLeft)),
    ("Data.Int.Bits", "shr", Foreign::Operator(Operator::IntShiftRight)),
    ("Data.Int.Bits", "zshr", Foreign::Operator(Operator::IntZeroFillShiftRight)),
    ("Data.Int.Bits", "complement", Foreign::Operator(Operator::IntComplement)),
    ("Data.Enum", "toCharCode", prim_with("ToCharCode", 1, PLAIN)),
    ("Data.Enum", "fromCharCode", prim_with("FromCharCode", 1, PLAIN)),
    ("Data.String.Common", "_localeCompare", prim("LocaleCompare", 5)),
    ("Data.String.Regex", "showRegexImpl", regex("Show", 1, PLAIN)),
    ("Data.String.Regex", "regexImpl", regex("New", 4, PLAIN)),
    ("Data.String.Regex", "source", regex("Source", 1, PLAIN)),
    ("Data.String.Regex", "flagsImpl", regex("Flags", 1, RECORD)),
    ("Data.String.Regex", "test", regex("Test", 2, PLAIN)),
    ("Data.String.Regex", "_match", regex("Match", 4, maybe_of_maybes(0, 1))),
    ("Data.String.Regex", "replace", regex("Replace", 3, PLAIN)),
    ("Data.String.Regex", "split", regex("Split", 2, PLAIN)),
    ("Data.String.Regex", "_replaceBy", regex("ReplaceBy", 5, maybe_witnessed(0, 1, 3))),
    ("Data.String.Regex", "_search", regex("Search", 4, found(0, 1))),
    ("Data.Int", "toNumber", Foreign::Operator(Operator::IntToNumber)),
    ("Data.Int", "quot", prim_with("IntQuot", 2, PLAIN)),
    ("Data.Int", "rem", prim_with("IntRem", 2, PLAIN)),
    ("Data.Int", "pow", prim_with("IntPow", 2, PLAIN)),
    ("JS.BigInt", "fromStringImpl", js_bigint_with("FromString", 3, found(0, 1))),
    ("JS.BigInt", "fromStringAsImpl", js_bigint_with("FromStringAs", 4, found(0, 1))),
    ("JS.BigInt", "fromNumberImpl", js_bigint_with("FromNumber", 3, found(0, 1))),
    ("JS.BigInt", "fromInt", js_bigint_with("FromInt", 1, PLAIN)),
    ("JS.BigInt", "fromTypeLevelInt", js_bigint("FromTypeLevelInt", 1)),
    ("JS.BigInt", "toNumber", js_bigint("ToNumber", 1)),
    ("JS.BigInt", "biAdd", js_bigint("Add", 2)),
    ("JS.BigInt", "biMul", js_bigint("Mul", 2)),
    ("JS.BigInt", "biSub", js_bigint("Sub", 2)),
    ("JS.BigInt", "biMod", js_bigint("Mod", 2)),
    ("JS.BigInt", "biDiv", js_bigint("Div", 2)),
    ("JS.BigInt", "biDegree", js_bigint("Degree", 1)),
    ("JS.BigInt", "biZero", js_bigint_constant("Zero")),
    ("JS.BigInt", "biOne", js_bigint_constant("One")),
    ("JS.BigInt", "pow", js_bigint("Pow", 2)),
    ("JS.BigInt", "not", js_bigint("Not", 1)),
    ("JS.BigInt", "or", js_bigint("Or", 2)),
    ("JS.BigInt", "xor", js_bigint("Xor", 2)),
    ("JS.BigInt", "and", js_bigint("And", 2)),
    ("JS.BigInt", "shl", js_bigint("Shl", 2)),
    ("JS.BigInt", "shr", js_bigint("Shr", 2)),
    ("JS.BigInt", "biEquals", js_bigint("Equals", 2)),
    ("JS.BigInt", "biCompare", js_bigint("Compare", 2)),
    ("JS.BigInt", "toString", js_bigint("ToString", 1)),
    ("JS.BigInt", "toStringAs", js_bigint_with("ToStringAs", 2, PLAIN)),
    ("JS.BigInt", "asIntN", js_bigint_with("AsIntN", 2, PLAIN)),
    ("JS.BigInt", "asUintN", js_bigint_with("AsUintN", 2, PLAIN)),
    ("Data.BigInt", "fromTypeLevelInt", call(GoPackage::BigInts, "FromTypeLevelInt", 1, PLAIN)),
    ("Data.BigInt", "fromBaseImpl", call(GoPackage::BigInts, "FromBaseImpl", 4, found(0, 1))),
    ("Data.BigInt", "fromInt", call(GoPackage::BigInts, "FromInt", 1, PLAIN)),
    ("Data.BigInt", "fromNumberImpl", call(GoPackage::BigInts, "FromNumberImpl", 3, found(0, 1))),
    ("Data.BigInt", "toNumber", call(GoPackage::BigInts, "ToNumber", 1, PLAIN)),
    ("Data.BigInt", "pow", call(GoPackage::BigInts, "Pow", 2, PLAIN)),
    ("Data.BigInt", "abs", call(GoPackage::BigInts, "Abs", 1, PLAIN)),
    ("Data.BigInt", "even", call(GoPackage::BigInts, "Even", 1, PLAIN)),
    ("Data.BigInt", "odd", call(GoPackage::BigInts, "Odd", 1, PLAIN)),
    ("Data.BigInt", "prime", call(GoPackage::BigInts, "Prime", 1, PLAIN)),
    ("Data.BigInt", "not", call(GoPackage::BigInts, "Not", 1, PLAIN)),
    ("Data.BigInt", "or", call(GoPackage::BigInts, "Or", 2, PLAIN)),
    ("Data.BigInt", "xor", call(GoPackage::BigInts, "Xor", 2, PLAIN)),
    ("Data.BigInt", "and", call(GoPackage::BigInts, "And", 2, PLAIN)),
    ("Data.BigInt", "shl", call(GoPackage::BigInts, "Shl", 2, PLAIN)),
    ("Data.BigInt", "shr", call(GoPackage::BigInts, "Shr", 2, PLAIN)),
    ("Data.BigInt", "biEquals", call(GoPackage::BigInts, "BiEquals", 2, PLAIN)),
    ("Data.BigInt", "biCompare", call(GoPackage::BigInts, "BiCompare", 2, PLAIN)),
    ("Data.BigInt", "digitsInBase", call(GoPackage::BigInts, "DigitsInBase", 2, RECORD)),
    ("Data.BigInt", "toBase", call(GoPackage::BigInts, "ToBase", 2, PLAIN)),
    ("Data.BigInt", "biAdd", call(GoPackage::BigInts, "BiAdd", 2, PLAIN)),
    ("Data.BigInt", "biMul", call(GoPackage::BigInts, "BiMul", 2, PLAIN)),
    ("Data.BigInt", "biSub", call(GoPackage::BigInts, "BiSub", 2, PLAIN)),
    ("Data.BigInt", "biDiv", call(GoPackage::BigInts, "BiDiv", 2, PLAIN)),
    ("Data.BigInt", "biMod", call(GoPackage::BigInts, "BiMod", 2, PLAIN)),
    ("Effect.Now", "now", perform_in(GoPackage::Now, "Now", 0, PLAIN)),
    ("Effect.Now", "getTimezoneOffset", perform_in(GoPackage::Now, "GetTimezoneOffset", 0, PLAIN)),
    ("Data.JSDate", "now", perform_in(GoPackage::JsDate, "Now", 0, PLAIN)),
    ("Data.JSDate", "isValid", call(GoPackage::JsDate, "IsValid", 1, PLAIN)),
    ("Data.JSDate", "toInstantImpl", call(GoPackage::JsDate, "ToInstant", 3, found(0, 1))),
    ("Data.JSDate", "fromInstant", call(GoPackage::JsDate, "FromTime", 1, PLAIN)),
    ("Data.JSDate", "fromTime", call(GoPackage::JsDate, "FromTime", 1, PLAIN)),
    ("Data.JSDate", "jsdate", call(GoPackage::JsDate, "Jsdate", 1, DATE_COMPONENTS)),
    (
        "Data.JSDate",
        "jsdateLocal",
        perform_in(GoPackage::JsDate, "JsdateLocal", 1, DATE_COMPONENTS),
    ),
    ("Data.JSDate", "parse", perform_in(GoPackage::JsDate, "Parse", 1, PLAIN)),
    ("Data.JSDate", "dateMethod", call(GoPackage::JsDate, "DateMethod", 2, RESULT_PARAMETER)),
    (
        "Data.JSDate",
        "dateMethodEff",
        perform_in(GoPackage::JsDate, "DateMethod", 2, RESULT_PARAMETER),
    ),
    (
        "Data.Formatter.Number",
        "showNumberAsInt",
        call(GoPackage::Formatters, "ShowNumberAsInt", 1, PLAIN),
    ),
    ("Data.String.Extra", "levenshtein", call(GoPackage::StringsExtra, "Levenshtein", 2, PLAIN)),
    (
        "Data.String.Extra",
        "sorensenDiceCoefficient",
        call(GoPackage::StringsExtra, "SorensenDiceCoefficient", 2, PLAIN),
    ),
    ("Data.UInt", "from", uint("From", 1)),
    ("Data.UInt", "exact", call(GoPackage::UInt, "Exact", 4, found(0, 1))),
    ("Data.UInt", "toInt", uint("ToInt", 1)),
    ("Data.UInt", "toNumber", uint("ToNumber", 1)),
    ("Data.UInt", "uintAdd", uint("Add", 2)),
    ("Data.UInt", "uintMul", uint("Mul", 2)),
    ("Data.UInt", "uintSub", uint("Sub", 2)),
    ("Data.UInt", "uintDiv", uint("Div", 2)),
    ("Data.UInt", "uintMod", uint("Mod", 2)),
    ("Data.UInt", "uintDegree", uint("Degree", 1)),
    ("Data.UInt", "uintEq", compare(Comparison::Equal)),
    ("Data.UInt", "uintCmp", Foreign::Ordering),
    ("Data.UInt", "fromStringImpl", uint("FromStringImpl", 1)),
    ("Data.UInt", "toString", uint("ToString", 1)),
    ("Data.UInt", "pow", uint("Pow", 2)),
    ("Data.UInt", "and", uint("And", 2)),
    ("Data.UInt", "or", uint("Or", 2)),
    ("Data.UInt", "xor", uint("Xor", 2)),
    ("Data.UInt", "shl", uint("Shl", 2)),
    ("Data.UInt", "shr", uint("Shr", 2)),
    ("Data.UInt", "zshr", uint("Zshr", 2)),
    ("Data.UInt", "complement", uint("Complement", 1)),
    ("JSURI", "_encodeURIComponent", js_uri("EncodeURIComponent")),
    ("JSURI", "_encodeFormURLComponent", js_uri("EncodeFormURLComponent")),
    ("JSURI", "_decodeURIComponent", js_uri("DecodeURIComponent")),
    ("JSURI", "_decodeFormURLComponent", js_uri("DecodeFormURLComponent")),
    ("JSURI", "_encodeURI", js_uri("EncodeURI")),
    ("JSURI", "_decodeURI", js_uri("DecodeURI")),
    (
        "Data.Date",
        "canonicalDateImpl",
        uncurried(call(GoPackage::DateTime, "CanonicalDateImpl", 4, PLAIN), &[(0, 3)]),
    ),
    ("Data.Date", "calcWeekday", call(GoPackage::DateTime, "CalcWeekday", 3, PLAIN)),
    ("Data.Date", "calcDiff", call(GoPackage::DateTime, "CalcDiff", 6, PLAIN)),
    (
        "Data.DateTime",
        "calcDiff",
        call(
            GoPackage::DateTime,
            "CalcDiffDateTime",
            2,
            Boundary { record_arguments: &[0, 1], ..PLAIN },
        ),
    ),
    (
        "Data.DateTime",
        "adjustImpl",
        call(
            GoPackage::DateTime,
            "AdjustImpl",
            4,
            Boundary { record_arguments: &[3], record_result: true, ..found(0, 1) },
        ),
    ),
    (
        "Data.DateTime.Instant",
        "fromDateTimeImpl",
        call(GoPackage::DateTime, "FromDateTimeImpl", 7, PLAIN),
    ),
    (
        "Data.DateTime.Instant",
        "toDateTimeImpl",
        uncurried(call(GoPackage::DateTime, "ToDateTimeImpl", 2, PLAIN), &[(0, 7)]),
    ),
    ("Test.Spec.Console", "write", perform_in(GoPackage::Spec, "Write", 1, PLAIN)),
    ("Test.Spec.Runner", "exit", perform_in(GoPackage::Spec, "Exit", 1, PLAIN)),
    ("Test.Spec.Assertions.String", "_startsWith", call(GoPackage::Spec, "StartsWith", 2, PLAIN)),
    ("Test.Spec.Assertions.String", "_endsWith", call(GoPackage::Spec, "EndsWith", 2, PLAIN)),
    ("Effect.Synchronized", "newMutex", Foreign::MutexNew),
    ("Effect.Synchronized", "withMutex", Foreign::WithMutex),
    ("Data.Lazy", "defer", Foreign::LazyDefer),
    ("Data.Lazy", "force", Foreign::LazyForce),
    ("Partial.Unsafe", "_unsafePartial", Foreign::Identity),
    ("Partial", "_crashWith", Foreign::Crash),
    ("Effect.Unsafe", "unsafePerformEffect", Foreign::UnsafePerformEffect),
    ("Unsafe.Coerce", "unsafeCoerce", Foreign::UnsafeCoerce),
    ("Unsafe.Reference", "reallyUnsafeRefEq", Foreign::ReferenceEqual),
    ("Effect", "pureE", Foreign::EffectPure),
    ("Effect", "bindE", Foreign::EffectBind),
    ("Effect", "foreachE", Foreign::EffectForEach),
    ("Effect", "whileE", Foreign::EffectWhile),
    ("Effect", "untilE", Foreign::EffectUntil),
    ("Effect", "forE", Foreign::EffectFor),
    ("Effect.Console", "log", perform_in(GoPackage::Console, "Print", 1, PLAIN)),
    ("Effect.Console", "info", perform_in(GoPackage::Console, "Print", 1, PLAIN)),
    ("Effect.Console", "debug", perform_in(GoPackage::Console, "Print", 1, PLAIN)),
    ("Effect.Console", "warn", perform_in(GoPackage::Console, "PrintError", 1, PLAIN)),
    ("Effect.Console", "error", perform_in(GoPackage::Console, "PrintError", 1, PLAIN)),
    ("Effect.Console", "group", perform_in(GoPackage::Console, "Group", 1, PLAIN)),
    (
        "Effect.Console",
        "groupCollapsed",
        perform_in(GoPackage::Console, "GroupCollapsed", 1, PLAIN),
    ),
    ("Effect.Console", "groupEnd", perform_in(GoPackage::Console, "GroupEnd", 0, PLAIN)),
    ("Effect.Console", "time", perform_in(GoPackage::Console, "Time", 1, PLAIN)),
    ("Effect.Console", "timeLog", perform_in(GoPackage::Console, "TimeLog", 1, PLAIN)),
    ("Effect.Console", "timeEnd", perform_in(GoPackage::Console, "TimeEnd", 1, PLAIN)),
    ("Effect.Console", "clear", perform_in(GoPackage::Console, "Clear", 0, PLAIN)),
    ("Effect.Ref", "_new", Foreign::ReferenceNew),
    ("Effect.Ref", "read", Foreign::ReferenceRead),
    ("Effect.Ref", "write", Foreign::ReferenceWrite),
    ("Effect.Ref", "modifyImpl", Foreign::ReferenceModify),
    ("Control.Monad.ST.Internal", "new", Foreign::ReferenceNew),
    ("Control.Monad.ST.Internal", "read", Foreign::ReferenceRead),
    ("Control.Monad.ST.Internal", "pure_", Foreign::EffectPure),
    ("Control.Monad.ST.Internal", "bind_", Foreign::EffectBind),
    ("Control.Monad.ST.Internal", "foreach", Foreign::EffectForEach),
    ("Control.Monad.ST.Internal", "map_", Foreign::EffectMap),
    ("Control.Monad.ST.Internal", "while", Foreign::EffectWhile),
    ("Control.Monad.ST.Internal", "for", Foreign::EffectFor),
    ("Control.Monad.ST.Internal", "write", Foreign::ReferenceWriteThrough),
    ("Control.Monad.ST.Internal", "modifyImpl", Foreign::ReferenceModify),
    ("Control.Monad.ST.Internal", "run", Foreign::RunEffect),
];

/// Library functions replaced wholesale, keyed by the instance of their first
/// dictionary when they are overloaded.
pub(super) const INTRINSICS: &[(&str, &str, &[&str], Foreign)] = &[
    ("Data.Array", "snoc", &[], Foreign::Snoc),
    ("Data.Array", "fromFoldable", &["foldableArray"], Foreign::Identity),
    ("Data.Enum", "enumFromTo", &["enumInt", "unfoldable1Array"], Foreign::Range),
    ("Foreign.Object", "insert", &[], OBJECT_INSERT),
    ("Foreign.Object", "delete", &[], OBJECT_DELETE),
    ("Foreign.Object", "filterWithKey", &[], OBJECT_FILTER_WITH_KEY),
    ("Foreign.Object", "filter", &[], OBJECT_FILTER),
    ("Foreign.Object", "union", &[], object("Union", 2, PLAIN)),
    ("Data.Array", "nub", &["ordInt"], array("NubComparable", 1)),
    ("Data.Array", "nub", &["ordChar"], array("NubComparable", 1)),
    ("Data.Array", "nub", &["ordString"], array("NubComparable", 1)),
    ("Data.Array", "nub", &["ordBoolean"], array("NubComparable", 1)),
    ("Data.HashMap", "nubHash", &["hashableInt"], array("NubComparable", 1)),
    ("Data.HashMap", "nubHash", &["hashableChar"], array("NubComparable", 1)),
    ("Data.HashMap", "nubHash", &["hashableString"], array("NubComparable", 1)),
    ("Data.Array", "difference", &["eqInt"], Foreign::ArrayDifference),
    ("Data.Array", "difference", &["eqChar"], Foreign::ArrayDifference),
    ("Data.Array", "difference", &["eqString"], Foreign::ArrayDifference),
    ("Data.Array", "difference", &["eqBoolean"], Foreign::ArrayDifference),
    ("Data.Array", "difference", &["eqNumber"], Foreign::ArrayDifference),
    ("Data.Array", "union", &["eqInt"], Foreign::ArrayUnion),
    ("Data.Array", "union", &["eqChar"], Foreign::ArrayUnion),
    ("Data.Array", "union", &["eqString"], Foreign::ArrayUnion),
    ("Data.Array", "union", &["eqBoolean"], Foreign::ArrayUnion),
    ("Data.Array", "union", &["eqNumber"], Foreign::ArrayUnion),
    ("Data.Array", "groupBy", &[], uncurried(array("GroupBy", 2), &[(0, 2)])),
    ("Data.Array", "unzip", &[], ARRAY_UNZIP),
    ("Data.Array", "fromFoldable", &["foldableList"], ARRAY_FROM_LIST),
    ("Data.Foldable", "intercalate", &["foldableArray", "monoidString"], STRING_JOIN_WITH),
    ("Data.Array", "intercalate", &["monoidString"], STRING_JOIN_WITH),
    ("Data.String.CodeUnits", "contains", &[], CODE_UNIT_CONTAINS),
    (
        "Data.Foldable",
        "traverse_",
        &["applicativeEffect", "foldableArray"],
        Foreign::EffectTraverseArray,
    ),
    ("Data.Foldable", "for_", &["applicativeEffect", "foldableArray"], Foreign::EffectForArray),
    (
        "Data.Foldable",
        "traverse_",
        &["applicativeST", "foldableArray"],
        Foreign::EffectTraverseArray,
    ),
    ("Data.Foldable", "for_", &["applicativeST", "foldableArray"], Foreign::EffectForArray),
    (
        "Data.FoldableWithIndex",
        "traverseWithIndex_",
        &["applicativeEffect", "foldableWithIndexArray"],
        Foreign::EffectTraverseArrayWithIndex,
    ),
    (
        "Data.FoldableWithIndex",
        "forWithIndex_",
        &["applicativeEffect", "foldableWithIndexArray"],
        Foreign::EffectForArrayWithIndex,
    ),
    (
        "Data.FoldableWithIndex",
        "traverseWithIndex_",
        &["applicativeST", "foldableWithIndexArray"],
        Foreign::EffectTraverseArrayWithIndex,
    ),
    (
        "Data.FoldableWithIndex",
        "forWithIndex_",
        &["applicativeST", "foldableWithIndexArray"],
        Foreign::EffectForArrayWithIndex,
    ),
    ("Data.Foldable", "foldM", &["foldableArray", "monadEffect"], Foreign::EffectFoldArray),
    ("Data.Foldable", "foldM", &["foldableArray", "monadST"], Foreign::EffectFoldArray),
    ("Data.Array", "foldM", &["monadEffect"], Foreign::EffectFoldArray),
    ("Data.Array", "foldM", &["monadST"], Foreign::EffectFoldArray),
    (
        "Data.Traversable",
        "traverse",
        &["traversableArray", "applicativeEffect"],
        Foreign::EffectTraverseArrayResults,
    ),
    (
        "Data.Traversable",
        "traverse",
        &["traversableArray", "applicativeST"],
        Foreign::EffectTraverseArrayResults,
    ),
    (
        "Data.Traversable",
        "for",
        &["applicativeEffect", "traversableArray"],
        Foreign::EffectForArrayResults,
    ),
    (
        "Data.Traversable",
        "for",
        &["applicativeST", "traversableArray"],
        Foreign::EffectForArrayResults,
    ),
    (
        "Data.Traversable",
        "traverse",
        &["traversableArray", "applicativeParAff"],
        perform_in(GoPackage::Aff, "TraverseParArrayDirect", 2, UNIT_VALUES),
    ),
    (
        "Data.Traversable",
        "sequence",
        &["traversableArray", "applicativeParAff"],
        perform_in(GoPackage::Aff, "SequenceParArrayDirect", 1, PLAIN),
    ),
    (
        "Data.Traversable",
        "sequence",
        &["traversableArray", "applicativeEffect"],
        perform("SequenceArray", 1),
    ),
    ("Control.Parallel.Class", "parallel", &["parallelAff"], Foreign::Identity),
    ("Control.Parallel.Class", "sequential", &["parallelAff"], Foreign::Identity),
    ("Data.Ord", "lessThan", &["ordInt"], compare(Comparison::LessThan)),
    ("Data.Ord", "lessThanOrEq", &["ordInt"], compare(Comparison::LessThanOrEqual)),
    ("Data.Ord", "greaterThan", &["ordInt"], compare(Comparison::GreaterThan)),
    ("Data.Ord", "greaterThanOrEq", &["ordInt"], compare(Comparison::GreaterThanOrEqual)),
    ("Data.Ord", "lessThan", &["ordNumber"], compare(Comparison::LessThan)),
    ("Data.Ord", "lessThanOrEq", &["ordNumber"], compare(Comparison::LessThanOrEqual)),
    ("Data.Ord", "greaterThan", &["ordNumber"], compare(Comparison::GreaterThanOrUnordered)),
    (
        "Data.Ord",
        "greaterThanOrEq",
        &["ordNumber"],
        compare(Comparison::GreaterThanOrEqualOrUnordered),
    ),
    ("Data.Ord", "lessThan", &["ordString"], compare(Comparison::LessThan)),
    ("Data.Ord", "lessThanOrEq", &["ordString"], compare(Comparison::LessThanOrEqual)),
    ("Data.Ord", "greaterThan", &["ordString"], compare(Comparison::GreaterThan)),
    ("Data.Ord", "greaterThanOrEq", &["ordString"], compare(Comparison::GreaterThanOrEqual)),
    ("Data.Ord", "lessThan", &["ordChar"], compare(Comparison::LessThan)),
    ("Data.Ord", "lessThanOrEq", &["ordChar"], compare(Comparison::LessThanOrEqual)),
    ("Data.Ord", "greaterThan", &["ordChar"], compare(Comparison::GreaterThan)),
    ("Data.Ord", "greaterThanOrEq", &["ordChar"], compare(Comparison::GreaterThanOrEqual)),
    ("Data.Eq", "notEq", &["eqInt"], compare(Comparison::NotEqual)),
    ("Data.Eq", "notEq", &["eqNumber"], compare(Comparison::NotEqual)),
    ("Data.Eq", "notEq", &["eqString"], compare(Comparison::NotEqual)),
    ("Data.Eq", "notEq", &["eqChar"], compare(Comparison::NotEqual)),
    ("Data.Eq", "notEq", &["eqBoolean"], compare(Comparison::NotEqual)),
    ("Data.Ring", "negate", &["ringInt"], Foreign::Operator(Operator::IntNegate)),
    ("Data.Ring", "negate", &["ringNumber"], Foreign::Operator(Operator::NumberNegate)),
    ("Data.Int", "floor", &[], prim("IntFloor", 1)),
    ("Data.Int", "ceil", &[], prim("IntCeil", 1)),
    ("Data.Int", "trunc", &[], prim("IntTrunc", 1)),
    ("Data.Int", "round", &[], prim("IntRound", 1)),
    ("Data.String.Utils", "trimStart", &[], prim("StringTrimStart", 1)),
    ("Data.String.Utils", "trimEnd", &[], prim("StringTrimEnd", 1)),
    ("Motsunabe", "trimRight", &[], prim("StringTrimEnd", 1)),
];

/// `foreign import data` types that a go-support package declares, as the
/// package and the name of their Go type.
pub(super) const SUPPORT_DATA: &[(&str, &str, GoPackage, &str)] = &[
    ("Data.Argonaut.Core", "Json", GoPackage::Argonaut, "Json"),
    ("Data.Argonaut.Core", "JNull", GoPackage::Argonaut, "JNull"),
    ("Effect.AVar", "AVar", GoPackage::AVar, "AVar"),
    ("Effect.Aff", "Supervisor", GoPackage::Aff, "Supervisor"),
    ("Data.HashMap", "HashMap", GoPackage::HashMap, "HashMap"),
    ("Data.JSDate", "JSDate", GoPackage::JsDate, "JSDate"),
];
