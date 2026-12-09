#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Primitive {
    MakeExists,
    RunExists,
    Inject,
    On,
    Default,
    Case,
    Expand,
    Match,
    OnMatch,
    /// `Data.Variant.unvariant`, whose library body coerces the continuation
    /// to pass a hand-built IsSymbol dictionary: Go's Variant knows its label
    /// in each branch, so each runs the continuation's instantiation at it.
    Unvariant,
    ReifyType,
    Provide,
    Defer,
    DeferApply,
    DeferLazy,
    DeferLazyApply,
    /// `Data.Int64.Internal.signedToUnsigned` and `unsignedToSigned`, whose
    /// bodies would need a Long of each signedness at once: Go's conversion
    /// between `int64` and `uint64`, which keeps the bits as long.js does.
    ToUnsigned,
    ToSigned,
    /// Yoga.JSON's `readJSON` and `writeJSON` at a type whose dictionary is
    /// Yoga.JSON's own instances throughout, which read the text straight into
    /// the program's values and write them straight out. `readJSON_` is
    /// `hush <<< readJSON` and takes the same path.
    ReadJson,
    WriteJson,
    GenericShow,
    GenericEq,
    GenericCompare,
    /// `Data.Function.apply` (`$`) and `applyFlipped` (`#`), which the specializer reads as the
    /// application they stand for where the checker instantiated the result of the operator: a
    /// rank-N result such as `prism Just $ fro` at the `Prism` it is checked against.
    Apply,
    ApplyFlipped,
}

pub fn known(module: &str, name: &str) -> Option<Primitive> {
    match (module, name) {
        ("Data.Exists", "mkExists") => Some(Primitive::MakeExists),
        ("Data.Exists", "runExists") => Some(Primitive::RunExists),
        ("Data.Variant", "inj") => Some(Primitive::Inject),
        ("Data.Variant", "on") => Some(Primitive::On),
        ("Data.Variant", "default") => Some(Primitive::Default),
        ("Data.Variant", "case_") => Some(Primitive::Case),
        ("Data.Variant", "expand") => Some(Primitive::Expand),
        ("Data.Variant", "match") => Some(Primitive::Match),
        ("Data.Variant", "onMatch") => Some(Primitive::OnMatch),
        ("Data.Variant", "unvariant") => Some(Primitive::Unvariant),
        ("Data.Reflectable", "reifyType") => Some(Primitive::ReifyType),
        ("Data.Symbol", "reifySymbol") => Some(Primitive::ReifyType),
        ("Control.Ask", "provide") => Some(Primitive::Provide),
        ("CallByName.Syntax", "defer") => Some(Primitive::Defer),
        ("CallByName.Syntax", "deferApply") => Some(Primitive::DeferApply),
        ("CallByName.Syntax", "lazy") => Some(Primitive::DeferLazy),
        ("CallByName.Syntax", "lazyApply") => Some(Primitive::DeferLazyApply),
        ("Data.Int64.Internal", "signedToUnsigned") => Some(Primitive::ToUnsigned),
        ("Data.Int64.Internal", "unsignedToSigned") => Some(Primitive::ToSigned),
        ("Yoga.JSON", "readJSON") => Some(Primitive::ReadJson),
        ("Yoga.JSON", "writeJSON") => Some(Primitive::WriteJson),
        ("Data.Show.Generic", "genericShow") => Some(Primitive::GenericShow),
        ("Data.Eq.Generic", "genericEq") => Some(Primitive::GenericEq),
        ("Data.Ord.Generic", "genericCompare") => Some(Primitive::GenericCompare),
        ("Data.Function", "apply") => Some(Primitive::Apply),
        ("Data.Function", "applyFlipped") => Some(Primitive::ApplyFlipped),
        _ => None,
    }
}

/// A local function of a very stable library, which a pass recognises by what it does there.
/// Lifting names a local after its own name wherever it is inlined, so a lifted function is
/// known by its local name; each pass still checks its shape before relying on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KnownLocal {
    /// `Data.List.Types`' `listMap`'s `chunkedRevMap`, which maps a list in chunks of three.
    MapChunks,
    /// Its `reverseUnrolledMap`, which maps the chunks back in order.
    MapUnrolled,
    /// `Data.List`'s `sortBy`'s `mergeAll`, which merges the runs `sequences` finds.
    SortMerge,
    /// `sortBy`'s `sequences`, which splits the list into runs by its comparison.
    SortRuns,
}

pub fn known_local(local: &str) -> Option<KnownLocal> {
    match local {
        "chunkedRevMap" => Some(KnownLocal::MapChunks),
        "reverseUnrolledMap" => Some(KnownLocal::MapUnrolled),
        "mergeAll" => Some(KnownLocal::SortMerge),
        "sequences" => Some(KnownLocal::SortRuns),
        _ => None,
    }
}

pub struct ResultsVariant {
    pub module: &'static str,
    pub foreign: &'static str,
    pub results: &'static str,
}

pub const RESULTS_VARIANTS: &[ResultsVariant] = &[ResultsVariant {
    module: "Go.IO.Internal",
    foreign: "catchImpl",
    results: "catchResultsImpl",
}];

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum KnownType {
    Maybe,
    Variant,
    /// Control.Monad.Free's `Val`, the constructorless type that stands for the
    /// result of every step a `Free` hides behind `unsafeCoerce`.
    FreeValue,
    /// purescript-int64's foreign `Long`, a long.js value that carries its
    /// signedness. Its Go type is the signedness of the definition it is used
    /// in: an `int64` where that is `Signed`, a `uint64` where `Unsigned`.
    Long,
    /// `Long' s`, the newtype `Int64` (`Long' Signed`) and `UInt64`
    /// (`Long' Unsigned`) wrap, whose phantom fixes the Long's signedness.
    SignedLong,
    Signed,
    Unsigned,
    Vect,
}

pub const FIXED_ARRAY_LIMIT: i128 = 64;

pub fn known_type(module: &str, name: &str) -> Option<KnownType> {
    match (module, name) {
        ("Data.Maybe", "Maybe") => Some(KnownType::Maybe),
        ("Data.Variant", "Variant") => Some(KnownType::Variant),
        ("Control.Monad.Free", "Val") => Some(KnownType::FreeValue),
        ("Data.Int64.Internal", "Long") => Some(KnownType::Long),
        ("Data.Int64.Internal", "Long'") => Some(KnownType::SignedLong),
        ("Data.Int64.Internal", "Signed") => Some(KnownType::Signed),
        ("Data.Int64.Internal", "Unsigned") => Some(KnownType::Unsigned),
        ("Data.FastVect.FastVect", "Vect") => Some(KnownType::Vect),
        _ => None,
    }
}

/// Whether a Long is read as signed or unsigned, which purescript-int64 keeps
/// in the type `Long' s` and long.js in the value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Signedness {
    Signed,
    Unsigned,
}

impl Signedness {
    pub fn go_type(self) -> &'static str {
        match self {
            Signedness::Signed => "int64",
            Signedness::Unsigned => "uint64",
        }
    }
}

/// What a `Data.Int64.Internal` foreign over `Long` is at one signedness.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Int64Foreign {
    /// Go's own operators and conversions on `int64` and `uint64`.
    Inline(Int64Operation),
    /// A function of iris-go's `Data_Int64_Internal_ffi`: one generic in the
    /// Long's Go type, or one per signedness where only the result has it.
    Runtime {
        signed: &'static str,
        unsigned: &'static str,
        arity: usize,
        effectful: bool,
        /// The function is a three-way comparison of its two Longs in the
        /// order of Go's operators on their type, as `Boundary::three_way` says.
        three_way: bool,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Int64Operation {
    /// The Long with these bits.
    Constant(i64),
    /// `fromInt_ i flag`: the Int, sign-extended as long.js's `fromInt` does
    /// also for an unsigned Long.
    FromInt,
    /// `unsigned_ l`, which the Go type of `l` answers.
    IsUnsigned,
    Add,
    Subtract,
    Multiply,
    /// `divide_` and `modulo_`: truncated, as long.js's `div` and `mod`, and
    /// Go's `/` and `%`, which also wrap the most negative Long divided by -1.
    /// A zero divisor throws.
    Quotient,
    Remainder,
    Negate,
    And,
    Or,
    Xor,
    Not,
    /// Shifts use the low six bits of the amount, as long.js does.
    ShiftLeft,
    /// Arithmetic, also for an unsigned Long, as in long.js.
    ShiftRight,
    ShiftRightUnsigned,
    Compare(crate::foreign::Comparison),
    IsZero,
    IsEven,
    IsOdd,
    IsNegative,
    /// Zero included, as long.js's `isPositive`.
    IsPositive,
    /// The low 32 bits.
    ToInt,
    ToNumber,
    /// The high or low 32 bits as a Number, read as signed or unsigned.
    HighBits {
        unsigned: bool,
    },
    LowBits {
        unsigned: bool,
    },
    /// `toSigned_` and `toUnsigned_`, whose Long has the definition's one Go
    /// type on both sides.
    Same,
    /// The bits of a Long of the other signedness.
    Convert,
}

impl Int64Operation {
    pub fn arity(self) -> usize {
        match self {
            Int64Operation::Constant(_) => 0,
            Int64Operation::FromInt
            | Int64Operation::Add
            | Int64Operation::Subtract
            | Int64Operation::Multiply
            | Int64Operation::Quotient
            | Int64Operation::Remainder
            | Int64Operation::And
            | Int64Operation::Or
            | Int64Operation::Xor
            | Int64Operation::ShiftLeft
            | Int64Operation::ShiftRight
            | Int64Operation::ShiftRightUnsigned
            | Int64Operation::Compare(_) => 2,
            Int64Operation::IsUnsigned
            | Int64Operation::Negate
            | Int64Operation::Not
            | Int64Operation::IsZero
            | Int64Operation::IsEven
            | Int64Operation::IsOdd
            | Int64Operation::IsNegative
            | Int64Operation::IsPositive
            | Int64Operation::ToInt
            | Int64Operation::ToNumber
            | Int64Operation::HighBits { .. }
            | Int64Operation::LowBits { .. }
            | Int64Operation::Same
            | Int64Operation::Convert => 1,
        }
    }

    /// Whether the operation throws for some operands, so that it is neither
    /// skipped nor counted cheap.
    pub fn can_fail(self) -> bool {
        matches!(self, Int64Operation::Quotient | Int64Operation::Remainder)
    }

    /// The operation on constant operands, as long.js works it out at run
    /// time; `FromInt`'s operand is its Int. `None` where it would throw or
    /// the result has no constant form.
    pub fn evaluate(self, signedness: Signedness, operands: &[i64]) -> Option<Int64Value> {
        use Int64Operation as Operation;
        let unsigned = signedness == Signedness::Unsigned;
        let long = |bits: i64| Some(Int64Value::Long(bits));
        let boolean = |value: bool| Some(Int64Value::Boolean(value));
        let ordering = |x: i64, y: i64| match signedness {
            Signedness::Signed => x.cmp(&y),
            Signedness::Unsigned => (x as u64).cmp(&(y as u64)),
        };
        match (self, operands) {
            (Operation::Constant(bits), []) => long(bits),
            (Operation::FromInt | Operation::Convert | Operation::Same, [x]) => long(*x),
            (Operation::Add, [x, y]) => long(x.wrapping_add(*y)),
            (Operation::Subtract, [x, y]) => long(x.wrapping_sub(*y)),
            (Operation::Multiply, [x, y]) => long(x.wrapping_mul(*y)),
            (Operation::Quotient | Operation::Remainder, [_, 0]) => None,
            (Operation::Quotient, [x, y]) if unsigned => long(((*x as u64) / (*y as u64)) as i64),
            (Operation::Quotient, [x, y]) => long(x.wrapping_div(*y)),
            (Operation::Remainder, [x, y]) if unsigned => long(((*x as u64) % (*y as u64)) as i64),
            (Operation::Remainder, [x, y]) => long(x.wrapping_rem(*y)),
            (Operation::And, [x, y]) => long(x & y),
            (Operation::Or, [x, y]) => long(x | y),
            (Operation::Xor, [x, y]) => long(x ^ y),
            (Operation::Negate, [x]) => long(x.wrapping_neg()),
            (Operation::Not, [x]) => long(!x),
            (Operation::ShiftLeft, [x, y]) => long(x.wrapping_shl((y & 63) as u32)),
            (Operation::ShiftRight, [x, y]) => long(x >> (y & 63)),
            (Operation::ShiftRightUnsigned, [x, y]) => long(((*x as u64) >> (y & 63)) as i64),
            (Operation::Compare(comparison), [x, y]) => {
                let ordering = ordering(*x, *y);
                boolean(match comparison {
                    crate::foreign::Comparison::Equal => ordering.is_eq(),
                    crate::foreign::Comparison::NotEqual => ordering.is_ne(),
                    crate::foreign::Comparison::LessThan => ordering.is_lt(),
                    crate::foreign::Comparison::LessThanOrEqual => ordering.is_le(),
                    crate::foreign::Comparison::GreaterThan
                    | crate::foreign::Comparison::GreaterThanOrUnordered => ordering.is_gt(),
                    crate::foreign::Comparison::GreaterThanOrEqual
                    | crate::foreign::Comparison::GreaterThanOrEqualOrUnordered => ordering.is_ge(),
                })
            }
            (Operation::IsZero, [x]) => boolean(*x == 0),
            (Operation::IsEven, [x]) => boolean(x & 1 == 0),
            (Operation::IsOdd, [x]) => boolean(x & 1 == 1),
            (Operation::IsNegative, [x]) => boolean(!unsigned && *x < 0),
            (Operation::IsPositive, [x]) => boolean(unsigned || *x >= 0),
            (Operation::IsUnsigned, [_]) => boolean(unsigned),
            (Operation::ToInt, [x]) => Some(Int64Value::Int(*x as i32)),
            (Operation::ToNumber, [x]) => {
                Some(Int64Value::Number(if unsigned { *x as u64 as f64 } else { *x as f64 }))
            }
            (Operation::HighBits { unsigned }, [x]) => {
                let high = (x >> 32) as i32;
                Some(Int64Value::Number(if unsigned {
                    f64::from(high as u32)
                } else {
                    f64::from(high)
                }))
            }
            (Operation::LowBits { unsigned }, [x]) => {
                let low = *x as i32;
                Some(Int64Value::Number(if unsigned {
                    f64::from(low as u32)
                } else {
                    f64::from(low)
                }))
            }
            _ => None,
        }
    }
}

/// The constant a Long operation on constant operands evaluates to.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Int64Value {
    /// The bits of a Long of the operation's signedness.
    Long(i64),
    Boolean(bool),
    Int(i32),
    Number(f64),
}

/// purescript-int64 3.0.0's `Data.Int64.Internal` foreigns over `Long`. The
/// ones it does not list (`isLong_`, `numberBitsToInt`, `isWholeNumber_`)
/// take no Long and come from iris-go's package like any library foreign.
pub fn int64_foreign(module: &str, name: &str) -> Option<Int64Foreign> {
    use crate::foreign::Comparison;
    use Int64Operation as Operation;
    if module != "Data.Int64.Internal" {
        return None;
    }
    let inline = |operation| Some(Int64Foreign::Inline(operation));
    let generic = |name: &'static str, arity| {
        Some(Int64Foreign::Runtime {
            signed: name,
            unsigned: name,
            arity,
            effectful: false,
            three_way: false,
        })
    };
    let typed = |signed: &'static str, unsigned: &'static str, arity| {
        Some(Int64Foreign::Runtime { signed, unsigned, arity, effectful: false, three_way: false })
    };
    match name {
        "zero_" | "uzero_" => inline(Operation::Constant(0)),
        "one_" | "uone_" => inline(Operation::Constant(1)),
        "negOne_" | "maxUnsignedValue_" => inline(Operation::Constant(-1)),
        "maxValue_" => inline(Operation::Constant(i64::MAX)),
        "minValue_" => inline(Operation::Constant(i64::MIN)),
        "fromInt_" => inline(Operation::FromInt),
        "unsigned_" => inline(Operation::IsUnsigned),
        "add_" => inline(Operation::Add),
        "subtract_" => inline(Operation::Subtract),
        "multiply_" => inline(Operation::Multiply),
        "negate_" => inline(Operation::Negate),
        "and_" => inline(Operation::And),
        "or_" => inline(Operation::Or),
        "xor_" => inline(Operation::Xor),
        "not_" => inline(Operation::Not),
        "shiftLeft_" => inline(Operation::ShiftLeft),
        "shiftRight_" => inline(Operation::ShiftRight),
        "shiftRightUnsigned_" => inline(Operation::ShiftRightUnsigned),
        "equals_" => inline(Operation::Compare(Comparison::Equal)),
        "notEquals_" => inline(Operation::Compare(Comparison::NotEqual)),
        "lessThan_" => inline(Operation::Compare(Comparison::LessThan)),
        "lessThanOrEqual_" => inline(Operation::Compare(Comparison::LessThanOrEqual)),
        "greaterThan_" => inline(Operation::Compare(Comparison::GreaterThan)),
        "greaterThanOrEqual_" => inline(Operation::Compare(Comparison::GreaterThanOrEqual)),
        "isZero_" => inline(Operation::IsZero),
        "isEven_" => inline(Operation::IsEven),
        "isOdd_" => inline(Operation::IsOdd),
        "isNegative_" => inline(Operation::IsNegative),
        "isPositive_" => inline(Operation::IsPositive),
        "toInt_" => inline(Operation::ToInt),
        "toNumber_" => inline(Operation::ToNumber),
        "getHighBits_" => inline(Operation::HighBits { unsigned: false }),
        "getHighBitsUnsigned_" => inline(Operation::HighBits { unsigned: true }),
        "getLowBits_" => inline(Operation::LowBits { unsigned: false }),
        "getLowBitsUnsigned_" => inline(Operation::LowBits { unsigned: true }),
        "toSigned_" | "toUnsigned_" => inline(Operation::Same),
        "divide_" => inline(Operation::Quotient),
        "modulo_" => inline(Operation::Remainder),
        "compare_" => Some(Int64Foreign::Runtime {
            signed: "Compare_",
            unsigned: "Compare_",
            arity: 2,
            effectful: false,
            three_way: true,
        }),
        "toString_" => generic("ToString_", 2),
        "rotateLeft_" => generic("RotateLeft_", 2),
        "rotateRight_" => generic("RotateRight_", 2),
        "getNumBitsAbs" => generic("GetNumBitsAbs", 1),
        "toBytes_" => generic("ToBytes_", 2),
        "fromBits_" => typed("FromBits_Int64", "FromBits_UInt64", 3),
        "fromBytes_" => typed("FromBytes_Int64", "FromBytes_UInt64", 3),
        "fromBytesLE_" => typed("FromBytesLE_Int64", "FromBytesLE_UInt64", 2),
        "fromBytesBE_" => typed("FromBytesBE_Int64", "FromBytesBE_UInt64", 2),
        "fromNumber_" => typed("FromNumber_Int64", "FromNumber_UInt64", 2),
        "fromValue_" => typed("FromValue_Int64", "FromValue_UInt64", 2),
        "safeReadLong_" => typed("SafeReadLong_Int64", "SafeReadLong_UInt64", 3),
        "fromString_" => Some(Int64Foreign::Runtime {
            signed: "FromString_Int64",
            unsigned: "FromString_UInt64",
            arity: 3,
            effectful: true,
            three_way: false,
        }),
        _ => None,
    }
}

/// What a foreign of purescript-int32's `Data.Int32` does to its `Int32`s, whose Go type the
/// library declares as `type Int32 = int32`: Go's own operators on `int32` wrap at 32 bits as
/// the library's JavaScript does with `| 0` and `Math.imul`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Int32Operation {
    /// `topImpl` and `bottomImpl`.
    Constant(i32),
    /// The low 32 bits of an Int.
    FromInt,
    ToInt,
    ToNumber,
    /// The bits read as unsigned, from 0 to 4294967295.
    ToUnsignedNumber,
    Add,
    Subtract,
    Multiply,
    /// Euclidean, as Int's `div` and `mod`: the remainder is never negative and a zero divisor
    /// gives zero; the lowest Int32 divided by -1 wraps to itself.
    Quotient,
    Remainder,
    And,
    Or,
    Xor,
    /// Shifts and rotations take their count modulo 32, as JavaScript's shifts do.
    ShiftLeft,
    ShiftRight,
    ZeroFillShiftRight,
    RotateLeft,
    Complement,
    /// The number of set bits, an Int.
    PopulationCount,
    Equal,
}

impl Int32Operation {
    pub fn arity(self) -> usize {
        use Int32Operation as Operation;
        match self {
            Operation::Constant(_) => 0,
            Operation::FromInt
            | Operation::ToInt
            | Operation::ToNumber
            | Operation::ToUnsignedNumber
            | Operation::Complement
            | Operation::PopulationCount => 1,
            _ => 2,
        }
    }

    /// The operation on constant operands, in 32-bit two's complement; an Int operand, a shift
    /// count or `fromInt`'s argument, is given as its value. `None` for a result that is not an
    /// integer.
    pub fn evaluate(self, operands: &[i64]) -> Option<i64> {
        use Int32Operation as Operation;
        let bits = |value: i64| value as i32;
        let count = |value: i64| (value & 31) as u32;
        let result = match (self, operands) {
            (Operation::Constant(value), []) => value,
            (Operation::FromInt, [x]) => bits(*x),
            (Operation::ToInt, [x]) => return Some(i64::from(bits(*x))),
            (Operation::Add, [x, y]) => bits(*x).wrapping_add(bits(*y)),
            (Operation::Subtract, [x, y]) => bits(*x).wrapping_sub(bits(*y)),
            (Operation::Multiply, [x, y]) => bits(*x).wrapping_mul(bits(*y)),
            (Operation::Quotient | Operation::Remainder, [_, 0]) => 0,
            (Operation::Quotient, [x, y]) => (bits(*x) as i64).div_euclid(bits(*y) as i64) as i32,
            (Operation::Remainder, [x, y]) => (bits(*x) as i64).rem_euclid(bits(*y) as i64) as i32,
            (Operation::And, [x, y]) => bits(*x) & bits(*y),
            (Operation::Or, [x, y]) => bits(*x) | bits(*y),
            (Operation::Xor, [x, y]) => bits(*x) ^ bits(*y),
            (Operation::ShiftLeft, [x, y]) => bits(*x).wrapping_shl(count(*y)),
            (Operation::ShiftRight, [x, y]) => bits(*x) >> count(*y),
            (Operation::ZeroFillShiftRight, [x, y]) => ((bits(*x) as u32) >> count(*y)) as i32,
            (Operation::RotateLeft, [x, y]) => (bits(*x) as u32).rotate_left(count(*y)) as i32,
            (Operation::Complement, [x]) => !bits(*x),
            (Operation::PopulationCount, [x]) => return Some(i64::from(bits(*x).count_ones())),
            _ => return None,
        };
        Some(i64::from(result))
    }
}

/// purescript-int32's `Data.Int32` foreigns that Go's operators on `int32` implement. The
/// others (`degreeImpl`) are called in the library's Go like any project foreign.
pub fn int32_foreign(module: &str, name: &str) -> Option<Int32Operation> {
    use Int32Operation as Operation;
    if module != "Data.Int32" {
        return None;
    }
    Some(match name {
        "topImpl" => Operation::Constant(i32::MAX),
        "bottomImpl" => Operation::Constant(i32::MIN),
        "fromIntImpl" => Operation::FromInt,
        "toIntImpl" => Operation::ToInt,
        "toNumberImpl" => Operation::ToNumber,
        "toUnsignedNumberImpl" => Operation::ToUnsignedNumber,
        "addImpl" => Operation::Add,
        "subtractImpl" => Operation::Subtract,
        "multiplyImpl" => Operation::Multiply,
        "divideImpl" => Operation::Quotient,
        "moduloImpl" => Operation::Remainder,
        "andImpl" => Operation::And,
        "orImpl" => Operation::Or,
        "xorImpl" => Operation::Xor,
        "shiftLeftImpl" => Operation::ShiftLeft,
        "shiftRightImpl" => Operation::ShiftRight,
        "zeroFillShiftRightImpl" => Operation::ZeroFillShiftRight,
        "rotateLeftImpl" => Operation::RotateLeft,
        "complementImpl" => Operation::Complement,
        "popCountImpl" => Operation::PopulationCount,
        "equalImpl" => Operation::Equal,
        _ => return None,
    })
}
