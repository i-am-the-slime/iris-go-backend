//! Which `Data.Map`s are Go maps: those the program owns along their whole life and only builds,
//! updates and queries by key ([`crate::maps`]), and which are kept in order.
//!
//! A map value goes through the program as a *web*: the locals, parameters and results it is
//! bound to, the map operations that update it, the branches that choose between versions of it,
//! the folds that carry it and the record fields that hold it. A web is a Go map when
//!
//! - every operation on it is one a Go map does ([`MapOperation`]), at a key whose `Ord` is
//!   Go's `==` and sort;
//! - every local it is bound to is used linearly ([`uniqueness::is_unique`]): read by those
//!   operations, then passed on at most once, so that no version is seen after the next one
//!   was made from it in place; a record local is linear in each field that holds a map
//!   ([`uniqueness::is_unique_field`]);
//! - it is made by those operations, or is a fold's seed that the fold then owns.
//!
//! A value has a *slot* for every map it holds: a map has one, a record one for each map its
//! fields hold, in the order of its fields ([`Layout`]), and every slot is a node of a web. A
//! product, a data type of one constructor such as `Tuple`, holds its maps as a record of its
//! fields does, and is that record where it holds Go maps. A sum, a data type of more
//! constructors such as `Maybe`, holds the maps of each constructor's fields in slots that are
//! the same for every value of it ([`sum_fields`]): its constructors hold Go maps in all its
//! values or in none.
//!
//! Anything else a version of the map meets, a function that walks the tree or a value that
//! keeps it, takes the tree: the map's entries are sorted once by key and built into a balanced
//! tree there, a value of its own that nothing writes. Nothing writes or hands on the map after
//! it was converted ([`Ordering`]), so that it is converted at most once on its way. A fold that
//! starts from a tree turns it into a Go map first, and owns that map.
//!
//! A filter or a map of values reads a map and makes another, a web of its own, in the
//! representation of the one it reads; a tree's is a tree, and a Go map's converted where the
//! two webs differ. Where it is the last use of the only version a local holds, it writes the map
//! in place instead, as an `insert` does ([`in_place`]).
//!
//! An operation that asks a Go map for its order, its least or greatest key or the keys next to
//! one, or that walks its values in that order, a fold or `any` and `all`, asks the tree it is
//! converted to. Where a write follows, which the conversion does not
//! allow, the web is kept in order instead: a B-tree that its writes change in place
//! ([`Representation::Ordered`]), which the same linearity makes safe, and that answers those
//! operations itself. So is every web it flows to or from without a conversion, which is the
//! same map there. Its walks into the tree are no sort, its entries being in order already, and
//! it walks its values itself, as an array of them in order: a map that a loop writes and reads
//! in order between its writes is a B-tree changed in place rather than a tree copied on every
//! write, or a Go map sorted on every read.
//!
//! A function's parameters and result are one web for all its callers, so the callers that hand
//! it Go maps call a variant of it made for them ([`callers`]), and the others the function.
//!
//! With `IRIS_GO_EXPLAIN`, the webs also note why each tree is one ([`explain`]).

use std::sync::{Arc, LazyLock, OnceLock};

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::uniqueness::{self, Forced, Scope, Shapes};
use crate::foreign::{Foreign, HandsBack, Iteration, Operator};
use crate::maps::{MapOperation, ObjectOperation};
use crate::monomorphic::traversal::{for_each_child, visit};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, Local,
    LocalId, Pattern, PatternKind, Program, RecordUpdate,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes, RecordField};
use crate::ownership::{self, Summaries};

mod callers;
mod early_reads;
pub(crate) mod explain;
mod in_place;
mod loops;
mod repetition;
mod rewrite;
#[cfg(test)]
mod tests;

pub(crate) use self::callers::HASHED;
use self::callers::Specialised;
use self::explain::{Explained, Explaining, How, Line, Reason, Site, Why};
use self::repetition::{Repetition, RepetitionScope};
use self::rewrite::Rewrite;

/// What the maps' analysis may not make Go maps of.
#[derive(Clone, Copy)]
pub(crate) struct Limits<'a> {
    /// The functions whose maps are trees whatever their callers pass: the map operations that
    /// simplification kept as calls, and no Go map does after all.
    pub(crate) trees: &'a FxHashSet<FunctionId>,
}

/// The maps' analysis of a program: the operations some Go map does, a line for every web when
/// `explaining` ([`explain`]), and the decision itself, which [`choose_hash_maps`] carries out
/// on the same program with the same operations instead of deciding again.
pub(crate) struct Analysis {
    pub(crate) used: FxHashSet<SmolStr>,
    pub(crate) lines: Vec<Line>,
    pub(crate) decision: Option<Decision>,
}

/// The maps of a program as decided: the program with its reads moved early, its in-place
/// copies and its variants, and its webs, ready to be rewritten.
pub(crate) struct Decision {
    program: Program,
    operations: FxHashMap<FunctionId, MapOperation>,
    shapes: FxHashMap<MonotypeId, MapShape>,
    /// The operation each copy that writes in place copies.
    marked: FxHashMap<FunctionId, FunctionId>,
    webs: Decided,
    lines: Vec<Line>,
}

/// The names of the map operations that some Go map does, and, when `explaining`, a line for
/// every web ([`explain`]).
pub(crate) fn operations_used(
    program: &Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    summaries: &Summaries,
    limits: Limits<'_>,
    explaining: Option<&Explaining>,
) -> Analysis {
    if operations.is_empty() {
        return Analysis { used: FxHashSet::default(), lines: vec![], decision: None };
    }
    let mut program = Program { functions: program.functions.clone(), entry: program.entry };
    let prepared = prepare(&mut program, monotypes, operations, summaries);
    let decision = prepared.decide(program, monotypes, summaries, limits, explaining);
    let operations = &decision.operations;
    let decided = &decision.webs;
    // A read of the order of a Go map is a read of the tree it is converted to, unless it is a
    // walk and the only read of its order: then it walks the map's entries sorted, which the
    // tree would have been built from.
    let mut order_reads: FxHashMap<Node, usize> = FxHashMap::default();
    for &(id, node) in &decided.calls {
        if operations[&id].reads_order() {
            *order_reads.entry(decided.root(node)).or_default() += 1;
        }
    }
    let does = |id: &FunctionId, node: Node| match decided.representation(node) {
        Representation::Tree => false,
        Representation::GoMap => {
            let operation = operations[id];
            !operation.reads_order() || operation.walks() && order_reads[&decided.root(node)] == 1
        }
        Representation::Ordered => true,
    };
    // A copy of an operation that writes in place is the operation it copies.
    let original = |id: FunctionId| decision.marked.get(&id).copied().unwrap_or(id);
    let used = decided
        .calls
        .iter()
        .filter(|&&(id, node)| does(&id, node))
        .map(|&(id, _)| decision.program.function(original(id)).name.clone())
        .collect();
    let lines = decision.lines.clone();
    // Without a map shape the maps' rewrite has nothing to do, and decides nothing.
    let decision = (!decision.shapes.is_empty()).then_some(decision);
    Analysis { used, lines, decision }
}

/// Rewrites the program so that the maps that may be Go maps are, and their operations Go map
/// operations; when `explaining`, gives a line for every web ([`explain`]). The `decision` that
/// [`operations_used`] made for this program, with these operations and limits, is carried out
/// as it is.
pub(super) fn choose_hash_maps(
    program: &mut Program,
    monotypes: &mut Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    summaries: &Summaries,
    limits: Limits<'_>,
    explaining: Option<&Explaining>,
    decision: Option<Decision>,
) -> Vec<Line> {
    let decision = match decision {
        Some(decision) => decision,
        None => {
            let prepared = prepare(program, monotypes, operations, summaries);
            if prepared.shapes.is_empty() {
                return vec![];
            }
            let taken = Program { functions: std::mem::take(&mut program.functions), ..*program };
            prepared.decide(taken, monotypes, summaries, limits, explaining)
        }
    };
    let Decision { program: decided, operations, shapes, webs, lines, .. } = decision;
    // The functions move with their program, so that the analysis still finds them.
    *program = decided;
    if webs.native_nodes.is_empty() {
        return lines;
    }
    Rewrite::new(program, monotypes, &operations, &shapes, webs).rewrite();
    lines
}

/// The program's map operations once their reads were moved early and the copies that write in
/// place were made, with their shapes and the summaries of the program as it is then.
struct Prepared {
    operations: FxHashMap<FunctionId, MapOperation>,
    /// The operation each copy that writes in place copies.
    marked: FxHashMap<FunctionId, FunctionId>,
    /// The program's summaries where moving reads or copying operations changed them.
    summaries: Option<Summaries>,
    shapes: FxHashMap<MonotypeId, MapShape>,
}

fn prepare(
    program: &mut Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    summaries: &Summaries,
) -> Prepared {
    let early_summaries = read_early(program, monotypes, operations, summaries);
    let mut operations = operations.clone();
    let summaries_now = early_summaries.as_ref().unwrap_or(summaries);
    let marked = in_place::mark_in_place(program, monotypes, &mut operations, summaries_now);
    let summaries = match marked.is_empty() {
        true => early_summaries,
        false => Some(Summaries::analyse(program, monotypes, &operations)),
    };
    let shapes = map_shapes(program, monotypes, &operations);
    Prepared { operations, marked, summaries, shapes }
}

impl Prepared {
    /// Decides the maps of the prepared program, adding the variants some callers call.
    fn decide(
        self,
        program: Program,
        monotypes: &Monotypes,
        summaries: &Summaries,
        limits: Limits<'_>,
        explaining: Option<&Explaining>,
    ) -> Decision {
        let summaries = self.summaries.as_ref().unwrap_or(summaries);
        let operations = &self.operations;
        let shapes = &self.shapes;
        let specialised = callers::specialise(
            &program, monotypes, operations, shapes, summaries, limits, explaining,
        );
        let (program, webs) = match specialised {
            Specialised::Unchanged(decided) => (program, decided),
            Specialised::Variants(specialised, decided) => (specialised, decided),
        };
        let marked = self.marked;
        let original = |id: FunctionId| marked.get(&id).copied().unwrap_or(id);
        let lines = match explaining {
            Some(explaining) => webs.lines(&program, monotypes, &original, explaining),
            None => vec![],
        };
        let (operations, shapes) = (self.operations, self.shapes);
        Decision { program, operations, shapes, marked, webs, lines }
    }
}

/// Moves the reads of maps' old versions before the writes that follow them ([`early_reads`]);
/// the summaries of the program as it is then, where any read moved.
fn read_early(
    program: &mut Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    summaries: &Summaries,
) -> Option<Summaries> {
    let shapes = map_shapes(program, monotypes, operations);
    if shapes.is_empty() {
        return None;
    }
    let readers = readers(program, monotypes, operations, &shapes, summaries);
    early_reads::read_before_writes(program, monotypes, operations, &shapes, &readers, summaries)
        .then(|| Summaries::analyse(program, monotypes, operations))
}

/// What the program's map values do, as found and decided, and what they could be with
/// variants ([`Hopes`]).
fn analyse_hopefully(
    program: &Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    shapes: &FxHashMap<MonotypeId, MapShape>,
    summaries: &Summaries,
    trees: &FxHashSet<FunctionId>,
    explaining: Option<&Explaining>,
) -> (Decided, Hopes) {
    let readers = readers(program, monotypes, operations, shapes, summaries);
    let repetition = OnceLock::new();
    let mut found =
        Webs::new(program, monotypes, operations, shapes, &readers, &repetition, explaining);
    found.trees = trees;
    found.find();
    let kept_in_order = |mut finder: Webs| {
        let calls = finder.settle(Hope::Calls).tree;
        finder.could_take = calls.clone();
        let hopes = Hopes { results: finder.settle(Hope::Results).tree, calls };
        (finder.decide(), hopes)
    };
    with_walks_as_trees(operations, found, kept_in_order)
}

/// The webs decided with the walks of the maps a write follows kept in order, or, where that
/// leaves no more writes to Go maps or maps kept in order, decided again with them trees: a Go
/// map that only its walks ask to keep in order is walked once it is built, and converted there.
fn with_walks_as_trees<'p, Found: Send>(
    operations: &FxHashMap<FunctionId, MapOperation>,
    found: Webs<'p>,
    kept_in_order: impl FnOnce(Webs<'p>) -> (Decided, Found) + Send,
) -> (Decided, Found) {
    if !operations.values().any(|operation| operation.walks()) {
        return kept_in_order(found);
    }
    let mut walked_as_trees = found.clone();
    walked_as_trees.walks_kept_in_order = false;
    let ((kept_in_order, found), trees) =
        rayon::join(|| kept_in_order(found), || walked_as_trees.decide());
    let native_writes = |decided: &Decided| {
        let writes = decided.calls.iter().filter(|&&(id, node)| {
            !operations[&id].reads() && decided.representation(node).is_native()
        });
        writes.count()
    };
    match native_writes(&kept_in_order) > native_writes(&trees) {
        true => (kept_in_order, found),
        false => (trees, found),
    }
}

/// What the program's map values do, as found and decided.
fn analyse(
    program: &Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    shapes: &FxHashMap<MonotypeId, MapShape>,
    summaries: &Summaries,
    trees: &FxHashSet<FunctionId>,
    explaining: Option<&Explaining>,
) -> Decided {
    let readers = readers(program, monotypes, operations, shapes, summaries);
    let repetition = OnceLock::new();
    let mut found =
        Webs::new(program, monotypes, operations, shapes, &readers, &repetition, explaining);
    found.trees = trees;
    found.find();
    let (decided, ()) = with_walks_as_trees(operations, found, |finder| (finder.decide(), ()));
    decided
}

/// The key and value of a map type that some map operation works on.
#[derive(Clone, Copy)]
struct MapShape {
    key: MonotypeId,
    value: MonotypeId,
    object: bool,
    array: bool,
}

fn map_shapes(
    program: &Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
) -> FxHashMap<MonotypeId, MapShape> {
    let mut keys: FxHashMap<MonotypeId, MonotypeId> = FxHashMap::default();
    let mut values: FxHashMap<MonotypeId, MonotypeId> = FxHashMap::default();
    // The maps that `map` makes of others: the key of each is the key of the other.
    let mut mapped: Vec<(MonotypeId, MonotypeId)> = vec![];
    for (&id, &operation) in operations {
        let function = program.function(id);
        let new = operation.walks() || operation.copies();
        // A set's operations take their arguments one at a time, as `Data.Set` coerces the map's.
        let unsaturated = function.parameters.len() < operation.arity();
        if unsaturated || new && function.parameters.len() != operation.arity() {
            continue;
        }
        let map = match operation.map_position() {
            Some(position) => function.parameters[position].monotype,
            None => function.result,
        };
        let parameter = |index: usize| function.parameters[index].monotype;
        match operation {
            MapOperation::Singleton | MapOperation::Insert => {
                keys.insert(map, parameter(0));
                values.insert(map, parameter(1));
            }
            MapOperation::InsertWith => {
                keys.insert(map, parameter(1));
                values.insert(map, parameter(2));
            }
            MapOperation::Delete
            | MapOperation::Lookup
            | MapOperation::Member
            | MapOperation::LookupLE
            | MapOperation::LookupLT
            | MapOperation::LookupGE
            | MapOperation::LookupGT => {
                keys.insert(map, parameter(0));
            }
            MapOperation::Alter | MapOperation::Update => {
                keys.insert(map, parameter(1));
                let changed = monotypes.function_parts(parameter(0)).map(|(changed, _)| changed);
                let value = match (operation, changed.map(|changed| monotypes.get(changed))) {
                    (MapOperation::Update, _) => changed,
                    (_, Some(Monotype::Data(maybe))) => {
                        option_fields(monotypes, maybe).and_then(|(_, fields)| match fields[..] {
                            [value] => Some(value),
                            _ => None,
                        })
                    }
                    _ => None,
                };
                if let Some(value) = value {
                    values.insert(map, value);
                }
            }
            MapOperation::Map | MapOperation::MapWithKey => {
                let mapped_value =
                    monotypes.function_parts(parameter(0)).and_then(|(_, rest)| match operation {
                        MapOperation::Map => Some(rest),
                        _ => monotypes.function_parts(rest).map(|(_, value)| value),
                    });
                if let Some(value) = mapped_value {
                    values.insert(function.result, value);
                    mapped.push((map, function.result));
                }
            }
            MapOperation::Empty
            | MapOperation::Size
            | MapOperation::IsEmpty
            | MapOperation::Difference
            | MapOperation::UnionWith
            | MapOperation::UnionWithInPlace
            | MapOperation::IntersectionWith
            | MapOperation::SetUnion
            | MapOperation::SetUnionInPlace
            | MapOperation::SetIntersection
            | MapOperation::FindMin
            | MapOperation::FindMax
            | MapOperation::AscendingEntries
            | MapOperation::FoldLeft
            | MapOperation::FoldRight
            | MapOperation::FoldLeftWithKey
            | MapOperation::FoldRightWithKey
            | MapOperation::SetFoldLeft
            | MapOperation::SetFoldRight
            | MapOperation::Any
            | MapOperation::All
            | MapOperation::Filter
            | MapOperation::FilterWithKey
            | MapOperation::FilterKeys
            | MapOperation::FilterInPlace
            | MapOperation::FilterWithKeyInPlace
            | MapOperation::FilterKeysInPlace
            | MapOperation::MapInPlace
            | MapOperation::MapWithKeyInPlace => {}
        }
    }
    while mapped.iter().any(|(from, to)| keys.contains_key(from) && !keys.contains_key(to)) {
        for &(from, to) in &mapped {
            if let Some(&key) = keys.get(&from) {
                keys.entry(to).or_insert(key);
            }
        }
    }
    let objects = written_objects(program, monotypes, &mut keys, &mut values);
    let shapes = keys.into_iter().filter_map(|(map, key)| {
        let (value, object) = (*values.get(&map)?, objects.contains(&map));
        Some((map, MapShape { key, value, object, array: false }))
    });
    let mut shapes: FxHashMap<MonotypeId, MapShape> = shapes.collect();
    shapes.extend(knotted_arrays(monotypes));
    shapes
}

fn knotted_arrays(monotypes: &Monotypes) -> Vec<(MonotypeId, MapShape)> {
    let unfoldings = Layouts::new(monotypes).unfoldings;
    let mut arrays = vec![];
    for &unfolding in unfoldings.values() {
        let Monotype::Record(fields) = monotypes.get(unfolding) else { continue };
        for field in fields.iter() {
            if let Monotype::Array(element) | Monotype::FixedArray(_, element) =
                *monotypes.get(field.monotype)
            {
                let shape = MapShape { key: element, value: element, object: false, array: true };
                arrays.push((field.monotype, shape));
            }
        }
    }
    arrays
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ArrayOperation {
    Index,
    Length,
    Updated,
}

impl ArrayOperation {
    fn of(foreign: &Foreign, arguments: &[Expression]) -> Option<ArrayOperation> {
        let (operation, arity) = match foreign {
            Foreign::Operator(Operator::ArrayIndex) => (ArrayOperation::Index, 2),
            Foreign::Operator(Operator::ArrayLength) => (ArrayOperation::Length, 1),
            Foreign::ArrayUpdated => (ArrayOperation::Updated, 3),
            _ => return None,
        };
        (arguments.len() == arity).then_some(operation)
    }

    fn array_position(self) -> usize {
        match self {
            ArrayOperation::Index | ArrayOperation::Length => 0,
            ArrayOperation::Updated => 2,
        }
    }

    fn reads(self) -> bool {
        self != ArrayOperation::Updated
    }

    fn reads_entries(self) -> bool {
        self == ArrayOperation::Index
    }
}

fn written_objects(
    program: &Program,
    monotypes: &Monotypes,
    keys: &mut FxHashMap<MonotypeId, MonotypeId>,
    values: &mut FxHashMap<MonotypeId, MonotypeId>,
) -> FxHashSet<MonotypeId> {
    let mut objects = FxHashSet::default();
    if !monotypes.ids().any(|id| matches!(monotypes.get(id), Monotype::Object(_))) {
        return objects;
    }
    for function in &program.functions {
        visit(&function.body, &mut |expression| {
            let ExpressionKind::Foreign { foreign, arguments } = &expression.kind else { return };
            let operation = ObjectOperation::of(foreign, arguments);
            if let Some(ObjectOperation::Insert | ObjectOperation::Poke) = operation {
                let map = arguments[2].monotype;
                keys.insert(map, arguments[0].monotype);
                values.insert(map, arguments[1].monotype);
                objects.insert(map);
            }
        });
    }
    objects
}

/// The slots of a type's values: one for a map, the slots of each field for a record, in the
/// order of its fields, and none for anything else.
#[derive(Default)]
struct Layout {
    width: usize,
    /// The record fields that have slots.
    fields: Vec<FieldSlots>,
    /// The labels that lead to each slot's map.
    paths: Vec<Vec<SmolStr>>,
    objects: Vec<bool>,
    knots: Vec<Option<Knot>>,
    maps: Vec<MonotypeId>,
}

struct FieldSlots {
    label: SmolStr,
    monotype: MonotypeId,
    start: usize,
    width: usize,
}

impl Layout {
    fn field(&self, label: &str) -> Option<&FieldSlots> {
        self.fields.iter().find(|field| field.label == label)
    }

    fn is_knotted(&self) -> bool {
        self.knots.iter().all(Option::is_some)
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct Knot {
    unfolding: MonotypeId,
    slot: usize,
}

/// The layouts of the types met, made at first need.
///
/// A type met again while its layout is being made has no slots there, so the layout of a type
/// on such a cycle depends on which of the cycle's types is being made: `Maybe Tree` on its own
/// has the slots of a `Tree`, inside the record of a `Tree` none. A type's layout is the one it
/// has on its own, made while nothing else is; one whose making met a type being made is kept
/// for that alone and made again inside another type, while the layout of a type on no cycle
/// is the same everywhere and kept for every use. Kept from inside a cycle, or used there, a
/// layout would make the slots of a value depend on the order the types are met in: the record
/// of a `Tree` built inside a `Just` had two slots, `left` and `named`, where the `Tree` it is
/// stored as has one.
#[derive(Clone)]
struct Layouts {
    /// Each layout made, and whether it holds everywhere rather than for its type on its own.
    known: FxHashMap<MonotypeId, (Arc<Layout>, bool)>,
    /// The types whose layouts are being made, so that a type that holds itself has no slots.
    visiting: FxHashSet<MonotypeId>,
    /// Whether the layout being made met a type being made.
    cut: bool,
    pub(super) unfoldings: Arc<FxHashMap<MonotypeId, MonotypeId>>,
}

/// The labels a product's fields have where it holds Go maps and is a record.
const PRODUCT_LABELS: &[&str] = &[
    "first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth", "tenth",
];

/// The fields of a record, or of a product, a data type of one constructor, as the record a
/// product is where it holds Go maps: its fields labelled by their order.
fn fields_of(monotypes: &Monotypes, monotype: MonotypeId) -> Option<Arc<[RecordField]>> {
    match monotypes.get(monotype) {
        Monotype::Record(fields) => Some(Arc::clone(fields)),
        Monotype::Data(data) => {
            let fields = product_fields(monotypes, data)?;
            Some(labelled(&fields))
        }
        _ => None,
    }
}

fn labelled(fields: &[MonotypeId]) -> Arc<[RecordField]> {
    let labelled = fields
        .iter()
        .zip(PRODUCT_LABELS)
        .map(|(&monotype, &label)| RecordField { label: SmolStr::new_static(label), monotype });
    labelled.collect()
}

/// The fields of a data type of one constructor, of a few fields, that nothing refutes.
fn product_fields(monotypes: &Monotypes, data: &DataType) -> Option<Vec<MonotypeId>> {
    let constructors = monotypes.known_constructors(data)?;
    let [constructor] = &constructors[..] else { return None };
    let count = constructor.fields.len();
    let fits = !constructor.refuted && count > 0 && count <= PRODUCT_LABELS.len();
    fits.then(|| constructor.fields.clone())
}

/// The fields of a sum, a data type of more than one constructor that nothing refutes and that
/// holds no value of itself, each labelled by its constructor and its place ([`sum_label`]).
///
/// A sum is retyped as a whole: its constructors hold Go maps for every value of it or for none,
/// so each of its slots is a [`Knot`] of its own, unless the map is one of a knot already.
fn sum_fields(
    monotypes: &Monotypes,
    monotype: MonotypeId,
    data: &DataType,
) -> Option<Arc<[RecordField]>> {
    if monotypes.variant_row(data).is_some() || monotypes.exists_family(data).is_some() {
        return None;
    }
    let constructors = monotypes.known_constructors(data)?;
    if constructors.len() < 2 || constructors.iter().any(|constructor| constructor.refuted) {
        return None;
    }
    let mut fields = constructors.iter().flat_map(|constructor| constructor.fields.iter());
    let holds_itself = fields.any(|&field| {
        field == monotype
            || matches!(
                monotypes.get(field),
                Monotype::Data(inner) | Monotype::Recursive(inner) if inner == data
            )
    });
    if holds_itself {
        return None;
    }
    let labelled = constructors.iter().enumerate().flat_map(|(index, constructor)| {
        let fields = constructor.fields.iter().enumerate();
        fields.map(move |(position, &monotype)| RecordField {
            label: sum_label(index, position),
            monotype,
        })
    });
    Some(labelled.collect())
}

/// The label of the slots of a sum's constructor's field.
fn sum_label(constructor: usize, position: usize) -> SmolStr {
    SmolStr::new(format!("{constructor}.{position}"))
}

/// Whether a knot is one of a sum's slots, rather than of a recursive type's unfolding.
fn is_sum_knot(knot: Knot, unfoldings: &FxHashMap<MonotypeId, MonotypeId>) -> bool {
    !unfoldings.contains_key(&knot.unfolding)
}

fn option_fields(monotypes: &Monotypes, data: &DataType) -> Option<(usize, Vec<MonotypeId>)> {
    let constructors = monotypes.known_constructors(data)?;
    if constructors.len() < 2 || constructors.iter().any(|constructor| constructor.refuted) {
        return None;
    }
    let holding = constructors.iter().enumerate();
    let mut holding = holding.filter(|(_, constructor)| !constructor.fields.is_empty());
    let (index, constructor) = holding.next()?;
    let fits = holding.next().is_none() && constructor.fields.len() <= PRODUCT_LABELS.len();
    fits.then(|| (index, constructor.fields.clone()))
}

impl Layouts {
    fn new(monotypes: &Monotypes) -> Layouts {
        let mut unfoldings = FxHashMap::default();
        for id in monotypes.ids() {
            let Monotype::Recursive(data) = monotypes.get(id) else { continue };
            let Some(unfolding) = monotypes.unfolded(data) else { continue };
            if matches!(monotypes.get(unfolding), Monotype::Record(_)) {
                unfoldings.insert(id, unfolding);
                unfoldings.insert(unfolding, unfolding);
            }
        }
        Layouts::with_unfoldings(Arc::new(unfoldings))
    }

    fn sharing_unfoldings(&self) -> Layouts {
        Layouts::with_unfoldings(Arc::clone(&self.unfoldings))
    }

    fn with_unfoldings(unfoldings: Arc<FxHashMap<MonotypeId, MonotypeId>>) -> Layouts {
        let (known, visiting) = (FxHashMap::default(), FxHashSet::default());
        Layouts { known, visiting, cut: false, unfoldings }
    }

    fn holds_maps(
        &mut self,
        known: &Layouts,
        monotypes: &Monotypes,
        shapes: &FxHashMap<MonotypeId, MapShape>,
        monotype: MonotypeId,
    ) -> bool {
        match known.known.get(&monotype) {
            Some((layout, _)) => layout.width > 0,
            None => self.layout(monotypes, shapes, monotype).width > 0,
        }
    }

    fn layout(
        &mut self,
        monotypes: &Monotypes,
        shapes: &FxHashMap<MonotypeId, MapShape>,
        monotype: MonotypeId,
    ) -> Arc<Layout> {
        if let Some((layout, everywhere)) = self.known.get(&monotype)
            && (*everywhere || self.visiting.is_empty())
        {
            return Arc::clone(layout);
        }
        let outer_cut = std::mem::replace(&mut self.cut, false);
        let layout = if let Some(shape) = shapes.get(&monotype) {
            let objects = vec![shape.object];
            let (paths, knots, maps) = (vec![vec![]], vec![None], vec![monotype]);
            Layout { width: 1, fields: vec![], paths, objects, knots, maps }
        } else if let Some(&unfolding) = self.unfoldings.get(&monotype) {
            let Some(fields) = fields_of(monotypes, unfolding) else {
                unreachable!("invariant violated: an unfolding that is no record")
            };
            let mut layout = self.fields(monotypes, shapes, unfolding, &fields);
            layout.knots = (0..layout.width).map(|slot| Some(Knot { unfolding, slot })).collect();
            layout
        } else if let Some(fields) = fields_of(monotypes, monotype) {
            self.fields(monotypes, shapes, monotype, &fields)
        } else if let Monotype::Data(data) = monotypes.get(monotype)
            && let Some(fields) = sum_fields(monotypes, monotype, data)
        {
            let mut layout = self.fields(monotypes, shapes, monotype, &fields);
            for (slot, knot) in layout.knots.iter_mut().enumerate() {
                knot.get_or_insert(Knot { unfolding: monotype, slot });
            }
            layout
        } else {
            Layout::default()
        };
        let layout = Arc::new(layout);
        let everywhere = !self.cut;
        self.cut |= outer_cut;
        if everywhere || self.visiting.is_empty() {
            self.known.insert(monotype, (Arc::clone(&layout), everywhere));
        }
        layout
    }

    fn fields(
        &mut self,
        monotypes: &Monotypes,
        shapes: &FxHashMap<MonotypeId, MapShape>,
        monotype: MonotypeId,
        record: &[RecordField],
    ) -> Layout {
        if !self.visiting.insert(monotype) {
            self.cut = true;
            return Layout::default();
        }
        let mut layout = Layout::default();
        for field in record {
            let inner = self.layout(monotypes, shapes, field.monotype);
            for path in &inner.paths {
                let mut labels = vec![field.label.clone()];
                labels.extend(path.iter().cloned());
                layout.paths.push(labels);
            }
            layout.objects.extend(inner.objects.iter().copied());
            layout.knots.extend(inner.knots.iter().copied());
            layout.maps.extend(inner.maps.iter().copied());
            if inner.width > 0 {
                let label = field.label.clone();
                let (monotype, start) = (field.monotype, layout.width);
                layout.fields.push(FieldSlots { label, monotype, start, width: inner.width });
                layout.width += inner.width;
            }
        }
        self.visiting.remove(&monotype);
        layout
    }
}

/// A place a map value is bound to or made at.
type Node = usize;

/// The nodes of a value's slots ([`Layout`]).
type Slots = Vec<Node>;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Flow {
    /// A map stored in a record field or read from one.
    Argument,
    /// An argument to a function's parameter.
    Call,
    /// A function's result to its call.
    Result,
    /// A fold's seed, to the accumulator the fold owns.
    Seed,
    /// The other map of a union, whose entries it adds to the map it writes
    /// ([`MapOperation::walks_other`]): read as it is, a web of its own, unless the map it is
    /// added to is a tree, whose union takes a tree.
    Merged,
}

#[derive(Clone)]
struct SoftEdge {
    from: Slots,
    to: Slots,
    flow: Flow,
    at: At,
    /// The function the edge is in, when explaining.
    function: Option<FunctionId>,
}

/// The code a local is used in, by address.
#[derive(Clone, Copy)]
enum ScopeAt {
    Expression(At),
    Run(At),
    Guarded(usize),
}

impl ScopeAt {
    fn of(scope: Scope<'_>) -> ScopeAt {
        match scope {
            Scope::Expression(expression) => ScopeAt::Expression(At::of(expression)),
            Scope::Run(expression) => ScopeAt::Run(At::of(expression)),
            Scope::Guarded(guarded) => ScopeAt::Guarded(std::ptr::from_ref(guarded) as usize),
        }
    }

    /// SAFETY of the pointers: the program is borrowed for the whole analysis.
    fn scope<'p>(self) -> Scope<'p> {
        match self {
            ScopeAt::Expression(expression) => Scope::Expression(unsafe { &*expression.pointer() }),
            ScopeAt::Run(expression) => Scope::Run(unsafe { &*expression.pointer() }),
            ScopeAt::Guarded(guarded) => Scope::Guarded(unsafe { &*(guarded as *const Guarded) }),
        }
    }
}

#[derive(Clone, Copy)]
enum FoldStep<'p> {
    Lambda { parameters: &'p [Local], body: &'p Expression },
    Applied { function: FunctionId, applied: &'p [Expression] },
}

#[derive(Default)]
struct Fixed {
    handing: Vec<(Node, Vec<Node>)>,
    pairs: Vec<(Node, Node)>,
    edge_pairs: Vec<usize>,
    ends: FxHashMap<At, End>,
}

type End = (Option<usize>, Option<usize>, bool);

#[derive(Clone)]
struct Unchecked<'p> {
    slots: Vec<Node>,
    local: &'p Local,
    scope: Scope<'p>,
    current: Option<FunctionId>,
}

/// A local that the slots of a map, or of a record's field, are bound to, which must use them
/// linearly.
#[derive(Clone)]
struct Linear {
    node: Node,
    local: LocalId,
    path: Vec<SmolStr>,
    scope: ScopeAt,
}

/// What the program does with its map values, as webs of nodes.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) struct At(usize);

impl At {
    pub(crate) fn of(expression: &Expression) -> At {
        At(std::ptr::from_ref(expression) as usize)
    }

    pub(crate) fn pointer(self) -> *const Expression {
        self.0 as *const Expression
    }
}

#[derive(Clone)]
struct Webs<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    operations: &'p FxHashMap<FunctionId, MapOperation>,
    /// The functions whose maps are trees whatever their callers pass ([`Limits::trees`]).
    trees: &'p FxHashSet<FunctionId>,
    shapes: &'p FxHashMap<MonotypeId, MapShape>,
    readers: &'p Readers,
    layouts: Layouts,
    parents: Vec<Node>,
    /// Whether the node must be a tree: it is made or used in a way only the tree does.
    tree: Vec<bool>,
    objects: Vec<bool>,
    arrays: Vec<bool>,
    locals: FxHashMap<LocalId, Slots>,
    results: FxHashMap<FunctionId, Slots>,
    /// The slots of every expression whose type has some.
    expressions: FxHashMap<At, Slots>,
    /// The expressions whose value, with its maps, goes somewhere only a tree may go.
    escapes: Vec<(Slots, At)>,
    soft: Vec<SoftEdge>,
    /// The nodes that a map operation reads or writes.
    operated: Vec<Node>,
    /// The nodes that an operation writes in place, where they are Go maps.
    written: Vec<Node>,
    /// The nodes of locals that do not use their maps linearly, each with why, and with the
    /// hand-overs that copies of the map would make linear, if there are such: trees, unless
    /// their webs are never written ([`Webs::frozen_webs`]) or those copies are made.
    nonlinear: Vec<(Node, Why, Option<Vec<At>>)>,
    /// What code runs repeatedly, once a hand-over is to be copied ([`Webs::copied_hand_overs`]).
    repetition: &'p OnceLock<Repetition>,
    /// The roots of the webs that are never written ([`Webs::frozen_webs`]), once found.
    frozen: FxHashSet<Node>,
    /// The nodes of the maps that folds' steps close over ([`Webs::captured`]), each with why.
    captured: Vec<(Node, Why)>,
    /// The lookups and membership tests of a map, each with the node of the map, the call and
    /// how many lookups a sort of the map costs as much as: what a Go map hashes where a tree
    /// compares down a path ([`Webs::sorted_again`]).
    lookups: Vec<(Node, At, usize)>,
    /// The nodes that a map operation reads the order of, each with the map's expression there.
    ordering: Vec<(Node, At)>,
    /// The nodes that an operation reads the order of other than by walking the map's values.
    searched: Vec<Node>,
    /// The maps' expressions where an operation walks their values, which a Go map that is
    /// read in order nowhere else walks sorted rather than as the tree.
    walked_at: FxHashSet<At>,
    /// Whether a Go map whose values are walked where a write follows is kept in order, or a
    /// tree: the first spares the tree's copies of a map a loop writes, the second keeps the Go
    /// map's own lookups for one that is walked only once it is built ([`analyse`]).
    walks_kept_in_order: bool,
    /// The webs kept in order, by their roots: those that a write follows a read of their order
    /// in, which a conversion there would not allow.
    ordered_roots: FxHashSet<Node>,
    linear: Vec<Linear>,
    unchecked: Vec<Unchecked<'p>>,
    fixed: Option<Arc<Fixed>>,
    /// The map operations the program calls, each with the node of the map it works on.
    calls: Vec<(FunctionId, Node)>,
    /// The calls of the program's own functions with all their parameters.
    sites: Vec<CallSite>,
    site_of: FxHashMap<At, usize>,
    /// Whether each web is a tree under [`Hope::Calls`], once that is settled.
    could_take: Vec<bool>,
    /// The seeds of folds that closures read off maps they close over ([`Decided::copies`]).
    copies: FxHashSet<At>,
    record_seeds: Vec<(At, MonotypeId, Slots)>,
    knots: FxHashMap<Knot, Node>,
    built_anew: FxHashSet<FunctionId>,
    tying: bool,
    /// Whether the sum being found is read out of a map only to be read ([`Webs::borrows`]).
    borrowing: Option<(At, MonotypeId)>,
    handing: Vec<(Node, MonotypeId)>,
    bound_steps: FxHashMap<LocalId, &'p Expression>,
    /// The node of the map each filter or map of values makes ([`Webs::copy_of`]), by its call.
    copied: FxHashMap<At, Node>,
    /// The node of the map each copy reads, with the node of the map it makes.
    copy_nodes: Vec<(Node, Node)>,
    /// The node of the map each fold of a map walks, with the slots of its accumulator, which
    /// only a walk of a Go map hands on as Go maps ([`Webs::walk_fold`]).
    walked: Vec<(Node, Slots, Why)>,
    /// What a compilation that explains its maps knows, if it does ([`explain`]).
    explaining: Option<&'p Explaining>,
    /// The function being found, while explaining.
    current: Option<FunctionId>,
    /// Why each tree is one, by its root, while explaining.
    cause: Vec<Why>,
    /// The PureScript names of the locals that hold maps, while explaining.
    local_names: FxHashMap<LocalId, SmolStr>,
    /// The function each expression with slots is in, while explaining.
    expression_functions: FxHashMap<At, FunctionId>,
    /// Each map operation the program calls, where it is, while explaining.
    /// The one tree web of each map type that has no [`MapShape`], while explaining.
    unshaped: FxHashMap<MonotypeId, Node>,
    web_sites: Vec<WebSite>,
    /// The parameters whose maps their function's loop owns ([`loops`]), by function and position.
    owned_by_loops: Arc<loops::LoopOwners>,
    /// The function being found.
    finding: Option<FunctionId>,
    /// The arguments that hand a loop the map it owns and keeps ([`loops`]): converted there once,
    /// whether or not the call runs repeatedly, as the loop's writes repay it. A loop that hands
    /// its map back is no such entry: where it is entered repeatedly, as the turns of another loop
    /// that keeps the tree, the map would be converted in and back out on every turn, and it is
    /// refused there like any conversion in a loop.
    loop_entries: FxHashSet<At>,
}

/// A map operation's call, as the line of its web names it ([`explain`]).
#[derive(Clone)]
struct WebSite {
    node: Node,
    /// The map operation's function, or the name of an array's or object's operation.
    operation: Result<FunctionId, SmolStr>,
    map: MonotypeId,
    site: Site,
}

/// Which calls are taken to hand on no trees, as if each called the variant of its function
/// made for what it passes ([`callers`]).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Hope {
    None,
    /// No call's result is a tree when the call hands its callee a Go map that the callee could
    /// take ([`Hope::Calls`]): a variant made for it could give Go maps back.
    Results,
    /// No parameter or result is a tree but by what its function does itself.
    Calls,
}

/// The webs as they would be under each [`Hope`]: whether each node is a tree.
pub(super) struct Hopes {
    results: Vec<bool>,
    calls: Vec<bool>,
}

/// A call of one of the program's functions with all its parameters: the slots of each
/// argument that hands its maps to the parameter.
#[derive(Clone)]
pub(super) struct CallSite {
    pub(super) call: At,
    pub(super) callee: FunctionId,
    pub(super) arguments: Vec<Option<Slots>>,
    /// Each node of the arguments with the node of the parameter it is handed to.
    handed: Vec<(Node, Node)>,
}

/// Whether each slot of a value is a Go map or a map kept in order, rather than the tree.
type Natives = Vec<bool>;

/// What a map is in Go.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
enum Representation {
    /// The persistent balanced tree of `Data.Map`.
    Tree,
    /// A Go `map[K]V`.
    GoMap,
    /// A B-tree that it changes in place, for a map that is asked for its order.
    Ordered,
}

impl Representation {
    fn is_native(self) -> bool {
        self != Representation::Tree
    }
}

/// The representation of each slot of a value.
type Representations = Vec<Representation>;

/// A value that changes representation where it is: from the representation of its slots to
/// another.
struct Conversion {
    from: Representations,
    to: Representations,
}

/// The webs that are Go maps or maps kept in order, and where values change representation.
struct Decided {
    native_nodes: FxHashSet<Node>,
    /// The roots of the native webs that are kept in order.
    ordered_nodes: FxHashSet<Node>,
    expressions: FxHashMap<At, Slots>,
    locals: FxHashMap<LocalId, Slots>,
    results: FxHashMap<FunctionId, Slots>,
    conversions: FxHashMap<At, Conversion>,
    parents: Vec<Node>,
    calls: Vec<(FunctionId, Node)>,
    sites: Vec<CallSite>,
    /// The seeds of folds that a closure reads off a map it closes over, which the fold copies.
    copies: FxHashSet<At>,
    knots: FxHashMap<Knot, Node>,
    built_anew: FxHashSet<FunctionId>,
    /// Why each tree is one, by its root, when explaining.
    why: Vec<Why>,
    web_sites: Vec<WebSite>,
}

impl Decided {
    fn root(&self, mut node: Node) -> Node {
        while self.parents[node] != node {
            node = self.parents[node];
        }
        node
    }

    fn is_native(&self, node: Node) -> bool {
        self.native_nodes.contains(&self.root(node))
    }

    fn natives(&self, slots: &[Node]) -> Natives {
        slots.iter().map(|&node| self.is_native(node)).collect()
    }

    fn representation(&self, node: Node) -> Representation {
        let root = self.root(node);
        if !self.native_nodes.contains(&root) {
            Representation::Tree
        } else if self.ordered_nodes.contains(&root) {
            Representation::Ordered
        } else {
            Representation::GoMap
        }
    }

    fn representations(&self, slots: &[Node]) -> Representations {
        slots.iter().map(|&node| self.representation(node)).collect()
    }
}

/// No functions, for webs that leave every function's maps to its callers.
static NO_FUNCTIONS: LazyLock<FxHashSet<FunctionId>> = LazyLock::new(FxHashSet::default);

impl<'p> Webs<'p> {
    fn new(
        program: &'p Program,
        monotypes: &'p Monotypes,
        operations: &'p FxHashMap<FunctionId, MapOperation>,
        shapes: &'p FxHashMap<MonotypeId, MapShape>,
        readers: &'p Readers,
        repetition: &'p OnceLock<Repetition>,
        explaining: Option<&'p Explaining>,
    ) -> Webs<'p> {
        Webs {
            program,
            monotypes,
            operations,
            trees: &NO_FUNCTIONS,
            shapes,
            readers,
            layouts: Layouts::new(monotypes),
            parents: vec![],
            tree: vec![],
            objects: vec![],
            arrays: vec![],
            locals: FxHashMap::default(),
            results: FxHashMap::default(),
            expressions: FxHashMap::default(),
            escapes: vec![],
            soft: vec![],
            operated: vec![],
            written: vec![],
            nonlinear: vec![],
            repetition,
            frozen: FxHashSet::default(),
            captured: vec![],
            lookups: vec![],
            ordering: vec![],
            searched: vec![],
            walked_at: FxHashSet::default(),
            walks_kept_in_order: true,
            ordered_roots: FxHashSet::default(),
            linear: vec![],
            unchecked: vec![],
            fixed: None,
            calls: vec![],
            sites: vec![],
            site_of: FxHashMap::default(),
            could_take: vec![],
            copies: FxHashSet::default(),
            record_seeds: vec![],
            knots: FxHashMap::default(),
            built_anew: FxHashSet::default(),
            tying: true,
            borrowing: None,
            handing: vec![],
            bound_steps: FxHashMap::default(),
            copied: FxHashMap::default(),
            copy_nodes: vec![],
            walked: vec![],
            explaining,
            current: None,
            cause: vec![],
            local_names: FxHashMap::default(),
            expression_functions: FxHashMap::default(),
            web_sites: vec![],
            unshaped: FxHashMap::default(),
            owned_by_loops: Arc::new(loops::LoopOwners::of(program, operations, |monotype| {
                shapes.get(&monotype).is_some_and(|shape| !shape.object && !shape.array)
            })),
            finding: None,
            loop_entries: FxHashSet::default(),
        }
    }

    fn is_map(&self, monotype: MonotypeId) -> bool {
        self.shapes.contains_key(&monotype)
    }

    fn layout(&mut self, monotype: MonotypeId) -> Arc<Layout> {
        self.layouts.layout(self.monotypes, self.shapes, monotype)
    }

    /// Whether values of the type hold maps.
    fn holds_maps(&mut self, monotype: MonotypeId) -> bool {
        self.layout(monotype).width > 0
    }

    fn fresh(&mut self, tree: bool) -> Node {
        let node = self.parents.len();
        self.parents.push(node);
        self.tree.push(tree);
        self.cause.push(None);
        self.objects.push(false);
        self.arrays.push(false);
        node
    }

    fn fresh_slots(&mut self, monotype: MonotypeId, tree: bool) -> Slots {
        let layout = self.layout(monotype);
        let slots = (0..layout.width).map(|slot| {
            let node = self.fresh(tree);
            self.objects[node] = layout.objects[slot];
            self.arrays[node] =
                self.shapes.get(&layout.maps[slot]).is_some_and(|shape| shape.array);
            if let Some(knot) = layout.knots[slot] {
                self.tie(knot, node);
            }
            self.note_handing(node, layout.maps[slot]);
            node
        });
        slots.collect()
    }

    fn tie(&mut self, knot: Knot, node: Node) {
        if !self.tying {
            return;
        }
        match self.knots.get(&knot) {
            Some(&web) => {
                self.join(web, node);
            }
            None => {
                self.knots.insert(knot, node);
            }
        }
    }

    fn note_handing(&mut self, node: Node, map: MonotypeId) {
        if self.tying && self.is_map(map) && self.holds_knotted_values(map) {
            self.handing.push((node, map));
        }
    }

    fn tie_slots(&mut self, monotype: MonotypeId, slots: &[Node]) {
        let layout = self.layout(monotype);
        for (&node, knot) in slots.iter().zip(&layout.knots) {
            if let Some(knot) = *knot {
                self.tie(knot, node);
            }
        }
    }

    fn force_knotted_trees(&mut self, at: &Expression, slots: &[Node]) {
        let layout = self.layout(at.monotype);
        for (slot, &node) in slots.iter().enumerate() {
            let map = layout.maps[slot];
            if layout.knots[slot].is_some() || self.holds_knotted_values(map) {
                let why = self.because(
                    Reason::NestedMaps,
                    Some(at),
                    None,
                    "a map that holds maps goes where only a tree may go",
                );
                self.force_tree(node, why);
            }
        }
    }

    fn knotted_alike(&mut self, left: MonotypeId, right: MonotypeId) -> bool {
        let (left, right) = (self.layout(left), self.layout(right));
        left.width > 0 && left.is_knotted() && left.knots == right.knots
    }

    /// The labels of the slots that a constructor's arguments fill: a product's by their order,
    /// a sum's by the constructor and their order ([`sum_label`]).
    fn constructor_labels(
        &mut self,
        monotype: MonotypeId,
        constructor: usize,
        count: usize,
    ) -> Option<Vec<SmolStr>> {
        if self.is_map(monotype) {
            return None;
        }
        let Monotype::Data(data) = self.monotypes.get(monotype) else { return None };
        if product_fields(self.monotypes, data).is_some() {
            let labels = PRODUCT_LABELS.iter().take(count);
            return Some(labels.map(|&label| SmolStr::new_static(label)).collect());
        }
        if !self.holds_maps(monotype) {
            return None;
        }
        Some((0..count).map(|position| sum_label(constructor, position)).collect())
    }

    /// Makes trees of the slots of a value that some code the webs do not see made out of what a
    /// map or an array keeps, where they are a sum's: the sum's maps would be shared with the
    /// container's, and every version of a sum is of one representation.
    fn force_sum_trees(&mut self, monotype: MonotypeId, slots: &[Node], at: &Expression) {
        let borrowed = match self.borrowing {
            Some((scrutinee, value)) if scrutinee == At::of(at) => {
                self.layout(value).knots.iter().flatten().copied().collect()
            }
            _ => FxHashSet::default(),
        };
        let layout = self.layout(monotype);
        for (&node, knot) in slots.iter().zip(&layout.knots) {
            if let Some(knot) = *knot
                && is_sum_knot(knot, &self.layouts.unfoldings)
                && !borrowed.contains(&knot)
            {
                let why = self.because(
                    Reason::StoredInContainer,
                    Some(at),
                    None,
                    "a sum read out of a map or an array, which still keeps its maps",
                );
                self.force_tree(node, why);
            }
        }
    }

    fn fresh_object(&mut self) -> Node {
        let node = self.fresh(false);
        self.objects[node] = true;
        node
    }

    fn force_object_trees(&mut self, slots: &[Node], why: &Why) {
        for &node in slots {
            let root = self.root(node);
            if self.objects[root] {
                self.force_tree(root, why.clone());
            }
        }
    }

    fn root(&mut self, node: Node) -> Node {
        let mut root = node;
        while self.parents[root] != root {
            root = self.parents[root];
        }
        let mut current = node;
        while self.parents[current] != root {
            let next = self.parents[current];
            self.parents[current] = root;
            current = next;
        }
        root
    }

    fn join(&mut self, left: Node, right: Node) -> Node {
        let (left, right) = (self.root(left), self.root(right));
        if left != right {
            self.parents[right] = left;
            self.tree[left] |= self.tree[right];
            self.objects[left] |= self.objects[right];
            self.arrays[left] |= self.arrays[right];
            if self.cause[left].is_none() {
                self.cause[left] = self.cause[right].take();
            }
        }
        left
    }

    fn join_slots(&mut self, left: &[Node], right: &[Node]) {
        for (&left, &right) in left.iter().zip(right) {
            self.join(left, right);
        }
    }

    /// Makes the node's web a tree, for the reason `why` if it has none yet.
    fn force_tree(&mut self, node: Node, why: Why) {
        let root = self.root(node);
        self.tree[root] = true;
        if self.cause[root].is_none() {
            self.cause[root] = why;
        }
    }

    fn force_trees(&mut self, slots: &[Node], why: &Why) {
        for &node in slots {
            self.force_tree(node, why.clone());
        }
    }

    /// A node that is a tree, for the reason `why`.
    fn fresh_tree(&mut self, why: Why) -> Node {
        let node = self.fresh(true);
        self.cause[node] = why;
        node
    }

    /// The slots of a value of the type that are trees, for the reason `why`.
    fn tree_slots(&mut self, monotype: MonotypeId, why: Why) -> Slots {
        let slots = self.fresh_slots(monotype, true);
        for &node in &slots {
            self.cause[node] = why.clone();
        }
        slots
    }

    fn local(&mut self, id: LocalId, monotype: MonotypeId) -> Slots {
        if let Some(slots) = self.locals.get(&id) {
            return slots.clone();
        }
        let slots = self.fresh_slots(monotype, false);
        self.locals.insert(id, slots.clone());
        slots
    }

    fn result(&mut self, id: FunctionId) -> Slots {
        if let Some(slots) = self.results.get(&id) {
            return slots.clone();
        }
        let result = self.program.function(id).result;
        let slots = self.fresh_slots(result, false);
        self.results.insert(id, slots.clone());
        slots
    }

    fn soft(&mut self, from: Slots, to: Slots, flow: Flow, at: &Expression) {
        let at = At::of(at);
        let function = self.current;
        self.soft.push(SoftEdge { from, to, flow, at, function });
    }

    fn operation(&self, function: &Expression, arguments: &[Expression]) -> Option<MapOperation> {
        map_operation(self.operations, function, arguments)
    }

    /// The function a call calls with all its parameters, when it is one that is not a map
    /// operation.
    fn called(&self, function: &Expression, arguments: usize) -> Option<FunctionId> {
        let ExpressionKind::Function(id) = function.kind else { return None };
        let callee = self.program.function(id);
        (!self.operations.contains_key(&id) && callee.parameters.len() == arguments).then_some(id)
    }

    fn find(&mut self) {
        let program = self.program;
        for (index, function) in program.functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            if function.parameters.is_empty()
                && self.layout(function.result).is_knotted()
                && is_built_anew(self.operations, &function.body)
            {
                self.built_anew.insert(id);
            }
        }
        let called = called_around_operations(program, self.operations);
        for (index, function) in program.functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            if self.operations.contains_key(&id) {
                continue;
            }
            self.tying = called[index];
            self.function(id, function);
        }
        self.check_linearity();
        self.tying = true;
        let seeds = std::mem::take(&mut self.record_seeds);
        for (seed, monotype, slots) in seeds {
            if self.copies.contains(&seed) {
                let layout = self.layout(monotype);
                let sums = slots.iter().zip(&layout.knots).filter(|&(_, knot)| {
                    knot.is_some_and(|knot| is_sum_knot(knot, &self.layouts.unfoldings))
                });
                let sums: Vec<Node> = sums.map(|(&node, _)| node).collect();
                let why = self.explaining.map(|_| {
                    let detail = "the seed of a fold whose closure reads off a map it closes over";
                    Explained::direct(
                        Reason::CapturedByClosure,
                        self.site_of_expression(seed, detail),
                    )
                });
                self.force_object_trees(&slots, &why);
                self.force_trees(&sums, &why);
                for node in slots {
                    let root = self.root(node);
                    if self.arrays[root] {
                        self.force_tree(node, why.clone());
                    }
                }
            }
        }
        self.frozen = self.frozen_webs();
        for (node, why, copied) in std::mem::take(&mut self.nonlinear) {
            let root = self.root(node);
            match copied {
                _ if self.frozen.contains(&root) => {}
                Some(copied) => self.copies.extend(copied),
                None => self.force_tree(node, why),
            }
        }
        self.fixed();
    }

    fn fixed(&mut self) -> Arc<Fixed> {
        if let Some(fixed) = &self.fixed {
            return Arc::clone(fixed);
        }
        let mut handing = Vec::with_capacity(self.handing.len());
        for &(node, map) in &self.handing {
            let root = root_of(&mut self.parents, node);
            let value = self.shapes[&map].value;
            let layout = self.layouts.layout(self.monotypes, self.shapes, value);
            let knots = layout.knots.iter().flatten();
            let webs: Vec<Node> = knots.filter_map(|knot| self.knots.get(knot).copied()).collect();
            let webs = webs.into_iter().map(|web| root_of(&mut self.parents, web)).collect();
            handing.push((root, webs));
        }
        let mut pairs = vec![];
        let mut edge_pairs = vec![0];
        for edge in &self.soft {
            for (&from, &to) in edge.from.iter().zip(&edge.to) {
                pairs.push((root_of(&mut self.parents, from), root_of(&mut self.parents, to)));
            }
            edge_pairs.push(pairs.len());
        }
        let mut ends: FxHashMap<At, End> = FxHashMap::default();
        for (index, edge) in self.soft.iter().enumerate() {
            let own = &self.expressions[&edge.at];
            let end = ends.entry(edge.at).or_default();
            if *own == edge.to {
                end.0 = Some(index);
            } else {
                end.1 = Some(index);
            }
        }
        for (_, at) in &self.escapes {
            ends.entry(*at).or_default().2 = true;
        }
        let fixed = Arc::new(Fixed { handing, pairs, edge_pairs, ends });
        self.fixed = Some(Arc::clone(&fixed));
        fixed
    }

    /// The webs whose maps stay as they were made: nothing writes them in place, and they are
    /// handed on only to webs whose maps do too. Any number of readers may share such a map,
    /// closures that keep it among them, so a local that holds it need not use it linearly: a
    /// Go map that is built and then read many times stays one. Where a version of it becomes a
    /// tree, the tree is a copy, which leaves the Go map as it was.
    fn frozen_webs(&mut self) -> FxHashSet<Node> {
        let copies: FxHashSet<(Node, Node)> = self.copy_nodes.iter().copied().collect();
        let mut handed_from: FxHashMap<Node, Vec<Node>> = FxHashMap::default();
        for index in 0..self.soft.len() {
            let pairs: Vec<(Node, Node)> = {
                let edge = &self.soft[index];
                // A union only reads the other map: what it writes is the map it adds to.
                if edge.flow == Flow::Merged {
                    continue;
                }
                edge.from.iter().copied().zip(edge.to.iter().copied()).collect()
            };
            for (from, to) in pairs {
                if copies.contains(&(from, to)) {
                    continue;
                }
                let (from, to) = (self.root(from), self.root(to));
                if from != to {
                    handed_from.entry(to).or_default().push(from);
                }
            }
        }
        let mut thawed = FxHashSet::default();
        let mut pending: Vec<Node> = vec![];
        for index in 0..self.written.len() {
            let root = self.root(self.written[index]);
            if thawed.insert(root) {
                pending.push(root);
            }
        }
        while let Some(web) = pending.pop() {
            for &from in handed_from.get(&web).into_iter().flatten() {
                if thawed.insert(from) {
                    pending.push(from);
                }
            }
        }
        let roots = (0..self.parents.len()).filter(|&node| self.parents[node] == node);
        roots.filter(|root| !thawed.contains(root)).collect()
    }

    fn function(&mut self, id: FunctionId, function: &'p Function) {
        self.enter(id, function);
        self.finding = Some(id);
        for parameter in &function.parameters {
            if self.holds_maps(parameter.monotype) {
                let slots = self.local(parameter.id, parameter.monotype);
                self.require_linear(&slots, parameter, Scope::Expression(&function.body));
            }
        }
        if self.holds_maps(function.result) {
            let body = self.value(&function.body);
            let result = self.result(id);
            self.join_slots(&body, &result);
            if function.parameters.is_empty() && !self.built_anew.contains(&id) {
                // A constant is one value that every use shares.
                let why = self.because_with(Reason::Constant, None, None, || {
                    format!("the constant `{}`", explain::spelled(self.program, self.monotypes, id))
                });
                self.force_trees(&result, &why);
            }
        } else {
            self.expression(&function.body);
        }
        if self.trees.contains(&id) {
            self.tree_operation(id, function);
        }
    }

    /// A map operation that no Go map does takes and answers trees, so that its callers pass it
    /// the tree they hold rather than a Go map it would convert at every call.
    fn tree_operation(&mut self, id: FunctionId, function: &'p Function) {
        let why = self.because_with(Reason::UnsupportedOperation, None, None, || {
            let name = explain::spelled(self.program, self.monotypes, id);
            format!("`{name}` is a map operation that works on the tree")
        });
        for parameter in &function.parameters {
            if self.holds_maps(parameter.monotype) {
                let slots = self.local(parameter.id, parameter.monotype);
                self.force_trees(&slots, &why);
            }
        }
        if self.holds_maps(function.result) {
            let slots = self.result(id);
            self.force_trees(&slots, &why);
        }
    }

    /// The local must use the maps it holds linearly: a map as a whole, a record each map it
    /// holds by the fields that lead to it.
    fn require_linear(&mut self, slots: &[Node], local: &'p Local, scope: Scope<'p>) {
        let at = ScopeAt::of(scope);
        let layout = self.layout(local.monotype);
        for (&node, path) in slots.iter().zip(&layout.paths) {
            self.linear.push(Linear { node, local: local.id, path: path.clone(), scope: at });
        }
        let current = self.current;
        self.unchecked.push(Unchecked { slots: slots.to_vec(), local, scope, current });
    }

    fn check_linearity(&mut self) {
        let unchecked = std::mem::take(&mut self.unchecked);
        let (program, operations, readers) = (self.program, self.operations, self.readers);
        let (monotypes, shapes, layouts) = (self.monotypes, self.shapes, &self.layouts);
        let checked = unchecked.par_iter().map_init(
            || layouts.sharing_unfoldings(),
            |own, unchecked| {
                let layout = own.layout(monotypes, shapes, unchecked.local.monotype);
                let mut holds = |monotype| own.holds_maps(layouts, monotypes, shapes, monotype);
                let mut copies = FxHashSet::default();
                let mut reads = Reads {
                    program,
                    operations,
                    readers,
                    holds: &mut holds,
                    copies: &mut copies,
                    copying: None,
                };
                let local = unchecked.local.id;
                let paths = layout.paths.iter().take(unchecked.slots.len()).enumerate();
                let nonlinear =
                    paths.filter(|(_, path)| !is_linear(&mut reads, local, path, unchecked.scope));
                let nonlinear: Vec<usize> = nonlinear.map(|(slot, _)| slot).collect();
                (nonlinear, copies)
            },
        );
        let checked: Vec<(Vec<usize>, FxHashSet<At>)> = checked.collect();
        for (unchecked, (nonlinear, copies)) in unchecked.into_iter().zip(checked) {
            self.copies.extend(copies);
            if nonlinear.is_empty() {
                continue;
            }
            let walking = std::mem::replace(&mut self.current, unchecked.current);
            let why = self.nonlinear_why(unchecked.local, unchecked.scope);
            let layout = self.layout(unchecked.local.monotype);
            for slot in nonlinear {
                let path = &layout.paths[slot];
                let copied = self.copied_hand_overs(unchecked.local, path, unchecked.scope);
                self.nonlinear.push((unchecked.slots[slot], why.clone(), copied));
            }
            self.current = walking;
        }
    }

    /// The hand-overs of a local's map to the program's functions that, copied, leave the local
    /// linear: a function may write the copy it is handed in place, and the local still holds
    /// the map as it was. Only hand-overs in code that runs once are copied, as a copy in a loop
    /// would copy the whole map on every turn; the last one in the code is the map itself where
    /// the others are enough. Only a map, or a record of maps, is copied: a map of a type that
    /// holds itself, an array of maps or an object is not.
    fn copied_hand_overs(
        &mut self,
        local: &Local,
        path: &[SmolStr],
        scope: Scope<'p>,
    ) -> Option<Vec<At>> {
        let layout = self.layout(local.monotype);
        let unfoldings = &self.layouts.unfoldings;
        let record = matches!(self.monotypes.get(local.monotype), Monotype::Record(_));
        let data = matches!(self.monotypes.get(local.monotype), Monotype::Data(_));
        let plain = layout.knots.iter().flatten().all(|&knot| is_sum_knot(knot, unfoldings))
            && !layout.objects.iter().any(|&object| object)
            && !layout.maps.iter().any(|map| self.shapes.get(map).is_some_and(|shape| shape.array));
        if !plain || !(record || data || self.is_map(local.monotype)) {
            return None;
        }
        let local = local.id;
        let program = self.program;
        let repetition = self.repetition.get_or_init(|| Repetition::of(program));
        let (layouts, monotypes, shapes) = (&mut self.layouts, self.monotypes, self.shapes);
        let mut holds = |monotype| layouts.layout(monotypes, shapes, monotype).width > 0;
        let mut ignored = FxHashSet::default();
        let mut linear_with = |excluded: Option<At>| {
            let copying = Copying { repetition, excluded, copied: vec![] };
            let mut reads = Reads {
                program: self.program,
                operations: self.operations,
                readers: self.readers,
                holds: &mut holds,
                copies: &mut ignored,
                copying: Some(copying),
            };
            let linear = is_linear(&mut reads, local, path, scope);
            let copied = reads.copying.map(|copying| copying.copied).unwrap_or_default();
            linear.then_some(copied)
        };
        let every = linear_with(None)?;
        let mut order = FxHashMap::default();
        for expression in scope.expressions() {
            visit(expression, &mut |expression| {
                let next = order.len();
                order.entry(At::of(expression)).or_insert(next);
            });
        }
        let last = every.iter().copied().max_by_key(|at| order.get(at).copied());
        match last.and_then(|last| linear_with(Some(last))) {
            Some(but_last) => Some(but_last),
            None => Some(every),
        }
    }

    /// Every function of `id` is used as a value, or called with other than all its
    /// parameters: its map parameters and result are trees.
    fn opaque_function(&mut self, id: FunctionId, at: &Expression) {
        if self.operations.contains_key(&id) {
            return;
        }
        let function = self.program.function(id);
        let why = self.because_with(Reason::UnknownCode, Some(at), None, || {
            let name = explain::spelled(self.program, self.monotypes, id);
            format!("`{name}` is used as a value or partly applied")
        });
        for parameter in &function.parameters {
            if self.holds_maps(parameter.monotype) {
                let slots = self.local(parameter.id, parameter.monotype);
                self.force_trees(&slots, &why);
            }
        }
        if self.holds_maps(function.result) {
            let slots = self.result(id);
            self.force_trees(&slots, &why);
        }
    }

    /// The slots of the value of an expression whose type has some.
    fn value(&mut self, expression: &'p Expression) -> Slots {
        let slots = stack::guarded(|| self.value_unrecorded(expression));
        self.tie_slots(expression.monotype, &slots);
        self.expressions.insert(At::of(expression), slots.clone());
        if self.explaining.is_some()
            && let Some(function) = self.current
        {
            self.expression_functions.insert(At::of(expression), function);
        }
        slots
    }

    fn value_unrecorded(&mut self, expression: &'p Expression) -> Slots {
        match &expression.kind {
            ExpressionKind::Local(id) => self.local(*id, expression.monotype),
            ExpressionKind::Function(id) => match self.operations.get(id) {
                Some(MapOperation::Empty) if self.is_map(expression.monotype) => {
                    let node = self.fresh(false);
                    self.note_handing(node, expression.monotype);
                    self.calls.push((*id, node));
                    vec![node]
                }
                _ => {
                    let function = self.program.function(*id);
                    if self.built_anew.contains(id) {
                        self.fresh_slots(expression.monotype, false)
                    } else if function.parameters.is_empty() {
                        self.result(*id)
                    } else {
                        let why = self.because(
                            Reason::UnknownCode,
                            Some(expression),
                            None,
                            "a function used as a value",
                        );
                        self.tree_slots(expression.monotype, why)
                    }
                }
            },
            ExpressionKind::Apply { function, arguments } => {
                if let Some(operation) = self.operation(function, arguments) {
                    if operation.walks() && self.holds_maps(expression.monotype) {
                        return self.walk_fold(expression, function, operation, arguments);
                    }
                    let node =
                        self.operation_value(expression, function, operation, arguments, &[]);
                    if self.is_map(expression.monotype) {
                        return vec![node];
                    }
                    let answer = self.fresh_slots(expression.monotype, false);
                    self.force_sum_trees(expression.monotype, &answer, expression);
                    return answer;
                }
                if let Some(id) = self.called(function, arguments.len()) {
                    self.arguments(expression, id, arguments);
                    let result = self.result(id);
                    let answer = self.fresh_slots(expression.monotype, false);
                    self.soft(result, answer.clone(), Flow::Result, expression);
                    return answer;
                }
                self.expression_children(expression);
                let why = self.because(
                    Reason::UnknownCode,
                    Some(expression),
                    None,
                    "the result of a call of a computed or partly applied function",
                );
                self.tree_slots(expression.monotype, why)
            }
            ExpressionKind::Let { bindings, body } => {
                self.bindings(expression, bindings);
                self.value(body)
            }
            ExpressionKind::If { condition, then, otherwise } => {
                self.expression(condition);
                let then = self.value(then);
                let otherwise = self.value(otherwise);
                self.join_slots(&then, &otherwise);
                then
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                self.scrutinees(scrutinees, alternatives);
                let mut joined: Option<Slots> = None;
                for body in alternative_bodies(alternatives) {
                    let slots = self.value(body);
                    match &joined {
                        Some(joined) => self.join_slots(joined, &slots),
                        None => joined = Some(slots),
                    }
                }
                joined.unwrap_or_else(|| {
                    let why = self.because(
                        Reason::UnknownCode,
                        Some(expression),
                        None,
                        "a case without alternatives",
                    );
                    self.tree_slots(expression.monotype, why)
                })
            }
            ExpressionKind::Foreign { foreign, arguments }
                if let Some(accumulator) = self.fold_accumulator(foreign, arguments) =>
            {
                self.fold(expression, arguments, accumulator)
            }
            ExpressionKind::Foreign { foreign, arguments }
                if handed_back(foreign, arguments, expression.monotype).is_some() =>
            {
                let answer = self.fresh_slots(expression.monotype, false);
                self.hand_back(foreign, arguments, expression.monotype, answer.clone());
                answer
            }
            ExpressionKind::Foreign { foreign, arguments }
                if let Some(operation) = self.array_operation(foreign, arguments) =>
            {
                let node = self.array_operation_node(operation, arguments);
                match operation {
                    ArrayOperation::Updated => vec![node],
                    _ => {
                        let answer = self.fresh_slots(expression.monotype, false);
                        self.force_sum_trees(expression.monotype, &answer, expression);
                        answer
                    }
                }
            }
            ExpressionKind::Array(elements) if self.is_map(expression.monotype) => {
                let knotted = self.holds_knotted_values(expression.monotype);
                for element in elements {
                    if knotted {
                        self.value(element);
                    } else {
                        self.expression(element);
                    }
                }
                let node = self.fresh(false);
                self.arrays[node] = true;
                self.note_handing(node, expression.monotype);
                vec![node]
            }
            ExpressionKind::Foreign { foreign, arguments }
                if ObjectOperation::of(foreign, arguments)
                    .is_some_and(|operation| operation.answers_map()) =>
            {
                let Some(operation) = ObjectOperation::of(foreign, arguments) else {
                    unreachable!("invariant violated: an object operation that is none")
                };
                vec![self.object_operation_node(operation, arguments)]
            }
            ExpressionKind::Foreign { foreign: Foreign::RunEffect, arguments }
                if arguments.len() == 1 =>
            {
                self.effect_value(&arguments[0], expression.monotype)
            }
            ExpressionKind::Record(fields) => {
                let fields = fields.iter().map(|(label, value)| (label.as_str(), value));
                self.record(expression, fields)
            }
            ExpressionKind::Construct { constructor, arguments, .. }
                if let Some(labels) =
                    self.constructor_labels(expression.monotype, *constructor, arguments.len()) =>
            {
                self.record(expression, labels.into_iter().zip(arguments))
            }
            ExpressionKind::Coerce(inner)
                if self.is_map(expression.monotype)
                    && matches!(self.monotypes.get(inner.monotype), Monotype::Array(_))
                    && matches!(
                        self.monotypes.get(expression.monotype),
                        Monotype::FixedArray(..)
                    ) =>
            {
                let knotted = self.holds_knotted_values(expression.monotype);
                match &inner.kind {
                    ExpressionKind::Array(elements) if knotted => {
                        elements.iter().for_each(|element| {
                            self.value(element);
                        });
                    }
                    _ => self.expression(inner),
                }
                let node = self.fresh(false);
                self.arrays[node] = true;
                self.note_handing(node, expression.monotype);
                vec![node]
            }
            ExpressionKind::Coerce(inner)
                if self.knotted_alike(inner.monotype, expression.monotype) =>
            {
                self.value(inner)
            }
            ExpressionKind::Access { record, label } => {
                let read = self.field_of(record, label);
                let answer = self.fresh_slots(expression.monotype, false);
                self.soft(read, answer.clone(), Flow::Argument, expression);
                answer
            }
            ExpressionKind::Update { record, updates } => {
                let mut slots = self.value(record);
                self.updates(record.monotype, &mut slots, updates);
                slots
            }
            _ => {
                self.expression_children(expression);
                let why = self.made_elsewhere(expression);
                self.tree_slots(expression.monotype, why)
            }
        }
    }

    /// Why a value the webs do not follow the making of holds trees.
    fn made_elsewhere(&self, expression: &Expression) -> Why {
        self.explaining?;
        let (reason, detail) = match &expression.kind {
            ExpressionKind::Foreign { foreign, .. } => (
                Reason::ForeignOrEffect,
                format!("answered by the foreign `{}`", explain::foreign_name(foreign)),
            ),
            ExpressionKind::EffectPure(_) | ExpressionKind::EffectBind { .. } => {
                (Reason::ForeignOrEffect, "answered by an effect".to_string())
            }
            ExpressionKind::Array(_) | ExpressionKind::Construct { .. } => {
                let kind = explain::kind_name(expression);
                (Reason::StoredInContainer, format!("a {kind} that is not owned field by field"))
            }
            _ => {
                let kind = explain::kind_name(expression);
                (Reason::UnknownCode, format!("made by a {kind} that the webs do not follow"))
            }
        };
        self.because_with(reason, Some(expression), None, || detail)
    }

    /// A record built of its fields, or a product or a sum of its arguments: each map a field
    /// holds is stored in the value's slot.
    fn record<Label: AsRef<str>>(
        &mut self,
        expression: &'p Expression,
        fields: impl Iterator<Item = (Label, &'p Expression)>,
    ) -> Slots {
        let layout = self.layout(expression.monotype);
        let slots = self.fresh_slots(expression.monotype, false);
        for (label, value) in fields {
            match layout.field(label.as_ref()) {
                Some(field) => {
                    let stored = self.value(value);
                    let place = slots[field.start..field.start + field.width].to_vec();
                    self.soft(stored, place, Flow::Argument, value);
                }
                None => self.expression(value),
            }
        }
        slots
    }

    /// The slots of a record's field, read from the record.
    fn field_of(&mut self, record: &'p Expression, label: &str) -> Slots {
        let slots = self.value(record);
        let layout = self.layout(record.monotype);
        match layout.field(label) {
            Some(field) => slots[field.start..field.start + field.width].to_vec(),
            None => vec![],
        }
    }

    /// `record { label = value }`: the fields it replaces hold the maps of their values, the
    /// others those of the record.
    fn updates(&mut self, monotype: MonotypeId, slots: &mut [Node], updates: &'p [RecordUpdate]) {
        let layout = self.layout(monotype);
        for update in updates {
            match update {
                RecordUpdate::Leaf { label, value } => match layout.field(label) {
                    Some(field) => {
                        let stored = self.value(value);
                        let place = self.fresh_slots(field.monotype, false);
                        self.soft(stored, place.clone(), Flow::Argument, value);
                        slots[field.start..field.start + field.width].copy_from_slice(&place);
                    }
                    None => self.expression(value),
                },
                RecordUpdate::Branch { label, updates } => match layout.field(label) {
                    Some(field) => {
                        let range = field.start..field.start + field.width;
                        self.updates(field.monotype, &mut slots[range], updates);
                    }
                    None => {
                        let mut none: [Node; 0] = [];
                        self.updates(
                            field_type(self.monotypes, monotype, label),
                            &mut none,
                            updates,
                        );
                    }
                },
            }
        }
    }

    fn operation_value(
        &mut self,
        call: &Expression,
        function: &Expression,
        operation: MapOperation,
        arguments: &'p [Expression],
        skipped: &[usize],
    ) -> Node {
        let node = self.operation_node(call, operation, arguments, skipped);
        if matches!(operation, MapOperation::Lookup | MapOperation::Member) {
            let map = operation.map_position().map(|position| arguments[position].monotype);
            let sort = map.map_or(SORT_AS_LOOKUPS, |map| self.sort_as_lookups(map));
            self.lookups.push((node, At::of(call), sort));
        }
        if let ExpressionKind::Function(id) = function.kind {
            self.calls.push((id, node));
            let map = operation.map_position().map(|position| &arguments[position]);
            self.note_site(node, Ok(id), call, map);
        }
        if operation.copies() {
            return self.copy_of(call, node);
        }
        node
    }

    /// The node of the map that a filter or a map of values makes of the one at `node`: a web of
    /// its own, which the operation makes in the representation of `node` and converts from
    /// there where the two differ. A tree makes a tree, as the tree's own operation does.
    fn copy_of(&mut self, call: &Expression, node: Node) -> Node {
        if !self.is_map(call.monotype) {
            let why = self.because(
                Reason::UnsupportedOperation,
                Some(call),
                None,
                "a filter or map of values into a map type that no Go map operation builds",
            );
            self.force_tree(node, why.clone());
            return self.fresh_tree(why);
        }
        let at = At::of(call);
        if let Some(&made) = self.copied.get(&at) {
            return made;
        }
        let made = self.fresh(false);
        self.copied.insert(at, made);
        self.copy_nodes.push((node, made));
        self.note_handing(made, call.monotype);
        self.operated.push(made);
        self.soft(vec![node], vec![made], Flow::Argument, call);
        made
    }

    /// The node of a map whose type has no [`MapShape`], a tree: while explaining, every map of
    /// the type is one web, so that the type has one line.
    fn unshaped(&mut self, map: MonotypeId, call: &Expression) -> Node {
        let why = self.because(
            Reason::UnsupportedOperation,
            Some(call),
            None,
            "no Go map operation builds an entry of this map type: only operations of the tree, \
             such as fromFoldable or union, make it",
        );
        let node = self.fresh_tree(why);
        if self.explaining.is_some() {
            match self.unshaped.get(&map) {
                Some(&web) => {
                    self.join(web, node);
                }
                None => {
                    self.unshaped.insert(map, node);
                }
            }
        }
        node
    }

    /// The node of the map a map operation works on. A map of a type that no operation of the
    /// program builds an entry of has no [`MapShape`] and is a tree.
    fn operation_node(
        &mut self,
        call: &Expression,
        operation: MapOperation,
        arguments: &'p [Expression],
        skipped: &[usize],
    ) -> Node {
        let map = operation.map_position();
        let made = map.map_or(call.monotype, |position| arguments[position].monotype);
        let shaped = self.is_map(made);
        let knotted = shaped && self.holds_knotted_values(made);
        for (position, argument) in arguments.iter().enumerate() {
            if skipped.contains(&position) {
                continue;
            }
            let taken_away = operation.other_position() == Some(position);
            if shaped && (Some(position) == map || taken_away) {
                continue;
            }
            match entry_argument(operation, position).filter(|_| knotted) {
                Some(Entry::Value) => {
                    self.value(argument);
                }
                Some(Entry::Change) => self.change(argument),
                None => self.expression(argument),
            }
        }
        if !shaped {
            return self.unshaped(made, call);
        }
        let Some(position) = map else {
            let node = self.fresh(false);
            self.note_handing(node, made);
            return node;
        };
        let node = self.value(&arguments[position])[0];
        self.operated.push(node);
        if !operation.reads() {
            self.written.push(node);
        }
        let entries = operation.walks() || operation.copied().copies();
        if entries && self.holds_maps(self.shapes[&made].value) {
            // The callback is handed the maps the values hold, which it may keep.
            let why = self.because(
                Reason::NestedMaps,
                Some(call),
                None,
                "a walk hands its callback the maps the values hold",
            );
            self.force_tree(node, why);
        }
        if operation.reads_order() {
            self.ordering.push((node, At::of(&arguments[position])));
            if !operation.walks() {
                self.searched.push(node);
            } else {
                self.walked_at.insert(At::of(&arguments[position]));
            }
        }
        if let Some(other) = operation.other_position() {
            // The keys to take away, or the entries to add, are read, as a Go map when the map is
            // one.
            let other = &arguments[other];
            let removed = self.value(other);
            self.operated.push(removed[0]);
            let flow = if operation.walks_other() { Flow::Merged } else { Flow::Seed };
            self.soft(removed, vec![node], flow, other);
        }
        node
    }

    fn array_operation(
        &self,
        foreign: &Foreign,
        arguments: &[Expression],
    ) -> Option<ArrayOperation> {
        let operation = ArrayOperation::of(foreign, arguments)?;
        let array = arguments[operation.array_position()].monotype;
        self.shapes.get(&array).is_some_and(|shape| shape.array).then_some(operation)
    }

    fn array_operation_node(
        &mut self,
        operation: ArrayOperation,
        arguments: &'p [Expression],
    ) -> Node {
        let position = operation.array_position();
        let array = arguments[position].monotype;
        let knotted = self.holds_knotted_values(array);
        for (index, argument) in arguments.iter().enumerate() {
            if index == position {
                continue;
            }
            if knotted && operation == ArrayOperation::Updated && index == 1 {
                self.value(argument);
            } else {
                self.expression(argument);
            }
        }
        let node = self.value(&arguments[position])[0];
        self.operated.push(node);
        if !operation.reads() {
            self.written.push(node);
        }
        if self.explaining.is_some() {
            let name = SmolStr::new(format!("array {operation:?}"));
            self.note_site(node, Err(name), &arguments[position], Some(&arguments[position]));
        }
        node
    }

    fn holds_knotted_values(&mut self, map: MonotypeId) -> bool {
        let value = self.shapes[&map].value;
        let layout = self.layout(value);
        layout.width > 0 && layout.is_knotted()
    }

    fn change(&mut self, change: &'p Expression) {
        let ExpressionKind::Lambda { parameters, body } = &change.kind else {
            self.expression(change);
            return;
        };
        for parameter in parameters {
            if self.holds_maps(parameter.monotype) {
                let slots = self.local(parameter.id, parameter.monotype);
                self.require_linear(&slots, parameter, Scope::Expression(body));
            }
        }
        if self.holds_maps(body.monotype) {
            self.value(body);
        } else {
            self.expression(body);
        }
    }

    fn object_operation_node(
        &mut self,
        operation: ObjectOperation,
        arguments: &'p [Expression],
    ) -> Node {
        let position = operation.map_position();
        for (index, argument) in arguments.iter().enumerate() {
            if Some(index) != position {
                self.expression(argument);
            }
        }
        let Some(position) = position else { return self.fresh_object() };
        let map = &arguments[position];
        if !self.is_map(map.monotype) {
            self.expression(map);
            return self.unshaped(map.monotype, map);
        }
        let node = self.value(map)[0];
        self.operated.push(node);
        if !operation.reads() {
            self.written.push(node);
        }
        if self.explaining.is_some() {
            let name = SmolStr::new(format!("object {operation:?}"));
            self.note_site(node, Err(name), map, Some(map));
        }
        node
    }

    fn effect_value(&mut self, effect: &'p Expression, result: MonotypeId) -> Slots {
        match &effect.kind {
            ExpressionKind::EffectPure(value) if value.monotype == result => self.value(value),
            ExpressionKind::EffectBind { action, local, body } => {
                self.effect_bind(action, local, body);
                self.effect_value(body, result)
            }
            ExpressionKind::Let { bindings, body } => {
                self.bindings(effect, bindings);
                self.effect_value(body, result)
            }
            ExpressionKind::Foreign { foreign, arguments }
                if self.is_map(result)
                    && ObjectOperation::of(foreign, arguments)
                        .is_some_and(|operation| operation.writes()) =>
            {
                let Some(operation) = ObjectOperation::of(foreign, arguments) else {
                    unreachable!("invariant violated: an object operation that is none")
                };
                vec![self.object_operation_node(operation, arguments)]
            }
            _ => {
                self.expression(effect);
                let why = self.because(
                    Reason::ForeignOrEffect,
                    Some(effect),
                    None,
                    "answered by an effect the webs do not follow",
                );
                self.tree_slots(result, why)
            }
        }
    }

    fn arguments(&mut self, call: &Expression, id: FunctionId, arguments: &'p [Expression]) {
        let parameters = &self.program.function(id).parameters;
        let mut passed = vec![];
        let mut handed = vec![];
        for (position, (argument, parameter)) in arguments.iter().zip(parameters).enumerate() {
            if argument.monotype == parameter.monotype && self.holds_maps(argument.monotype) {
                let from = self.value(argument);
                let to = self.local(parameter.id, parameter.monotype);
                passed.push(Some(from.clone()));
                handed.extend(from.iter().copied().zip(to.iter().copied()));
                // A loop takes the map it owns as a fold takes its seed, where it is entered.
                let enters = self.owned_by_loops.enters(self.finding, id, position);
                let flow = match enters {
                    true => {
                        let result = self.program.function(id).result;
                        if !self.holds_maps(result) {
                            self.loop_entries.insert(At::of(argument));
                        }
                        Flow::Seed
                    }
                    false => Flow::Call,
                };
                self.soft(from, to, flow, argument);
            } else {
                passed.push(None);
                self.expression(argument);
            }
        }
        let call = At::of(call);
        self.site_of.insert(call, self.sites.len());
        self.sites.push(CallSite { call, callee: id, arguments: passed, handed });
    }

    fn fold_accumulator(&self, foreign: &Foreign, arguments: &'p [Expression]) -> Option<usize> {
        let step = self.fold_step(arguments.first()?)?;
        self.accumulator_of(foreign, arguments, step)
    }

    fn accumulator_of(
        &self,
        foreign: &Foreign,
        arguments: &[Expression],
        step: FoldStep<'p>,
    ) -> Option<usize> {
        let Foreign::Call { boundary, .. } = foreign else { return None };
        let accumulator = match boundary.iteration? {
            Iteration::FoldLeft => 0,
            Iteration::FoldRight => 1,
            _ => return None,
        };
        let [_, seed, _] = arguments else { return None };
        let parameters = match step {
            FoldStep::Lambda { parameters, .. } => parameters,
            FoldStep::Applied { function, applied } => {
                let callee = self.program.function(function);
                if callee.result != seed.monotype || callee.parameters.len() != applied.len() + 2 {
                    return None;
                }
                &callee.parameters[applied.len()..]
            }
        };
        let fits = parameters.len() == 2 && parameters[accumulator].monotype == seed.monotype;
        fits.then_some(accumulator)
    }

    fn fold_step(&self, callback: &'p Expression) -> Option<FoldStep<'p>> {
        let (function, applied) = match &callback.kind {
            ExpressionKind::Lambda { parameters, body } => {
                return Some(FoldStep::Lambda { parameters, body });
            }
            ExpressionKind::Local(id) => return self.fold_step(self.bound_steps.get(id)?),
            ExpressionKind::Function(id) => (*id, &[][..]),
            ExpressionKind::Apply { function, arguments } => match function.kind {
                ExpressionKind::Function(id) => (id, arguments.as_slice()),
                _ => return None,
            },
            _ => return None,
        };
        let mut applied_to = applied.iter().zip(&self.program.function(function).parameters);
        let fits = applied_to.all(|(argument, parameter)| argument.monotype == parameter.monotype);
        (!self.operations.contains_key(&function) && fits)
            .then_some(FoldStep::Applied { function, applied })
    }

    /// `foldl (\accumulator element -> ...) seed array`, whose accumulator holds maps.
    fn fold(
        &mut self,
        expression: &'p Expression,
        arguments: &'p [Expression],
        accumulator: usize,
    ) -> Slots {
        let [callback, seed, array] = arguments else { unreachable!() };
        let detail = "an element of a folded array, which the array keeps";
        let fold = self.fold_through(expression, callback, seed, accumulator, (array, detail));
        self.expression(array);
        fold
    }

    /// `foldlWithIndex (\key accumulator value -> ...) seed m`, a fold of a map whose
    /// accumulator holds maps, as a fold of an array: the walk of a Go map is a fold of its
    /// sorted entries, and hands the accumulator on as it is ([`Webs::walked`]). A fold whose
    /// step is no lambda or function the webs follow answers trees.
    fn walk_fold(
        &mut self,
        expression: &'p Expression,
        function: &'p Expression,
        operation: MapOperation,
        arguments: &'p [Expression],
    ) -> Slots {
        let Some(accumulator) = self.walk_accumulator(operation, arguments) else {
            self.operation_value(expression, function, operation, arguments, &[]);
            let why = self.because(
                Reason::UnknownCode,
                Some(expression),
                None,
                "the accumulator of a fold of a map whose step the webs do not follow",
            );
            return self.tree_slots(expression.monotype, why);
        };
        let walked = self.operation_value(expression, function, operation, arguments, &[0, 1]);
        let [callback, seed, map] = arguments else { unreachable!() };
        let detail = "a key or value of a folded map, which the map keeps";
        let fold = self.fold_through(expression, callback, seed, accumulator, (map, detail));
        let why = self.because(
            Reason::UnsupportedOperation,
            Some(expression),
            None,
            "the accumulator of a fold of a map that it walks as a tree",
        );
        self.walked.push((walked, fold.clone(), why));
        fold
    }

    /// The position of the accumulator among the parameters of the step of a fold of a map,
    /// `f accumulator value`, `f value accumulator`, `f key accumulator value` or `f key value
    /// accumulator`, where the step takes them all and its accumulator is the seed's type.
    fn walk_accumulator(
        &self,
        operation: MapOperation,
        arguments: &'p [Expression],
    ) -> Option<usize> {
        let (accumulator, width) = match operation {
            MapOperation::FoldLeft => (0, 2),
            MapOperation::FoldRight => (1, 2),
            MapOperation::FoldLeftWithKey => (1, 3),
            MapOperation::FoldRightWithKey => (2, 3),
            MapOperation::SetFoldLeft => (0, 2),
            MapOperation::SetFoldRight => (1, 2),
            _ => return None,
        };
        let [callback, seed, _] = arguments else { return None };
        let parameters = match self.fold_step(callback)? {
            FoldStep::Lambda { parameters, .. } => parameters,
            FoldStep::Applied { function, applied } => {
                let callee = self.program.function(function);
                if callee.result != seed.monotype
                    || callee.parameters.len() != applied.len() + width
                {
                    return None;
                }
                &callee.parameters[applied.len()..]
            }
        };
        let fits = parameters.len() == width && parameters[accumulator].monotype == seed.monotype;
        fits.then_some(accumulator)
    }

    /// A fold's accumulator, from its seed through its step to its result: the step's other
    /// parameters are the elements of `folded`, which keeps the maps they hold.
    fn fold_through(
        &mut self,
        expression: &'p Expression,
        callback: &'p Expression,
        seed: &'p Expression,
        accumulator: usize,
        (folded, detail): (&'p Expression, &str),
    ) -> Slots {
        let fold = self.fresh_slots(expression.monotype, false);
        let seeded = self.value(seed);
        let seeds_array = self.shapes.get(&seed.monotype).is_some_and(|shape| shape.array);
        if !self.is_map(seed.monotype) || seeds_array {
            self.record_seeds.push((At::of(seed), seed.monotype, seeded.clone()));
        }
        self.soft(seeded, fold.clone(), Flow::Seed, seed);
        let Some(step) = self.fold_step(callback) else {
            unreachable!("invariant violated: a fold's callback is neither lambda nor function")
        };
        let (parameters, stepped) = match step {
            FoldStep::Lambda { parameters, body } => {
                let parameter = &parameters[accumulator];
                let accumulated = self.local(parameter.id, parameter.monotype);
                self.join_slots(&accumulated, &fold);
                self.require_linear(&accumulated, parameter, Scope::Expression(body));
                (parameters, self.value(body))
            }
            FoldStep::Applied { function, applied } => {
                let parameters = &self.program.function(function).parameters;
                if !matches!(callback.kind, ExpressionKind::Local(_)) {
                    self.captured(applied, parameters);
                }
                let parameters = &parameters[applied.len()..];
                let parameter = &parameters[accumulator];
                let accumulated = self.local(parameter.id, parameter.monotype);
                self.join_slots(&accumulated, &fold);
                (parameters, self.result(function))
            }
        };
        for (position, element) in parameters.iter().enumerate() {
            if position == accumulator || !self.holds_maps(element.monotype) {
                continue;
            }
            let why = self.because(Reason::StoredInContainer, Some(folded), Some(element), detail);
            let element = self.local(element.id, element.monotype);
            self.force_trees(&element, &why);
        }
        self.join_slots(&stepped, &fold);
        fold
    }

    /// The arguments a fold's step is applied to, which it reads on every turn: a map among them
    /// is the one its parameter holds, which is a tree unless nothing writes it
    /// ([`Webs::frozen_webs`]), as each turn must see it as it was.
    fn captured(&mut self, applied: &'p [Expression], parameters: &'p [Local]) {
        for (argument, parameter) in applied.iter().zip(parameters) {
            if !self.holds_maps(parameter.monotype) || argument.monotype != parameter.monotype {
                self.expression(argument);
                continue;
            }
            let handed = self.value(argument);
            let captured = self.local(parameter.id, parameter.monotype);
            self.soft(handed, captured.clone(), Flow::Call, argument);
            let why = self.because(
                Reason::CapturedByClosure,
                Some(argument),
                Some(parameter),
                "closed over by a fold's step",
            );
            for node in captured {
                self.nonlinear.push((node, why.clone(), None));
                self.captured.push((node, why.clone()));
            }
        }
    }

    /// The program's function and the arguments it is applied to, where a foreign that runs its
    /// callbacks on the spot is handed a partial application of it, as `foldl (answer
    /// dictionary) summary queries` is.
    fn applied_callback(
        &self,
        call: &Expression,
        argument: &'p Expression,
    ) -> Option<(FunctionId, &'p [Expression])> {
        let ExpressionKind::Apply { function, arguments } = &argument.kind else { return None };
        let ExpressionKind::Function(id) = function.kind else { return None };
        let parameters = &self.program.function(id).parameters;
        let partial = !arguments.is_empty() && arguments.len() < parameters.len();
        let fits = arguments
            .iter()
            .zip(parameters)
            .all(|(given, parameter)| given.monotype == parameter.monotype);
        (partial && fits && !self.operations.contains_key(&id) && runs_callbacks(call))
            .then_some((id, arguments.as_slice()))
    }

    /// A partial application that a foreign calls with the parameters it has yet to be given:
    /// its arguments reach the function's first parameters on every call, as a fold's step's
    /// do ([`Webs::captured`]), and the foreign gives the others and takes the answer as trees.
    fn partly_applied(&mut self, function: FunctionId, applied: &'p [Expression]) {
        let callee = self.program.function(function);
        self.captured(applied, &callee.parameters);
        let given = &callee.parameters[applied.len()..];
        self.bound_trees(given, Reason::UnknownCode, "a parameter a foreign's callback is given");
        if self.holds_maps(callee.result) {
            let slots = self.result(function);
            let why = self.because(Reason::UnknownCode, None, None, "answered to a foreign");
            self.force_trees(&slots, &why);
        }
    }

    /// The maps that folds' steps close over and that are converted to trees: the step runs on
    /// every turn, and would convert the map on each.
    fn converted_captures(&mut self, settled: &Settled) -> Vec<(Node, Why)> {
        let mut leaving = FxHashSet::default();
        for converted in &settled.converted_slots {
            if !converted.into_native {
                leaving.insert(root_of(&mut self.parents, converted.from));
            }
        }
        let captured = self.captured.clone();
        let converted = captured.into_iter().filter(|&(node, _)| {
            let root = root_of(&mut self.parents, node);
            !settled.tree[root] && leaving.contains(&root)
        });
        converted.collect()
    }

    fn bindings(&mut self, scope: &'p Expression, bindings: &'p [Binding]) {
        for binding in bindings {
            if self.holds_maps(binding.local.monotype) {
                let value = self.value(&binding.value);
                let local = self.local(binding.local.id, binding.local.monotype);
                self.soft(value, local.clone(), Flow::Argument, &binding.value);
                self.require_linear(&local, &binding.local, Scope::Expression(scope));
            } else if let Some((function, applied)) = self.bound_step(scope, binding) {
                self.bound_steps.insert(binding.local.id, &binding.value);
                self.captured(applied, &self.program.function(function).parameters);
            } else {
                self.expression(&binding.value);
            }
        }
    }

    fn bound_step(
        &mut self,
        scope: &'p Expression,
        binding: &'p Binding,
    ) -> Option<(FunctionId, &'p [Expression])> {
        let ExpressionKind::Apply { .. } = binding.value.kind else { return None };
        let FoldStep::Applied { function, applied } = self.fold_step(&binding.value)? else {
            return None;
        };
        let local = binding.local.id;
        let step = FoldStep::Applied { function, applied };
        let mut uses = 0;
        let mut seeds = vec![];
        visit(scope, &mut |expression| match &expression.kind {
            ExpressionKind::Local(id) if *id == local => uses += 1,
            ExpressionKind::Foreign { foreign, arguments }
                if let Some(callback) = arguments.first()
                    && matches!(callback.kind, ExpressionKind::Local(id) if id == local)
                    && self.accumulator_of(foreign, arguments, step).is_some() =>
            {
                seeds.push(arguments[1].monotype);
            }
            _ => {}
        });
        let folds_maps = seeds.iter().all(|&seed| self.holds_maps(seed));
        (!seeds.is_empty() && seeds.len() == uses && folds_maps).then_some((function, applied))
    }

    /// A map that is matched on is taken apart as a tree; a record that is matched on hands the
    /// maps of its fields to the locals its patterns bind them to.
    fn scrutinees(&mut self, scrutinees: &'p [Expression], alternatives: &'p [Alternative]) {
        for (position, scrutinee) in scrutinees.iter().enumerate() {
            let slots = if self.holds_maps(scrutinee.monotype) {
                let borrowing = self
                    .borrows(scrutinee, position, alternatives)
                    .map(|value| (At::of(scrutinee), value));
                let outer = std::mem::replace(&mut self.borrowing, borrowing);
                let slots = self.value(scrutinee);
                self.borrowing = outer;
                if self.is_map(scrutinee.monotype) {
                    let why =
                        self.because(Reason::MatchedAsTree, Some(scrutinee), None, "matched on");
                    self.force_trees(&slots, &why);
                    None
                } else {
                    Some(slots)
                }
            } else {
                self.expression(scrutinee);
                None
            };
            for alternative in alternatives {
                let scope = Scope::Guarded(&alternative.body);
                let pattern = &alternative.patterns[position];
                let slots = self.matched(slots.as_deref(), pattern, scrutinee.monotype);
                self.pattern(pattern, slots.as_deref(), scope);
            }
        }
        for alternative in alternatives {
            if let Guarded::Guards(branches) = &alternative.body {
                for guard in branches.iter().flat_map(|branch| &branch.guards) {
                    match guard {
                        Guard::Boolean(condition) => self.expression(condition),
                        Guard::Pattern { pattern, value } => {
                            self.expression(value);
                            self.pattern(pattern, None, Scope::Guarded(&alternative.body));
                        }
                    }
                }
            }
        }
    }

    /// The locals a pattern binds: to the slots of the value it matches where it takes apart
    /// only records, to trees elsewhere.
    fn pattern(&mut self, pattern: &'p Pattern, slots: Option<&[Node]>, scope: Scope<'p>) {
        match &pattern.kind {
            PatternKind::Wildcard | PatternKind::Literal(_) => {}
            PatternKind::Variable(local) => {
                if !self.holds_maps(local.monotype) {
                    return;
                }
                let bound = self.local(local.id, local.monotype);
                match slots {
                    Some(slots) => {
                        self.join_slots(&bound, slots);
                        self.require_linear(&bound, local, scope);
                    }
                    None => {
                        let why = self.because(
                            Reason::StoredInContainer,
                            None,
                            Some(local),
                            "bound by a pattern that takes apart a sum, an array or a closure",
                        );
                        self.force_trees(&bound, &why);
                    }
                }
            }
            PatternKind::Named { local, pattern: inner } => {
                let binds_maps = self.binds_maps(inner);
                match slots {
                    Some(slots) if !binds_maps && self.holds_maps(local.monotype) => {
                        let bound = self.local(local.id, local.monotype);
                        self.join_slots(&bound, slots);
                        self.require_linear(&bound, local, scope);
                    }
                    _ => {
                        let why = self.because(
                            Reason::StoredInContainer,
                            None,
                            Some(local),
                            "bound by a named pattern",
                        );
                        if let Some(slots) = slots {
                            self.force_trees(slots, &why);
                        }
                        if self.holds_maps(local.monotype) {
                            let bound = self.local(local.id, local.monotype);
                            self.force_trees(&bound, &why);
                        }
                    }
                }
                self.pattern(inner, None, scope);
            }
            PatternKind::Record(fields) => {
                let layout = self.layout(pattern.monotype);
                for (label, field_pattern) in fields {
                    let field = slots.zip(layout.field(label)).and_then(|(slots, field)| {
                        let slots = &slots[field.start..field.start + field.width];
                        self.matched(Some(slots), field_pattern, field.monotype)
                    });
                    self.pattern(field_pattern, field.as_deref(), scope);
                }
            }
            PatternKind::Constructor { constructor, arguments, .. }
                if slots.is_some()
                    && let Some(labels) = self.constructor_labels(
                        pattern.monotype,
                        *constructor,
                        arguments.len(),
                    ) =>
            {
                let layout = self.layout(pattern.monotype);
                for (label, argument) in labels.iter().zip(arguments) {
                    let field = slots.zip(layout.field(label)).and_then(|(slots, field)| {
                        let slots = &slots[field.start..field.start + field.width];
                        self.matched(Some(slots), argument, field.monotype)
                    });
                    self.pattern(argument, field.as_deref(), scope);
                }
            }
            PatternKind::Array(patterns) | PatternKind::Constructor { arguments: patterns, .. } => {
                for pattern in patterns {
                    self.pattern(pattern, None, scope);
                }
            }
        }
    }

    /// Whether a `case` on what a map operation reads out of a map, such as
    /// `case Map.lookup id accounts of Just account -> describe account`, only borrows the sum it
    /// reads: every alternative only reads the locals it binds to the sum's maps, keeps none of
    /// them in a closure, and touches no other map, so that nothing can write the map the sum is
    /// read out of while they are read. The type of the map's values, whose slots are borrowed:
    /// those of the sum that are its slots, which the map holds as the sum does ([`Knot`]).
    fn borrows(
        &mut self,
        scrutinee: &Expression,
        position: usize,
        alternatives: &'p [Alternative],
    ) -> Option<MonotypeId> {
        let ExpressionKind::Apply { function, arguments } = &scrutinee.kind else { return None };
        let operation = self.operation(function, arguments)?;
        let map = arguments.get(operation.map_position()?)?.monotype;
        if self.is_map(scrutinee.monotype) || !self.is_map(map) {
            return None;
        }
        let only_read = alternatives.iter().all(|alternative| {
            let mut bound = vec![];
            for pattern in &alternative.patterns {
                pattern_locals(pattern, &mut bound);
            }
            let mut borrowed = vec![];
            pattern_locals(&alternative.patterns[position], &mut borrowed);
            let bound: FxHashSet<LocalId> = bound.iter().map(|local| local.id).collect();
            let scope = Scope::Guarded(&alternative.body);
            let touches_others = scope.expressions().into_iter().any(|body| {
                let mut touches = false;
                visit(body, &mut |expression| {
                    if let ExpressionKind::Local(id) = expression.kind
                        && !bound.contains(&id)
                        && self
                            .layouts
                            .layout(self.monotypes, self.shapes, expression.monotype)
                            .width
                            > 0
                    {
                        touches = true;
                    }
                });
                touches
            });
            !touches_others
                && borrowed.into_iter().all(|local| {
                    !self.holds_maps(local.monotype) || self.only_peeked(local.id, scope)
                })
        });
        only_read.then_some(self.shapes[&map].value)
    }

    /// Whether a local is only read in `scope`, by no closure.
    fn only_peeked(&mut self, local: LocalId, scope: Scope<'p>) -> bool {
        let captured = scope.expressions().into_iter().any(|body| {
            let mut captured = false;
            visit(body, &mut |expression| {
                if let ExpressionKind::Lambda { body, .. } = &expression.kind {
                    visit(body, &mut |inner| {
                        captured |= matches!(inner.kind, ExpressionKind::Local(id) if id == local);
                    });
                }
            });
            captured
        });
        if captured {
            return false;
        }
        let (layouts, monotypes, shapes) = (&mut self.layouts, self.monotypes, self.shapes);
        let mut holds = |monotype| layouts.layout(monotypes, shapes, monotype).width > 0;
        let mut ignored = FxHashSet::default();
        let mut reads = Reads {
            program: self.program,
            operations: self.operations,
            readers: self.readers,
            holds: &mut holds,
            copies: &mut ignored,
            copying: None,
        };
        let usage = uniqueness::usage(&mut reads, local, None, &FxHashSet::default(), scope);
        matches!(usage, uniqueness::Usage::Untouched | uniqueness::Usage::Peeked)
    }

    fn binds_maps(&mut self, pattern: &Pattern) -> bool {
        let mut locals = vec![];
        pattern_locals(pattern, &mut locals);
        locals.into_iter().any(|local| self.holds_maps(local.monotype))
    }

    /// The slots of a value of type `monotype` that a pattern takes apart, when the pattern has
    /// that type; a pattern of another type, on a newtype the program sees through, makes the
    /// value's maps trees.
    fn matched(
        &mut self,
        slots: Option<&[Node]>,
        pattern: &Pattern,
        monotype: MonotypeId,
    ) -> Option<Slots> {
        let slots = slots?;
        if pattern.monotype == monotype || self.knotted_alike(pattern.monotype, monotype) {
            return Some(slots.to_vec());
        }
        let why = self.because(
            Reason::StoredInContainer,
            None,
            None,
            "matched by a pattern of another type, such as a newtype's",
        );
        self.force_trees(slots, &why);
        None
    }

    /// An expression whose value, if it holds maps, goes somewhere only a tree may go.
    fn expression(&mut self, expression: &'p Expression) {
        stack::guarded(|| self.expression_on_stack(expression));
    }

    fn expression_on_stack(&mut self, expression: &'p Expression) {
        if self.holds_maps(expression.monotype) {
            let slots = self.value(expression);
            if slots.iter().any(|&node| {
                let root = self.root(node);
                self.objects[root]
            }) {
                let why = self.escape_why(At::of(expression));
                self.force_object_trees(&slots, &why);
            }
            self.force_knotted_trees(expression, &slots);
            self.escapes.push((slots, At::of(expression)));
            return;
        }
        match &expression.kind {
            ExpressionKind::Function(id) => self.opaque_function(*id, expression),
            ExpressionKind::Apply { function, arguments } => {
                if let Some(operation) = self.operation(function, arguments) {
                    self.operation_value(expression, function, operation, arguments, &[]);
                    return;
                }
                if let Some(id) = self.called(function, arguments.len()) {
                    self.arguments(expression, id, arguments);
                    return;
                }
                self.expression_children(expression);
            }
            ExpressionKind::Access { record, .. } if self.holds_maps(record.monotype) => {
                // A field that holds no map, read from a record that holds some.
                self.value(record);
            }
            ExpressionKind::Let { bindings, body } => {
                self.bindings(expression, bindings);
                self.expression(body);
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                self.scrutinees(scrutinees, alternatives);
                for body in alternative_bodies(alternatives) {
                    self.expression(body);
                }
            }
            ExpressionKind::Foreign { foreign, arguments }
                if let Some(operation) = self.array_operation(foreign, arguments) =>
            {
                self.array_operation_node(operation, arguments);
            }
            ExpressionKind::Foreign { foreign, arguments }
                if ObjectOperation::of(foreign, arguments).is_some() =>
            {
                let Some(operation) = ObjectOperation::of(foreign, arguments) else {
                    unreachable!("invariant violated: an object operation that is none")
                };
                self.object_operation_node(operation, arguments);
            }
            ExpressionKind::Foreign { arguments, .. }
                if arguments
                    .iter()
                    .any(|argument| self.applied_callback(expression, argument).is_some()) =>
            {
                for argument in arguments {
                    match self.applied_callback(expression, argument) {
                        Some((function, applied)) => self.partly_applied(function, applied),
                        None => self.expression(argument),
                    }
                }
            }
            ExpressionKind::Lambda { parameters, .. } => {
                self.bound_trees(parameters, Reason::UnknownCode, "a parameter of a closure");
                self.expression_children(expression);
            }
            ExpressionKind::EffectBind { action, local, body } => {
                self.effect_bind(action, local, body);
                self.expression(body);
            }
            ExpressionKind::EffectEach { element: local, .. } => {
                self.bound_trees(
                    std::slice::from_ref(local),
                    Reason::ForeignOrEffect,
                    "an element an effect walks",
                );
                self.expression_children(expression);
            }
            _ => self.expression_children(expression),
        }
    }

    /// `local <- action`: a local bound to the maps of what a foreign hands back is that
    /// value, the others are trees.
    fn effect_bind(&mut self, action: &'p Expression, local: &'p Local, body: &'p Expression) {
        if let ExpressionKind::Foreign { foreign, arguments } = &action.kind
            && let Some(operation) = ObjectOperation::of(foreign, arguments)
            && operation.answers_map()
            && self.is_map(local.monotype)
        {
            let node = self.object_operation_node(operation, arguments);
            let bound = self.local(local.id, local.monotype);
            self.join(bound[0], node);
            return;
        }
        let result = self.monotypes.effect_result(action.monotype).unwrap_or(action.monotype);
        let handed = match &action.kind {
            ExpressionKind::Foreign { foreign, arguments } if self.holds_maps(local.monotype) => {
                handed_back(foreign, arguments, result).map(|_| (*foreign, arguments))
            }
            _ => None,
        };
        let Some((foreign, arguments)) = handed else {
            self.bound_trees(
                std::slice::from_ref(local),
                Reason::ForeignOrEffect,
                "bound from an effect",
            );
            self.expression(action);
            return;
        };
        let bound = self.local(local.id, local.monotype);
        self.hand_back(foreign, arguments, result, bound.clone());
        self.require_linear(&bound, local, Scope::Run(body));
    }

    /// The maps a foreign hands back ([`HandsBack`]) flow from its argument, or from what its
    /// callback answers, to `to`, converted there where `to` is a tree.
    fn hand_back(
        &mut self,
        foreign: &Foreign,
        arguments: &'p [Expression],
        result: MonotypeId,
        to: Slots,
    ) {
        let (handed, at) = self.handed_back(foreign, arguments, result);
        self.soft(handed, to, Flow::Argument, at);
    }

    /// The maps of the value a foreign hands back ([`HandsBack`]): those of its argument, or
    /// those its callback answers. The callback may run any number of times, so what it reads of
    /// the maps it closes over must stay as it is ([`uniqueness`]'s closures that only read).
    fn handed_back(
        &mut self,
        foreign: &Foreign,
        arguments: &'p [Expression],
        result: MonotypeId,
    ) -> (Slots, &'p Expression) {
        let Some(handed) = handed_back(foreign, arguments, result) else {
            unreachable!("invariant violated: a foreign hands nothing back")
        };
        let (HandsBack::Argument(position) | HandsBack::Called(position)) = handed;
        for (index, argument) in arguments.iter().enumerate() {
            if index != position {
                self.expression(argument);
            }
        }
        let argument = &arguments[position];
        match (&argument.kind, handed) {
            (ExpressionKind::Lambda { parameters, body }, HandsBack::Called(_)) => {
                self.bound_trees(parameters, Reason::UnknownCode, "a parameter of a callback");
                (self.value(body), body)
            }
            _ => (self.value(argument), argument),
        }
    }

    fn bound_trees(&mut self, locals: &[Local], reason: Reason, detail: &str) {
        for local in locals {
            if self.holds_maps(local.monotype) {
                let slots = self.local(local.id, local.monotype);
                let why = self.because(reason, None, Some(local), detail);
                self.force_trees(&slots, &why);
            }
        }
    }

    fn expression_children(&mut self, expression: &'p Expression) {
        let mut children = vec![];
        for_each_child(expression, &mut |child| children.push(child));
        if let ExpressionKind::Apply { function, .. } = &expression.kind
            && let ExpressionKind::Function(id) = function.kind
        {
            // Called with other than all its parameters.
            self.opaque_function(id, expression);
            children.retain(|child| !std::ptr::eq(*child, function.as_ref()));
        }
        if let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind {
            self.scrutinees(scrutinees, alternatives);
            for body in alternative_bodies(alternatives) {
                self.expression(body);
            }
            return;
        }
        if let ExpressionKind::Let { bindings, body } = &expression.kind {
            self.bindings(expression, bindings);
            self.expression(body);
            return;
        }
        for child in children {
            self.expression(child);
        }
    }

    /// Settles which webs are Go maps, until every local of a Go map is converted to a tree only
    /// where nothing writes or passes on the map after ([`Ordering`]). A Go map whose order is
    /// read where something does is kept in order instead, so that the read needs no tree, and
    /// is a tree only if that is not enough.
    fn decide(mut self) -> Decided {
        let program = self.program;
        let repetition = self.repetition.get_or_init(|| Repetition::of(program));
        loop {
            let settled = self.settle(Hope::None);
            let mut forced = vec![];
            let native = self.linear.iter().filter_map(|linear| {
                let root = root_of(&mut self.parents, linear.node);
                (!settled.tree[root]).then_some((linear, root))
            });
            let native: Vec<(&Linear, Node)> = native.collect();
            let ordered = self.ordered_uses(&native, &settled.to_tree);
            for ((linear, root), ordered) in native.into_iter().zip(ordered) {
                let frozen = self.frozen.contains(&root)
                    && converted_once(root, &settled, repetition, &mut self.parents);
                if !ordered && !frozen {
                    forced.push((linear.node, linear.local));
                }
            }
            if forced.is_empty() {
                let walked = self.accumulators_of_walked_trees(&settled);
                if !walked.is_empty() {
                    for (node, why) in walked {
                        self.force_tree(node, why);
                    }
                    continue;
                }
                let copied = self.copied_only_into_trees(&settled);
                if !copied.is_empty() {
                    for node in copied {
                        let why = self.copied_why(&settled, node);
                        self.force_tree(node, why);
                    }
                    continue;
                }
                let mut refused = self.converted_captures(&settled);
                refused.extend(self.refused_conversions(&settled, repetition));
                if refused.is_empty() {
                    refused = self.sorted_again(&settled, repetition);
                }
                if refused.is_empty() {
                    return self.decided(settled);
                }
                for (node, why) in refused {
                    self.force_tree(node, why);
                }
                continue;
            }
            let reads_order = self.reads_order(&settled.tree, self.walks_kept_in_order);
            for (node, local) in forced {
                let root = self.root(node);
                if reads_order[root] && !settled.ordered[root] {
                    self.ordered_roots.insert(root);
                } else {
                    let why = self.converted_then_used(&settled, root, local);
                    self.force_tree(node, why);
                }
            }
        }
    }

    fn ordered_uses(&self, native: &[(&Linear, Node)], to_tree: &FxHashSet<At>) -> Vec<bool> {
        let (program, operations, readers) = (self.program, self.operations, self.readers);
        let (monotypes, shapes, layouts) = (self.monotypes, self.shapes, &self.layouts);
        let ordered = native.par_iter().map_init(
            || layouts.sharing_unfoldings(),
            |own, (linear, _)| {
                let mut holds = |monotype| own.holds_maps(layouts, monotypes, shapes, monotype);
                let mut ordering =
                    Ordering { program, operations, readers, to_tree, holds: &mut holds };
                is_linear(&mut ordering, linear.local, &linear.path, linear.scope.scope())
            },
        );
        ordered.collect()
    }

    /// The Go maps that folds of maps walked as trees answer, with why: a Go map is walked as a
    /// tree unless it is kept in order, and a tree's fold hands on what its step answers, a tree.
    fn accumulators_of_walked_trees(&mut self, settled: &Settled) -> Vec<(Node, Why)> {
        let mut trees = vec![];
        for (walked, accumulator, why) in self.walked.clone() {
            let walked = self.root(walked);
            if !settled.tree[walked] && settled.ordered[walked] {
                continue;
            }
            for node in accumulator {
                if !settled.tree[self.root(node)] {
                    trees.push((node, why.clone()));
                }
            }
        }
        trees
    }

    /// The Go maps that are only filtered or mapped into trees: their copies are the trees'
    /// own operations on the tree they are converted to where they are made, rather than Go map
    /// loops that the trees they make are converted from. A copy makes a tree where its map is
    /// one, or a Go map that only walks read, which convert it, and that goes nowhere else.
    fn copied_only_into_trees(&mut self, settled: &Settled) -> Vec<Node> {
        if self.copy_nodes.is_empty() {
            return vec![];
        }
        let tree = &settled.tree;
        // The webs some operation needs native: one that is no copy, or a walk kept in order or
        // that walks its entries sorted, being the only read of its order.
        let mut order_reads: FxHashMap<Node, usize> = FxHashMap::default();
        for (id, node) in self.calls.clone() {
            if self.operations[&id].reads_order() {
                *order_reads.entry(self.root(node)).or_default() += 1;
            }
        }
        let mut needed = FxHashSet::default();
        for (id, node) in self.calls.clone() {
            let root = self.root(node);
            let operation = self.operations[&id];
            let walked_sorted = order_reads.get(&root) == Some(&1);
            if !operation.copies() && (!operation.walks() || settled.ordered[root] || walked_sorted)
            {
                needed.insert(root);
            }
        }
        let copies = self.copy_nodes.clone();
        let copies: FxHashSet<(Node, Node)> =
            copies.into_iter().map(|(from, made)| (self.root(from), self.root(made))).collect();
        let mut flows = vec![];
        for edge in &self.soft {
            for (&from, &to) in edge.from.iter().zip(&edge.to) {
                let (from, to) = (root_of(&mut self.parents, from), root_of(&mut self.parents, to));
                if from != to && !tree[from] && !tree[to] && !copies.contains(&(from, to)) {
                    flows.push((from, to));
                }
            }
        }
        // A web that flows on to a needed one is needed to make it.
        loop {
            let before = needed.len();
            for &(from, to) in &flows {
                if needed.contains(&to) {
                    needed.insert(from);
                }
            }
            if needed.len() == before {
                break;
            }
        }
        let mut into_trees = FxHashSet::default();
        for (from, made) in self.copy_nodes.clone() {
            let (from, made) = (self.root(from), self.root(made));
            if tree[from] {
                continue;
            }
            match tree[made] || !needed.contains(&made) {
                true => into_trees.insert(from),
                false => needed.insert(from),
            };
        }
        into_trees.retain(|root| !needed.contains(root));
        into_trees.into_iter().collect()
    }

    /// The roots of the Go maps that nothing writes and that are sorted into trees more often
    /// than their lookups repay, each with why: those trees from the start.
    ///
    /// A family is the Go maps that nothing writes ([`Webs::frozen_webs`]) and that one hands to
    /// another: a map, the parameters and locals it reaches, and its filters and maps of values,
    /// which are as frozen. Each walk in order, fold or `keys` of one of them converts it to a
    /// tree, sorting all its keys again, where the tree's own filters and maps keep the order
    /// they were given: as trees, the family is sorted once, where it is made of the Go map
    /// that built it. What a Go map gains is its lookups, by a hash rather than down a path of
    /// comparisons; one in code that runs once gains nothing that counts, one in code that runs
    /// repeatedly, as a callback over the map does, about half of what a conversion of `String`
    /// keys costs. So a family stays Go maps while its conversions after the first cost no more
    /// than its repeated lookups gain ([`Webs::sort_as_lookups`]).
    fn sorted_again(&mut self, settled: &Settled, repetition: &Repetition) -> Vec<(Node, Why)> {
        let mut families: Vec<Node> = (0..self.parents.len()).collect();
        let frozen = |webs: &mut Self, node: Node| {
            let root = webs.root(node);
            let go_map = !settled.tree[root] && !settled.ordered[root];
            (go_map && webs.frozen.contains(&root)).then_some(root)
        };
        for index in 0..self.soft.len() {
            let pairs: Vec<(Node, Node)> = {
                let edge = &self.soft[index];
                edge.from.iter().copied().zip(edge.to.iter().copied()).collect()
            };
            for (from, to) in pairs {
                if let (Some(from), Some(to)) = (frozen(self, from), frozen(self, to)) {
                    let (from, to) = (root_of(&mut families, from), root_of(&mut families, to));
                    families[to] = from;
                }
            }
        }
        let mut sorts: FxHashMap<Node, FxHashSet<At>> = FxHashMap::default();
        for converted in &settled.converted_slots {
            if converted.into_native {
                continue;
            }
            let Some(web) = frozen(self, converted.from) else { continue };
            sorts.entry(root_of(&mut families, web)).or_default().insert(converted.at);
        }
        sorts.retain(|_, sorts| sorts.len() > 1);
        if sorts.is_empty() {
            return vec![];
        }
        // The lookups in code that runs repeatedly, and how many of them a sort costs as much as.
        let mut gains: FxHashMap<Node, (usize, usize)> = FxHashMap::default();
        for (node, at, sort) in self.lookups.clone() {
            let Some(web) = frozen(self, node) else { continue };
            if repetition.scope(at).is_some_and(|scope| repetition.repeats(scope)) {
                let gain = gains.entry(root_of(&mut families, web)).or_insert((0, sort));
                *gain = (gain.0 + 1, gain.1.max(sort));
            }
        }
        let mut sorted_again = vec![];
        for (family, sorts) in sorts {
            let (lookups, sort) = gains.get(&family).copied().unwrap_or((0, 1));
            if (sorts.len() - 1) * sort <= lookups {
                continue;
            }
            let why = self.sorted_again_why(&sorts);
            for node in 0..self.parents.len() {
                let Some(web) = frozen(self, node) else { continue };
                if web == node && root_of(&mut families, web) == family {
                    sorted_again.push((web, why.clone()));
                }
            }
        }
        sorted_again
    }

    /// How many lookups in code that runs repeatedly a sort of a map of type `map` costs as much
    /// as ([`SORT_AS_LOOKUPS`]): one where its keys compare in an instruction.
    fn sort_as_lookups(&self, map: MonotypeId) -> usize {
        let Some(shape) = self.shapes.get(&map) else { return SORT_AS_LOOKUPS };
        let word = matches!(
            self.monotypes.get(shape.key),
            Monotype::Int | Monotype::Char | Monotype::Number | Monotype::Int64 | Monotype::UInt64
        );
        if word { 1 } else { SORT_AS_LOOKUPS }
    }

    /// The nodes of the conversions in code that runs repeatedly, which are refused, each with
    /// why ([`How::ConvertsInLoop`]).
    fn refused_conversions(
        &mut self,
        settled: &Settled,
        repetition: &Repetition,
    ) -> Vec<(Node, Why)> {
        let mut refused = vec![];
        let mut leaving: FxHashMap<Node, Vec<RepetitionScope>> = FxHashMap::default();
        let mut leaving_why: FxHashMap<Node, Why> = FxHashMap::default();
        for converted in &settled.converted_slots {
            let Some(scope) = repetition.scope(converted.at) else { continue };
            if !repetition.repeats(scope)
                || converted.into_native && self.loop_entries.contains(&converted.at)
            {
                continue;
            }
            let why = self.conversion_why(settled, converted, How::ConvertsInLoop, None);
            if converted.into_native {
                refused.extend([(converted.from, why.clone()), (converted.to, why)]);
            } else {
                let web = root_of(&mut self.parents, converted.from);
                leaving.entry(web).or_default().push(scope);
                leaving_why.entry(web).or_insert(why);
            }
        }
        if leaving.is_empty() {
            return refused;
        }
        for (&expression, slots) in &self.expressions {
            let Some(scope) = repetition.scope(expression) else { continue };
            for &node in slots {
                let web = root_of(&mut self.parents, node);
                let Some(conversions) = leaving.get(&web) else { continue };
                if conversions.iter().any(|&converted| repetition.encloses(scope, converted)) {
                    refused.push((node, leaving_why.get(&web).cloned().flatten()));
                }
            }
        }
        refused
    }

    /// Which webs are Go maps as the facts stand: a web is a tree when it must be, or when a
    /// tree reaches a parameter or a field of it; a Go map reaching a tree's parameter or field,
    /// and every escape of one, becomes a tree there; a tree that seeds a fold that is a Go map
    /// becomes one there.
    fn settle(&mut self, hope: Hope) -> Settled {
        let fixed = self.fixed();
        let tree = (0..self.parents.len()).map(|node| {
            let root = self.root(node);
            self.tree[root]
        });
        let mut tree: Vec<bool> = tree.collect();
        let handed: Vec<Vec<(Node, Node)>> = match hope {
            Hope::Results => {
                let handed = self.sites.iter().map(|site| {
                    let handed = site.handed.iter().map(|&(from, to)| {
                        (root_of(&mut self.parents, from), root_of(&mut self.parents, to))
                    });
                    handed.collect()
                });
                handed.collect()
            }
            Hope::None | Hope::Calls => vec![],
        };
        // Whether a call hands a Go map to a parameter of its callee that could take one, so
        // that a variant of the callee could take it and give Go maps back.
        let hands_on_hoped_maps = |call: At, tree: &[bool]| {
            self.site_of.get(&call).is_some_and(|&site| {
                handed[site].iter().any(|&(from, to)| !tree[from] && !self.could_take[to])
            })
        };
        // Each web a tree reaches, with the web it comes from and the edge it takes, while
        // explaining; no edge for the maps a map holds.
        let explaining = self.explaining.is_some();
        let mut flows: Vec<(Node, Node, Option<usize>)> = vec![];
        loop {
            let mut changed = false;
            for &(node, ref webs) in &fixed.handing {
                if !tree[node] {
                    continue;
                }
                for &web in webs {
                    if !tree[web] {
                        tree[web] = true;
                        changed = true;
                        if explaining {
                            flows.push((web, node, None));
                        }
                    }
                }
            }
            for (index, edge) in self.soft.iter().enumerate() {
                let passes_trees = match edge.flow {
                    Flow::Argument => true,
                    Flow::Call => hope != Hope::Calls,
                    Flow::Result => match hope {
                        Hope::None => true,
                        Hope::Results => !hands_on_hoped_maps(edge.at, &tree),
                        Hope::Calls => false,
                    },
                    Flow::Seed | Flow::Merged => false,
                };
                let passes_back = match edge.flow {
                    Flow::Argument | Flow::Seed | Flow::Merged => true,
                    Flow::Call => hope == Hope::None,
                    Flow::Result => passes_trees,
                };
                if !passes_trees && !passes_back {
                    continue;
                }
                let pairs = &fixed.pairs[fixed.edge_pairs[index]..fixed.edge_pairs[index + 1]];
                for &(from, to) in pairs {
                    let object = self.objects[from] || self.objects[to];
                    let forward = passes_trees
                        || (object && matches!(edge.flow, Flow::Seed | Flow::Merged))
                        || self.arrays[to];
                    if forward && tree[from] && !tree[to] {
                        tree[to] = true;
                        changed = true;
                        if explaining {
                            flows.push((to, from, Some(index)));
                        }
                    }
                    if object && passes_back && tree[to] && !tree[from] {
                        tree[from] = true;
                        changed = true;
                        if explaining {
                            flows.push((from, to, Some(index)));
                        }
                    }
                }
            }
            if !changed {
                break;
            }
        }
        let idle = self.drop_idle_webs(&mut tree, hope);
        let ordered = self.ordered_webs(&tree);
        let mut order_reads: FxHashMap<Node, usize> = FxHashMap::default();
        for &(node, _) in &self.ordering {
            *order_reads.entry(root_of(&mut self.parents, node)).or_default() += 1;
        }
        let mut read_as_trees = vec![];
        for &(node, at) in &self.ordering {
            let root = root_of(&mut self.parents, node);
            let walked_sorted = self.walked_at.contains(&at) && order_reads[&root] == 1;
            if !tree[root] && !ordered[root] && !walked_sorted {
                read_as_trees.push(at);
            }
        }
        let mut representation = |node: Node| {
            let root = root_of(&mut self.parents, node);
            if tree[root] {
                Representation::Tree
            } else if ordered[root] {
                Representation::Ordered
            } else {
                Representation::GoMap
            }
        };
        // An expression may both take its value from elsewhere (a call's result, a field) and
        // hand it on (an argument, a field): it converts from the first to the second. A map
        // whose order is read but that is not kept in order is the tree there.
        let mut ends = fixed.ends.clone();
        for at in read_as_trees {
            ends.entry(at).or_default().2 = true;
        }
        let mut conversions: FxHashMap<At, Conversion> = FxHashMap::default();
        let mut converted_slots = vec![];
        for (at, (from_edge, to_edge, escaped)) in ends {
            let own = &self.expressions[&at];
            let from_slots = from_edge.map_or(own, |edge| &self.soft[edge].from);
            let to_slots = to_edge.map_or(own, |edge| &self.soft[edge].to);
            // A union reads the other map as it is, a tree as well, into a native map: only a tree
            // it is added to takes a tree. The expression is then the tree it is given.
            let merged = to_edge.is_some_and(|edge| self.soft[edge].flow == Flow::Merged);
            let read_as_is = merged
                && !escaped
                && (from_edge.is_none()
                    || own.iter().all(|&node| representation(node) == Representation::Tree));
            let kept = |from: Representation, to: Representation| {
                from == to || read_as_is && from == Representation::Tree
            };
            let differs = match escaped {
                true => {
                    from_slots.len() != own.len()
                        || from_slots.iter().any(|&node| representation(node).is_native())
                }
                false => {
                    from_slots.len() != to_slots.len()
                        || from_slots
                            .iter()
                            .zip(to_slots)
                            .any(|(&from, &to)| !kept(representation(from), representation(to)))
                }
            };
            if !differs {
                continue;
            }
            let from: Representations =
                from_slots.iter().map(|&node| representation(node)).collect();
            let to = if escaped {
                vec![Representation::Tree; own.len()]
            } else {
                let to = to_slots.iter().zip(&from).map(|(&node, &from)| {
                    let to = representation(node);
                    if kept(from, to) { from } else { to }
                });
                to.collect()
            };
            if from != to {
                for slot in (0..from.len()).filter(|&slot| from[slot] != to[slot]) {
                    converted_slots.push(ConvertedSlot {
                        at,
                        from: from_slots[slot],
                        to: to_slots[slot],
                        into_native: to[slot].is_native(),
                        escaped,
                    });
                }
                conversions.insert(at, Conversion { from, to });
            }
        }
        let to_tree = conversions
            .iter()
            .filter(|(_, conversion)| {
                let mut changes = conversion.from.iter().zip(&conversion.to);
                changes.any(|(&from, &to)| from.is_native() && from != to)
            })
            .map(|(&at, _)| at);
        let to_tree = to_tree.collect();
        let why = self.settled_why(&flows, &idle);
        Settled { tree, ordered, to_tree, conversions, converted_slots, why }
    }

    /// Whether the order of each native web is read, by its root: an operation reads the order
    /// of a web that it flows to or from without a conversion.
    fn reads_order(&mut self, tree: &[bool], walks: bool) -> Vec<bool> {
        let mut groups: Vec<Node> = (0..self.parents.len()).collect();
        for &(from, to) in &self.fixed().pairs {
            if !tree[from] && !tree[to] {
                let (from, to) = (root_of(&mut groups, from), root_of(&mut groups, to));
                groups[to] = from;
            }
        }
        let mut read = FxHashSet::default();
        let ordering = self.ordering.iter().map(|&(node, _)| node);
        let read_nodes: Vec<Node> = match walks {
            true => ordering.collect(),
            false => self.searched.clone(),
        };
        for node in read_nodes {
            let root = root_of(&mut self.parents, node);
            read.insert(root_of(&mut groups, root));
        }
        let reads_order = (0..self.parents.len()).map(|node| {
            let root = root_of(&mut self.parents, node);
            !tree[root] && read.contains(&root_of(&mut groups, root))
        });
        reads_order.collect()
    }

    /// The native webs kept in order: those chosen to be ([`Webs::decide`]), and every native
    /// web that one of them flows to or from, which is the same map there.
    fn ordered_webs(&mut self, tree: &[bool]) -> Vec<bool> {
        let mut ordered = vec![false; self.parents.len()];
        if self.ordered_roots.is_empty() {
            return ordered;
        }
        for &root in &self.ordered_roots {
            ordered[root] = !tree[root];
        }
        let fixed = self.fixed();
        loop {
            let mut changed = false;
            for &(from, to) in &fixed.pairs {
                if !tree[from] && !tree[to] && ordered[from] != ordered[to] {
                    ordered[from] = true;
                    ordered[to] = true;
                    changed = true;
                }
            }
            if !changed {
                return ordered;
            }
        }
    }

    fn decided(mut self, settled: Settled) -> Decided {
        let mut native_nodes = FxHashSet::default();
        let mut ordered_nodes = FxHashSet::default();
        for node in 0..self.parents.len() {
            let root = root_of(&mut self.parents, node);
            if !settled.tree[root] {
                native_nodes.insert(root);
                if settled.ordered[root] {
                    ordered_nodes.insert(root);
                }
            }
        }
        Decided {
            native_nodes,
            ordered_nodes,
            expressions: self.expressions,
            locals: self.locals,
            results: self.results,
            conversions: settled.conversions,
            parents: self.parents,
            calls: self.calls,
            sites: self.sites,
            copies: self.copies,
            knots: self.knots,
            built_anew: self.built_anew,
            why: settled.why,
            web_sites: self.web_sites,
        }
    }
}

struct Settled {
    tree: Vec<bool>,
    /// Whether each native web is kept in order, by its root.
    ordered: Vec<bool>,
    /// The expressions where some Go map, or map kept in order, becomes a tree.
    to_tree: FxHashSet<At>,
    conversions: FxHashMap<At, Conversion>,
    converted_slots: Vec<ConvertedSlot>,
    /// Why each tree is one, by its root, while explaining.
    why: Vec<Why>,
}

struct ConvertedSlot {
    at: At,
    from: Node,
    to: Node,
    into_native: bool,
    /// Whether the map goes where only a tree may go there, rather than to another web.
    escaped: bool,
}

impl Webs<'_> {
    /// Keeps as trees the Go maps that no map operation reads or writes, wherever they flow:
    /// made empty and converted, they would only cost the conversion.
    ///
    /// Under a [`Hope`], a call reaches the maps of a variant its callee may have, which may be
    /// Go maps where its callee's are trees, and so every map a value flows to counts. It gives
    /// the webs it keeps as trees.
    fn drop_idle_webs(&mut self, tree: &mut [bool], hope: Hope) -> Vec<Node> {
        let mut idle = vec![];
        let mut groups: Vec<Node> = (0..self.parents.len()).collect();
        let hoped = hope != Hope::None;
        for &(from, to) in &self.fixed().pairs {
            if hoped || (!tree[from] && !tree[to]) {
                let (from, to) = (root_of(&mut groups, from), root_of(&mut groups, to));
                groups[to] = from;
            }
        }
        let mut busy = FxHashSet::default();
        for &node in &self.operated {
            let root = root_of(&mut self.parents, node);
            busy.insert(root_of(&mut groups, root));
        }
        for node in 0..self.parents.len() {
            let root = root_of(&mut self.parents, node);
            if !tree[root] && !busy.contains(&root_of(&mut groups, root)) {
                tree[root] = true;
                idle.push(root);
            }
        }
        idle
    }
}

/// How many lookups in code that runs repeatedly a conversion of a Go map to a tree costs as
/// much as ([`Webs::sorted_again`]), where the keys are not machine words. Sorting the keys takes
/// some comparisons for each, as many as a lookup in the tree does, and building the tree
/// allocates a node for each; a hash lookup spares only the comparisons, and hashes the key
/// instead. Measured at 100,000 `String` keys, a conversion took about as long as two loops of
/// lookups gained; at `Int` keys, which compare in an instruction, about one.
const SORT_AS_LOOKUPS: usize = 2;

/// Whether the web at `root`, which is never written ([`Webs::frozen_webs`]), is converted to a
/// tree in one place at most, in code that does not run repeatedly: its locals may read and hand
/// it on anywhere else, as nothing changes it, but each conversion sorts it again.
fn converted_once(
    root: Node,
    settled: &Settled,
    repetition: &Repetition,
    parents: &mut [Node],
) -> bool {
    let mut leaving = settled
        .converted_slots
        .iter()
        .filter(|converted| !converted.into_native && root_of(parents, converted.from) == root);
    match (leaving.next(), leaving.next()) {
        (None, _) => true,
        (Some(converted), None) => {
            repetition.scope(converted.at).is_none_or(|scope| !repetition.repeats(scope))
        }
        _ => false,
    }
}

/// Whether a local uses the map it holds, by the labels that lead to it, linearly in `scope`.
fn is_linear(shapes: &mut impl Shapes, local: LocalId, path: &[SmolStr], scope: Scope<'_>) -> bool {
    if path.is_empty() {
        uniqueness::is_unique(shapes, local, &[], scope, &Forced::default())
    } else {
        uniqueness::is_unique_path(shapes, local, path, scope)
    }
}

/// The type of a record's field.
fn field_type(monotypes: &Monotypes, record: MonotypeId, label: &str) -> MonotypeId {
    match monotypes.get(record) {
        Monotype::Record(fields) => fields
            .iter()
            .find(|field| field.label == label)
            .map(|field| field.monotype)
            .expect("invariant violated: an update of a field the record lacks"),
        _ => unreachable!("invariant violated: an update of no record"),
    }
}

fn root_of(parents: &mut [Node], node: Node) -> Node {
    let mut root = node;
    while parents[root] != root {
        root = parents[root];
    }
    root
}

fn is_fold_left(foreign: &Foreign, arguments: &[Expression]) -> bool {
    let Foreign::Call { boundary, .. } = foreign else { return false };
    if boundary.iteration != Some(Iteration::FoldLeft) || arguments.len() != 3 {
        return false;
    }
    matches!(
        &arguments[0].kind,
        ExpressionKind::Lambda { parameters, .. }
            if parameters.len() == 2 && parameters[0].monotype == arguments[1].monotype
    )
}

/// Whether the argument is the seed of a fold, which a closure that runs the fold reads when the
/// fold starts from a copy of it ([`Decided::copies`]).
fn seeds(call: &Expression, argument: &Expression) -> bool {
    match &call.kind {
        ExpressionKind::Foreign { foreign, arguments } => {
            is_fold_left(foreign, arguments) && std::ptr::eq(&arguments[1], argument)
        }
        _ => false,
    }
}

fn taken_entries(program: &Program) -> FxHashSet<At> {
    let mut taken = FxHashSet::default();
    for function in &program.functions {
        visit(&function.body, &mut |expression| {
            let ExpressionKind::Foreign { foreign: Foreign::ArrayUpdated, arguments } =
                &expression.kind
            else {
                return;
            };
            let [index, value, array] = arguments.as_slice() else { return };
            let ExpressionKind::Local(array) = array.kind else { return };
            if !matches!(index.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_)) {
                return;
            }
            visit(value, &mut |read| {
                if let ExpressionKind::Foreign { foreign, arguments } = &read.kind
                    && let Some(ArrayOperation::Index) = ArrayOperation::of(foreign, arguments)
                    && matches!(arguments[0].kind, ExpressionKind::Local(id) if id == array)
                    && arguments[1] == *index
                {
                    taken.insert(At::of(read));
                }
            });
        });
    }
    taken
}

fn called_around_operations(
    program: &Program,
    operations: &FxHashMap<FunctionId, MapOperation>,
) -> Vec<bool> {
    let mut called = vec![false; program.functions.len()];
    let mut pending = vec![program.entry];
    while let Some(id) = pending.pop() {
        if std::mem::replace(&mut called[id.0 as usize], true) || operations.contains_key(&id) {
            continue;
        }
        visit(&program.function(id).body, &mut |expression| {
            if let ExpressionKind::Function(callee) = expression.kind
                && !called[callee.0 as usize]
            {
                pending.push(callee);
            }
        });
    }
    called
}

fn is_built_anew(operations: &FxHashMap<FunctionId, MapOperation>, value: &Expression) -> bool {
    match &value.kind {
        ExpressionKind::Literal(_) | ExpressionKind::Unit => true,
        ExpressionKind::Record(fields) => {
            fields.iter().all(|(_, field)| is_built_anew(operations, field))
        }
        ExpressionKind::Construct { arguments, .. } | ExpressionKind::Array(arguments) => {
            arguments.iter().all(|argument| is_built_anew(operations, argument))
        }
        ExpressionKind::Coerce(inner) => is_built_anew(operations, inner),
        ExpressionKind::Function(id) => operations.get(id) == Some(&MapOperation::Empty),
        _ => false,
    }
}

enum Entry {
    Value,
    Change,
}

fn entry_argument(operation: MapOperation, position: usize) -> Option<Entry> {
    match (operation, position) {
        (MapOperation::Singleton | MapOperation::Insert, 1) | (MapOperation::InsertWith, 2) => {
            Some(Entry::Value)
        }
        (MapOperation::InsertWith | MapOperation::Alter | MapOperation::Update, 0) => {
            Some(Entry::Change)
        }
        _ => None,
    }
}

fn alternative_bodies(alternatives: &[Alternative]) -> Vec<&Expression> {
    let mut bodies = vec![];
    for alternative in alternatives {
        match &alternative.body {
            Guarded::Unconditional(body) => bodies.push(body),
            Guarded::Guards(branches) => bodies.extend(branches.iter().map(|branch| &branch.body)),
        }
    }
    bodies
}

/// The map operation a call is, called with all its arguments: `difference` and `unionWith` only
/// of two maps of one type.
fn map_operation(
    operations: &FxHashMap<FunctionId, MapOperation>,
    function: &Expression,
    arguments: &[Expression],
) -> Option<MapOperation> {
    let ExpressionKind::Function(id) = function.kind else { return None };
    let operation = *operations.get(&id)?;
    if operation.arity() != arguments.len() {
        return None;
    }
    if let (Some(map), Some(other)) = (operation.map_position(), operation.other_position())
        && arguments[map].monotype != arguments[other].monotype
    {
        return None;
    }
    Some(operation)
}

struct Readers {
    parameters: FxHashSet<LocalId>,
    /// The parameters that their functions only read on their ways to some constructors of
    /// their results, with those constructors ([`Summaries::answering`]).
    answering: FxHashMap<LocalId, Vec<usize>>,
    handing: FxHashSet<MonotypeId>,
    taken: FxHashSet<At>,
}

/// The parameters that passing a map, or a record holding maps, to is a read of it: those their
/// functions borrow ([`Summaries`]), keeping nothing of what they are passed.
///
/// Where maps hold maps, a function that answers maps may answer one held in a map it borrows,
/// which is no read of it.
fn readers(
    program: &Program,
    monotypes: &Monotypes,
    operations: &FxHashMap<FunctionId, MapOperation>,
    shapes: &FxHashMap<MonotypeId, MapShape>,
    summaries: &Summaries,
) -> Readers {
    let mut layouts = Layouts::new(monotypes);
    let handing = shapes.iter().filter(|(_, shape)| {
        let layout = layouts.layout(monotypes, shapes, shape.value);
        layout.width > 0 && layout.is_knotted()
    });
    let handing = handing.map(|(&map, _)| map).collect();
    let taken = taken_entries(program);
    let parameters = FxHashSet::default();
    let answering = FxHashMap::default();
    let mut readers = Readers { parameters, answering, handing, taken };
    for (index, function) in program.functions.iter().enumerate() {
        let id = FunctionId(index as u32);
        let answers_maps = ownership::Layout::of(monotypes, function.result).is_tracked();
        if operations.contains_key(&id) || (!readers.handing.is_empty() && answers_maps) {
            continue;
        }
        for (position, parameter) in function.parameters.iter().enumerate() {
            if !ownership::Layout::of(monotypes, parameter.monotype).is_tracked() {
                continue;
            }
            if summaries.borrows(program, id, position) {
                readers.parameters.insert(parameter.id);
                continue;
            }
            let answering = summaries.answering(program, id, position);
            if !answering.is_empty() {
                readers.answering.insert(parameter.id, answering.to_vec());
            }
        }
    }
    readers
}

fn pattern_locals<'p>(pattern: &'p Pattern, locals: &mut Vec<&'p Local>) {
    match &pattern.kind {
        PatternKind::Variable(local) => locals.push(local),
        PatternKind::Named { local, pattern } => {
            locals.push(local);
            pattern_locals(pattern, locals);
        }
        PatternKind::Record(fields) => {
            fields.iter().for_each(|(_, pattern)| pattern_locals(pattern, locals));
        }
        PatternKind::Array(patterns) | PatternKind::Constructor { arguments: patterns, .. } => {
            patterns.iter().for_each(|pattern| pattern_locals(pattern, locals));
        }
        PatternKind::Wildcard | PatternKind::Literal(_) => {}
    }
}

/// Whether the argument is a map that a call reads and keeps nothing of: a map operation that
/// reads, the keys `difference` takes away, or a parameter that only reads.
fn read_by(
    program: &Program,
    operations: &FxHashMap<FunctionId, MapOperation>,
    readers: &Readers,
    call: &Expression,
    argument: &Expression,
) -> bool {
    if let ExpressionKind::Foreign { foreign, arguments } = &call.kind {
        let position = arguments.iter().position(|other| std::ptr::eq(other, argument));
        if let Some(operation) = ArrayOperation::of(foreign, arguments) {
            let hands_out = operation.reads_entries()
                && readers.handing.contains(&argument.monotype)
                && !readers.taken.contains(&At::of(call));
            return operation.reads() && position == Some(operation.array_position()) && !hands_out;
        }
        let operation = ObjectOperation::of(foreign, arguments);
        return operation.is_some_and(|operation| {
            operation.reads() && position.is_some() && operation.map_position() == position
        });
    }
    let ExpressionKind::Apply { function, arguments } = &call.kind else { return false };
    let position = arguments.iter().position(|other| std::ptr::eq(other, argument));
    let Some(position) = position else { return false };
    if let Some(operation) = map_operation(operations, function, arguments) {
        let hands_out = operation.reads_entries() && readers.handing.contains(&argument.monotype);
        return match operation {
            operation if operation.other_position() == Some(position) => true,
            operation => {
                operation.reads() && operation.map_position() == Some(position) && !hands_out
            }
        };
    }
    let ExpressionKind::Function(id) = function.kind else { return false };
    let parameters = &program.function(id).parameters;
    parameters.len() == arguments.len() && readers.parameters.contains(&parameters[position].id)
}

/// Whether the argument is a map, or a record holding maps, that a call of one of the program's
/// functions only reads on its ways to a value of the constructor `constructor`.
fn read_answering(
    program: &Program,
    readers: &Readers,
    call: &Expression,
    argument: &Expression,
    constructor: usize,
) -> bool {
    let ExpressionKind::Apply { function, arguments } = &call.kind else { return false };
    let ExpressionKind::Function(id) = function.kind else { return false };
    let Some(position) = arguments.iter().position(|other| std::ptr::eq(other, argument)) else {
        return false;
    };
    let parameters = &program.function(id).parameters;
    parameters.len() == arguments.len()
        && readers
            .answering
            .get(&parameters[position].id)
            .is_some_and(|answering| answering.contains(&constructor))
}

/// What a call of a foreign hands back of its arguments, as a value of type `result`: its
/// argument of that type, or what a callback written in place answers. A foreign that Go
/// instantiates with types of its own keeps them, and is no such call.
fn handed_back(
    foreign: &Foreign,
    arguments: &[Expression],
    result: MonotypeId,
) -> Option<HandsBack> {
    let Foreign::Project { arity, type_arguments: [], hands_back: Some(handed), .. } = *foreign
    else {
        return None;
    };
    if arguments.len() != arity {
        return None;
    }
    let fits = match handed {
        HandsBack::Argument(position) => arguments[position].monotype == result,
        HandsBack::Called(position) => matches!(
            &arguments[position].kind,
            ExpressionKind::Lambda { parameters, body }
                if parameters.len() == 1 && body.monotype == result
        ),
    };
    fits.then_some(handed)
}

/// Whether the call is an array iteration, or a sort, that runs a callback on the spot.
fn runs_callback_now(call: &Expression, callback: &Expression) -> bool {
    runs_callbacks(call) && matches!(callback.kind, ExpressionKind::Lambda { .. })
}

/// Whether the call is of a foreign that runs the callbacks it is given while it runs, and keeps
/// none of them: an iteration over an array, or a sort.
fn runs_callbacks(call: &Expression) -> bool {
    let ExpressionKind::Foreign { foreign, .. } = &call.kind else { return false };
    let iterates = match foreign {
        Foreign::Call { boundary, .. } => boundary.iteration.is_some(),
        _ => false,
    };
    iterates || foreign.calls(crate::foreign::ARRAY_SORT_BY)
}

/// Whether the call runs a callback on the spot: as [`runs_callback_now`], or a map operation
/// that only reads its map, a filter, a map of values or a walk, which runs its callback while
/// it reads and keeps nothing of it.
fn runs_callback_while_reading(
    operations: &FxHashMap<FunctionId, MapOperation>,
    call: &Expression,
    callback: &Expression,
) -> bool {
    if runs_callback_now(call, callback) {
        return true;
    }
    let ExpressionKind::Apply { function, arguments } = &call.kind else { return false };
    let reads = map_operation(operations, function, arguments).is_some_and(MapOperation::reads);
    reads && matches!(callback.kind, ExpressionKind::Lambda { .. })
}

/// The uniqueness framework's view of the map operations: those that read a map only peek at it.
struct Reads<'o> {
    program: &'o Program,
    operations: &'o FxHashMap<FunctionId, MapOperation>,
    readers: &'o Readers,
    /// Which types hold maps, where a closure that only reads a local peeks at it.
    holds: &'o mut dyn FnMut(MonotypeId) -> bool,
    /// The seeds of folds such a closure reads, which the folds copy.
    copies: &'o mut FxHashSet<At>,
    /// The hand-overs taken to be copies, which are reads then ([`Webs::copied_hand_overs`]).
    copying: Option<Copying<'o>>,
}

/// Which hand-overs of a map to the program's functions [`Reads`] takes to be copies.
struct Copying<'o> {
    repetition: &'o Repetition,
    /// The hand-over that hands on the map itself.
    excluded: Option<At>,
    copied: Vec<At>,
}

impl Copying<'_> {
    /// Whether `argument` is a hand-over to one of the program's functions, called with all its
    /// parameters, or the seed of a fold, in code that runs once, which is then copied.
    fn copies(
        &mut self,
        program: &Program,
        operations: &FxHashMap<FunctionId, MapOperation>,
        call: &Expression,
        argument: &Expression,
    ) -> bool {
        let at = At::of(argument);
        let once = self.repetition.scope(at).is_some_and(|scope| !self.repetition.repeats(scope));
        let called = match &call.kind {
            ExpressionKind::Apply { function, arguments } => match function.kind {
                ExpressionKind::Function(id) => {
                    !operations.contains_key(&id)
                        && program.function(id).parameters.len() == arguments.len()
                }
                _ => false,
            },
            _ => seeds(call, argument),
        };
        if !once || !called || self.excluded == Some(at) {
            return false;
        }
        if !self.copied.contains(&at) {
            self.copied.push(at);
        }
        true
    }
}

impl Shapes for Reads<'_> {
    fn inspects(&mut self, call: &Expression, argument: &Expression) -> bool {
        read_by(self.program, self.operations, self.readers, call, argument)
            || self.copying.as_mut().is_some_and(|copying| {
                copying.copies(self.program, self.operations, call, argument)
            })
    }

    fn is_spine(&mut self, _cell: MonotypeId, _field: MonotypeId) -> bool {
        false
    }

    fn passes_locals_last(&self) -> bool {
        true
    }

    fn runs_now(&mut self, call: &Expression, callback: &Expression) -> bool {
        runs_callback_while_reading(self.operations, call, callback)
    }

    fn effects_only_peek(&self) -> bool {
        true
    }

    fn closures_keep_what_they_read(&self) -> bool {
        true
    }

    fn closures_only_read(&self) -> bool {
        true
    }

    fn only_reads(&mut self, call: &Expression, argument: &Expression) -> bool {
        if seeds(call, argument) {
            self.copies.insert(At::of(argument));
            return true;
        }
        read_by(self.program, self.operations, self.readers, call, argument)
    }

    fn holds_cells(&mut self, monotype: MonotypeId) -> bool {
        (self.holds)(monotype)
    }

    fn borrows_answering(
        &mut self,
        call: &Expression,
        argument: &Expression,
        constructor: usize,
    ) -> bool {
        read_answering(self.program, self.readers, call, argument, constructor)
    }
}

/// The order of a Go map's uses, once it is known where it becomes a tree: a conversion is the
/// local's consumption, every write and hand-over a peek, and every read nothing, so that a
/// local is linear exactly when nothing writes or hands on the map after it was converted.
struct Ordering<'o> {
    program: &'o Program,
    operations: &'o FxHashMap<FunctionId, MapOperation>,
    readers: &'o Readers,
    to_tree: &'o FxHashSet<At>,
    holds: &'o mut dyn FnMut(MonotypeId) -> bool,
}

impl Shapes for Ordering<'_> {
    fn inspects(&mut self, call: &Expression, argument: &Expression) -> bool {
        if self.to_tree.contains(&At::of(argument)) {
            return false;
        }
        matches!(call.kind, ExpressionKind::Apply { .. } | ExpressionKind::Foreign { .. })
    }

    fn ignores(&mut self, call: &Expression, argument: &Expression) -> bool {
        !self.to_tree.contains(&At::of(argument))
            && read_by(self.program, self.operations, self.readers, call, argument)
    }

    fn is_spine(&mut self, _cell: MonotypeId, _field: MonotypeId) -> bool {
        false
    }

    fn passes_locals_last(&self) -> bool {
        true
    }

    fn runs_now(&mut self, call: &Expression, callback: &Expression) -> bool {
        runs_callback_while_reading(self.operations, call, callback)
    }

    fn effects_only_peek(&self) -> bool {
        true
    }

    fn consumes_once_per_run(&self) -> bool {
        true
    }

    fn closures_keep_what_they_read(&self) -> bool {
        true
    }

    fn closures_only_read(&self) -> bool {
        true
    }

    /// A closure that reads a map, which nothing writes or hands on then, reads it as it is
    /// whenever it runs, but converts it each time it runs: that is no read.
    fn only_reads(&mut self, call: &Expression, argument: &Expression) -> bool {
        !self.to_tree.contains(&At::of(argument))
            && (seeds(call, argument)
                || read_by(self.program, self.operations, self.readers, call, argument))
    }

    fn closure_reads_count(&self) -> bool {
        false
    }

    fn holds_cells(&mut self, monotype: MonotypeId) -> bool {
        (self.holds)(monotype)
    }
}
