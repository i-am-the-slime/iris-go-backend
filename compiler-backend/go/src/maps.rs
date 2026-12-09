//! The operations of `Data.Map` that a Go map does as well as the persistent tree, at the key
//! types whose `Ord` agrees with Go's `==`, and those that only a map kept in order does.
//!
//! A `Map k v` that the program owns along its whole life and only builds, updates and queries
//! by key can be a Go `map[K]V` instead of the balanced tree ([`crate::emit`] decides which ones
//! are). Its filters and maps of values are loops over the Go map's entries, and the tree's
//! ordered walks, its folds and `any` and `all` of `Data.Foldable`, a sort of the keys away. One
//! that also asks for its least or greatest key, or the keys next to one, or that is walked in
//! order between its writes, can be a B-tree that it changes in place instead. These operations are called as functions until then, rather than copied into their
//! callers, so that every use of a map still says what it does.

use building_types::QueryResult;
use checking::TypeId;
use checking::core::Type;
use files::FileId;
use indexing::{IndexedTypeItemKind, TypeItemId};
use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use crate::context::Context;
use crate::emit::hash_maps::explain::Reason;
use crate::foreign::Foreign;
use crate::modules::Modules;
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{
    Expression, ExpressionKind, FunctionId, FunctionSpelling, Guard, Guarded, Literal, Pattern,
    PatternKind, Program,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes, expand_synonyms};
use crate::syntax::GoPackage;
use crate::types::Substitution;

/// A `Data.Map.Internal` function that a Go map does by hashing the key.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MapOperation {
    Empty,
    Singleton,
    Insert,
    InsertWith,
    Delete,
    Lookup,
    Member,
    Alter,
    Update,
    Size,
    IsEmpty,
    /// `difference m other`: `m` without the keys of `other`, a map of the same type.
    Difference,
    /// `unionWith f m other`: a new map of the entries of `m` and `other`, `f` of the two values
    /// under a key both hold, of the same type as both.
    UnionWith,
    /// `unionWith f m other` of the only version of `m`, which nothing reads after: adds the
    /// entries of `other` to `m`.
    UnionWithInPlace,
    /// `intersectionWith f m other`: a new map of the keys both hold, each under `f` of the two
    /// values, of the same type as both.
    IntersectionWith,
    /// `findMin m`: the entry of the least key, a `Maybe { key, value }`.
    FindMin,
    /// `findMax m`: the entry of the greatest key.
    FindMax,
    /// `lookupLE k m`: the entry of the greatest key at most `k`.
    LookupLE,
    /// `lookupLT k m`: the entry of the greatest key below `k`.
    LookupLT,
    /// `lookupGE k m`: the entry of the least key at least `k`.
    LookupGE,
    /// `lookupGT k m`: the entry of the least key above `k`.
    LookupGT,
    AscendingEntries,
    /// `foldl f z m`: `f` applied to the values in ascending order of their keys, from the left.
    FoldLeft,
    /// `foldr f z m`: `f` applied to the values in ascending order of their keys, from the
    /// right.
    FoldRight,
    /// `foldlWithIndex f z m`: `foldl` that hands `f` each key as well.
    FoldLeftWithKey,
    /// `foldrWithIndex f z m`: `foldr` that hands `f` each key as well.
    FoldRightWithKey,
    /// `union s other` of a `Data.Set`: a new set of the keys of both.
    SetUnion,
    /// `union s other` of the only version of `s`, which nothing reads after: adds the keys of
    /// `other` to `s`.
    SetUnionInPlace,
    /// `intersection s other` of a `Data.Set`: a new set of the keys both hold.
    SetIntersection,
    /// `foldl f z s` of a `Data.Set`, the keys of its map: `f` of the accumulator and each key in
    /// ascending order.
    SetFoldLeft,
    /// `foldr f z s` of a `Data.Set`: `f` of each key, in descending order, and the accumulator.
    SetFoldRight,
    /// `any p m` of `Data.Foldable`, at `Boolean`: whether some value satisfies `p`.
    Any,
    /// `all p m` of `Data.Foldable`, at `Boolean`: whether every value satisfies `p`.
    All,
    /// `filter p m`: a map of the entries whose values satisfy `p`.
    Filter,
    /// `filterWithKey p m`: a map of the entries that satisfy `p`.
    FilterWithKey,
    FilterKeys,
    /// `map f m`: a map of the same keys, each value `f` of the one there.
    Map,
    /// `mapWithIndex f m`: `map` that hands `f` each key as well.
    MapWithKey,
    /// `filter p m` of the only version of `m`, which nothing reads after: deletes from `m` the
    /// entries whose values fail `p` ([`crate::emit::hash_maps`] decides which filters are).
    FilterInPlace,
    /// `filterWithKey p m` of the only version of `m`.
    FilterWithKeyInPlace,
    FilterKeysInPlace,
    /// `map f m` of the only version of `m`, to values of the same type: overwrites each value.
    MapInPlace,
    /// `mapWithIndex f m` of the only version of `m`, to values of the same type.
    MapWithKeyInPlace,
}

impl MapOperation {
    fn named(module: &str, name: &str) -> Option<MapOperation> {
        if module == SET_MODULE {
            return match name {
                "union" => Some(MapOperation::SetUnion),
                "intersection" => Some(MapOperation::SetIntersection),
                "difference" => Some(MapOperation::Difference),
                "foldl" => Some(MapOperation::SetFoldLeft),
                "foldr" => Some(MapOperation::SetFoldRight),
                _ => None,
            };
        }
        if module == OBJECT_MODULE {
            return (name == "toAscUnfoldable").then_some(MapOperation::AscendingEntries);
        }
        Some(match name {
            "empty" => MapOperation::Empty,
            "singleton" => MapOperation::Singleton,
            "insert" => MapOperation::Insert,
            "insertWith" => MapOperation::InsertWith,
            "delete" => MapOperation::Delete,
            "lookup" => MapOperation::Lookup,
            "member" => MapOperation::Member,
            "alter" => MapOperation::Alter,
            "update" => MapOperation::Update,
            "size" => MapOperation::Size,
            "isEmpty" => MapOperation::IsEmpty,
            "difference" => MapOperation::Difference,
            "unionWith" => MapOperation::UnionWith,
            "intersectionWith" => MapOperation::IntersectionWith,
            "findMin" => MapOperation::FindMin,
            "findMax" => MapOperation::FindMax,
            "lookupLE" => MapOperation::LookupLE,
            "lookupLT" => MapOperation::LookupLT,
            "lookupGE" => MapOperation::LookupGE,
            "lookupGT" => MapOperation::LookupGT,
            "foldl" => MapOperation::FoldLeft,
            "foldr" => MapOperation::FoldRight,
            "foldlWithIndex" => MapOperation::FoldLeftWithKey,
            "foldrWithIndex" => MapOperation::FoldRightWithKey,
            "filter" => MapOperation::Filter,
            "filterWithKey" => MapOperation::FilterWithKey,
            "filterKeys" => MapOperation::FilterKeys,
            "map" => MapOperation::Map,
            "mapWithIndex" => MapOperation::MapWithKey,
            _ => return None,
        })
    }

    /// `any` and `all` of `Data.Foldable`, which fold a map by its `foldMap`.
    fn searching(name: &str) -> Option<MapOperation> {
        match name {
            "any" => Some(MapOperation::Any),
            "all" => Some(MapOperation::All),
            _ => None,
        }
    }

    /// Whether the operation walks the map's values in ascending order of their keys, handing
    /// each to a callback: a fold or a search.
    pub fn walks(self) -> bool {
        matches!(
            self,
            MapOperation::FoldLeft
                | MapOperation::FoldRight
                | MapOperation::FoldLeftWithKey
                | MapOperation::FoldRightWithKey
                | MapOperation::SetFoldLeft
                | MapOperation::SetFoldRight
                | MapOperation::Any
                | MapOperation::All
        )
    }

    /// The operation that changes the map it is given in place instead of answering a copy.
    pub fn in_place(self) -> Option<MapOperation> {
        match self {
            MapOperation::Filter => Some(MapOperation::FilterInPlace),
            MapOperation::FilterWithKey => Some(MapOperation::FilterWithKeyInPlace),
            MapOperation::FilterKeys => Some(MapOperation::FilterKeysInPlace),
            MapOperation::Map => Some(MapOperation::MapInPlace),
            MapOperation::MapWithKey => Some(MapOperation::MapWithKeyInPlace),
            MapOperation::UnionWith => Some(MapOperation::UnionWithInPlace),
            MapOperation::SetUnion => Some(MapOperation::SetUnionInPlace),
            _ => None,
        }
    }

    /// The copy that an operation in place stands for: the filter or map whose callback it runs.
    pub fn copied(self) -> MapOperation {
        match self {
            MapOperation::FilterInPlace => MapOperation::Filter,
            MapOperation::FilterWithKeyInPlace => MapOperation::FilterWithKey,
            MapOperation::FilterKeysInPlace => MapOperation::FilterKeys,
            MapOperation::MapInPlace => MapOperation::Map,
            MapOperation::MapWithKeyInPlace => MapOperation::MapWithKey,
            MapOperation::UnionWithInPlace => MapOperation::UnionWith,
            MapOperation::SetUnionInPlace => MapOperation::SetUnion,
            operation => operation,
        }
    }

    /// Whether the operation answers a new map of the entries of the one it reads, which it
    /// leaves as it is: a filter, a map of its values, or a union or intersection with another.
    pub fn copies(self) -> bool {
        matches!(
            self,
            MapOperation::Filter
                | MapOperation::FilterWithKey
                | MapOperation::FilterKeys
                | MapOperation::Map
                | MapOperation::MapWithKey
                | MapOperation::UnionWith
                | MapOperation::IntersectionWith
                | MapOperation::SetUnion
                | MapOperation::SetIntersection
        )
    }

    /// Whether the operation reads the map's order, which only the tree and a map kept in order
    /// know.
    pub fn reads_order(self) -> bool {
        self.walks()
            || matches!(
                self,
                MapOperation::FindMin
                    | MapOperation::FindMax
                    | MapOperation::LookupLE
                    | MapOperation::LookupLT
                    | MapOperation::LookupGE
                    | MapOperation::LookupGT
            )
    }

    /// The position of the map among the operation's parameters, once it takes them all.
    pub fn map_position(self) -> Option<usize> {
        match self {
            MapOperation::Empty | MapOperation::Singleton => None,
            MapOperation::Size
            | MapOperation::IsEmpty
            | MapOperation::Difference
            | MapOperation::SetUnion
            | MapOperation::SetUnionInPlace
            | MapOperation::SetIntersection
            | MapOperation::FindMin
            | MapOperation::FindMax
            | MapOperation::AscendingEntries => Some(0),
            MapOperation::Lookup
            | MapOperation::Member
            | MapOperation::Delete
            | MapOperation::LookupLE
            | MapOperation::LookupLT
            | MapOperation::LookupGE
            | MapOperation::LookupGT
            | MapOperation::Any
            | MapOperation::All
            | MapOperation::Filter
            | MapOperation::FilterWithKey
            | MapOperation::FilterKeys
            | MapOperation::Map
            | MapOperation::MapWithKey
            | MapOperation::FilterInPlace
            | MapOperation::FilterWithKeyInPlace
            | MapOperation::FilterKeysInPlace
            | MapOperation::MapInPlace
            | MapOperation::MapWithKeyInPlace
            | MapOperation::UnionWith
            | MapOperation::UnionWithInPlace
            | MapOperation::IntersectionWith => Some(1),
            MapOperation::Insert
            | MapOperation::Alter
            | MapOperation::Update
            | MapOperation::FoldLeft
            | MapOperation::FoldRight
            | MapOperation::FoldLeftWithKey
            | MapOperation::FoldRightWithKey
            | MapOperation::SetFoldLeft
            | MapOperation::SetFoldRight => Some(2),
            MapOperation::InsertWith => Some(3),
        }
    }

    /// The number of parameters the operation takes.
    pub fn arity(self) -> usize {
        match self {
            MapOperation::Empty => 0,
            MapOperation::Singleton
            | MapOperation::Difference
            | MapOperation::SetUnion
            | MapOperation::SetUnionInPlace
            | MapOperation::SetIntersection => 2,
            MapOperation::UnionWith
            | MapOperation::UnionWithInPlace
            | MapOperation::IntersectionWith => 3,
            operation => operation.map_position().map_or(0, |position| position + 1),
        }
    }

    /// Whether the operation walks the other map's entries once, in no particular order, and
    /// adds each to the map it writes: a union. A tree walks as well as a Go map does, so the
    /// other map is read as whatever it is, rather than converted to what the written map is.
    pub fn walks_other(self) -> bool {
        matches!(self.copied(), MapOperation::UnionWith | MapOperation::SetUnion)
    }

    /// The position of the other map that an operation reads the keys or entries of into the
    /// map it writes, once it takes all its parameters.
    pub fn other_position(self) -> Option<usize> {
        match self {
            MapOperation::Difference
            | MapOperation::SetUnion
            | MapOperation::SetUnionInPlace
            | MapOperation::SetIntersection => Some(1),
            MapOperation::UnionWith
            | MapOperation::UnionWithInPlace
            | MapOperation::IntersectionWith => Some(2),
            _ => None,
        }
    }

    pub fn reads_objects(self) -> bool {
        self == MapOperation::AscendingEntries
    }

    pub fn reads_entries(self) -> bool {
        self.walks()
            || self.copies()
            || matches!(
                self,
                MapOperation::Lookup
                    | MapOperation::FindMin
                    | MapOperation::FindMax
                    | MapOperation::LookupLE
                    | MapOperation::LookupLT
                    | MapOperation::LookupGE
                    | MapOperation::LookupGT
            )
    }

    /// Whether the operation only reads the map it is given.
    pub fn reads(self) -> bool {
        self.reads_order()
            || self.copies()
            || matches!(
                self,
                MapOperation::Lookup
                    | MapOperation::Member
                    | MapOperation::Size
                    | MapOperation::IsEmpty
                    | MapOperation::AscendingEntries
            )
    }
}

/// The functions of the program that are [`MapOperation`]s at a key type Go compares as
/// PureScript does. When `rejected` is given, it gets the operations that are not, at a map type
/// that no Go map can be ([`crate::emit::hash_maps::explain::type_lines`]): the map type, why, the function and the key.
pub fn hash_operations<Q>(
    program: &Program,
    monotypes: &Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
    mut rejected: Option<&mut Vec<(MonotypeId, Reason, FunctionId, String)>>,
) -> FxHashMap<FunctionId, MapOperation>
where
    Q: checking::ExternalQueries,
{
    let shaped = shaped_maps(program, monotypes, modules, context);
    let celled = celled_maps(monotypes);
    let mut operations = FxHashMap::default();
    for (index, function) in program.functions.iter().enumerate() {
        let Some(origin) = function.origin else { continue };
        let Some(module) = modules.index(origin) else { continue };
        let module = modules.name(module);
        if ![MAP_MODULE, OBJECT_MODULE, FOLDABLE_MODULE, SET_MODULE].contains(&module) {
            continue;
        }
        let spelling = monotypes.function_spellings.get(&function.name);
        let Some(FunctionSpelling::Specialized { name, types, .. }) = spelling else { continue };
        let operation = match module {
            FOLDABLE_MODULE => MapOperation::searching(name),
            _ => MapOperation::named(module, name),
        };
        let Some(operation) = operation else { continue };
        let key = match module {
            MAP_MODULE => types.first().copied(),
            FOLDABLE_MODULE => searched_map_key(context, types),
            _ => None,
        };
        // Unsimplified, the operation may take its arguments one at a time.
        let arguments = function.parameters.iter().map(|parameter| parameter.monotype);
        let mut arguments: Vec<MonotypeId> = arguments.collect();
        let mut result = function.result;
        while let Some((argument, rest)) = monotypes.function_parts(result) {
            arguments.push(argument);
            result = rest;
        }
        let map = match operation.map_position() {
            Some(position) => arguments.get(position).copied().unwrap_or(result),
            None => result,
        };
        // A set is the map of its keys to Unit, whose first type argument is the key.
        let key = match module {
            SET_MODULE => set_key(context, monotypes, map),
            _ => key,
        };
        let id = FunctionId(index as u32);
        if module != OBJECT_MODULE && !key.is_some_and(|key| is_hashable_key(context, key)) {
            if let (Some(rejected), Some(key)) = (rejected.as_deref_mut(), key) {
                let mut spelled = String::new();
                let _ = context.type_suffix(key, &mut spelled);
                rejected.push((map, Reason::KeyNotHashable, id, spelled));
            }
            continue;
        }
        let built_by_hand =
            matches!(monotypes.get(map), Monotype::Data(data) if shaped.contains(data));
        if built_by_hand || celled.contains(&map) {
            if let Some(rejected) = rejected.as_deref_mut() {
                let reason = match built_by_hand {
                    true => Reason::TreeBuiltByHand,
                    false => Reason::InMutableCell,
                };
                let mut spelled = String::new();
                if let Some(key) = key {
                    let _ = context.type_suffix(key, &mut spelled);
                }
                rejected.push((map, reason, id, spelled));
            }
            continue;
        }
        if (operation.walks() || operation.copies()) && arguments.len() != operation.arity() {
            continue;
        }
        // An operation that reads two maps takes them as parameters of its own: one
        // that answers a function of them, as `Data.Set.union = coerce Map.union` does, has a
        // body whose lambdas no caller's maps reach, and stays the tree's.
        let two_maps = operation.other_position().is_some();
        if two_maps && function.parameters.len() != operation.arity() {
            continue;
        }
        let ascending = operation == MapOperation::AscendingEntries;
        if ascending
            && (arguments.len() != 1
                || !matches!(monotypes.get(map), Monotype::Object(_))
                || !matches!(monotypes.get(result), Monotype::Array(_)))
        {
            continue;
        }
        operations.insert(FunctionId(index as u32), operation);
    }
    operations
}

/// The functions of the program that are [`MapOperation`]s, or the tree helpers they are built
/// from, at any key type, whether a Go map does them or not. Their recursion follows the tree
/// down, so it ends: a call of one may be made later or not at all once its callbacks and its key
/// comparison are known to return, which [`crate::simplify`] checks in their bodies.
pub fn tree_operations(
    program: &Program,
    monotypes: &Monotypes,
    modules: &Modules,
) -> FxHashSet<FunctionId> {
    let mut operations = FxHashSet::default();
    for (index, function) in program.functions.iter().enumerate() {
        let Some(module) = function.origin.and_then(|origin| modules.index(origin)) else {
            continue;
        };
        let module = modules.name(module);
        if module != MAP_MODULE && module != OBJECT_MODULE {
            continue;
        }
        let spelling = monotypes.function_spellings.get(&function.name);
        let Some(FunctionSpelling::Specialized { name, .. }) = spelling else { continue };
        let helper = module == MAP_MODULE && TREE_HELPERS.contains(&name.as_str());
        if helper || MapOperation::named(module, name).is_some() {
            operations.insert(FunctionId(index as u32));
        }
    }
    operations
}

/// The `Data.Map.Internal` functions that rebuild, join and split the tree for the operations.
const TREE_HELPERS: &[&str] = &[
    "unsafeNode",
    "unsafeBalancedNode",
    "unsafeJoinNodes",
    "unsafeSplitLast",
    "unsafeSplit",
    "unsafeDifference",
];

/// The map types that the program keeps in mutable cells. Every read of a cell shares its map,
/// so none of them is a Go map, and keeping their operations as calls would only cost a second
/// simplification.
fn celled_maps(monotypes: &Monotypes) -> FxHashSet<MonotypeId> {
    let celled = monotypes.ids().filter_map(|id| match monotypes.get(id) {
        Monotype::Reference(held) | Monotype::MutableArray(held) => Some(*held),
        _ => None,
    });
    celled.collect()
}

/// The map types whose trees the program builds or takes apart itself, outside
/// `Data.Map.Internal`, or shows as trees: a tree that a Go map is turned back into is balanced
/// its own way, which only they could tell.
fn shaped_maps<Q>(
    program: &Program,
    monotypes: &Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
) -> FxHashSet<DataType>
where
    Q: checking::ExternalQueries,
{
    let mut shaped = FxHashSet::default();
    let Some(map_module) = modules.indices().find(|&module| modules.name(module) == MAP_MODULE)
    else {
        return shaped;
    };
    let map_file = modules.file(map_module);
    let mut is_map = |data: &DataType| {
        data.file_id == map_file
            && context.type_name(data.file_id, data.item).is_ok_and(|name| name == "Map")
    };
    for function in &program.functions {
        let inside = function.origin == Some(map_file);
        let shows_tree = inside
            && matches!(
                monotypes.function_spellings.get(&function.name),
                Some(FunctionSpelling::Specialized { name, .. }) if name == "showTree"
            );
        if shows_tree {
            // Unsimplified, `showTree` takes its dictionaries first and the map after them.
            let arguments = function.parameters.iter().map(|parameter| parameter.monotype);
            let mut arguments: Vec<MonotypeId> = arguments.collect();
            let mut result = function.result;
            while let Some((argument, rest)) = monotypes.function_parts(result) {
                arguments.push(argument);
                result = rest;
            }
            for argument in arguments {
                if let Monotype::Data(data) = monotypes.get(argument)
                    && is_map(data)
                {
                    shaped.insert(data.clone());
                }
            }
            continue;
        }
        if inside {
            continue;
        }
        let mut found = vec![];
        visit(&function.body, &mut |expression| match &expression.kind {
            ExpressionKind::Construct { data, .. } => found.push(data.clone()),
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    for pattern in &alternative.patterns {
                        pattern_data(pattern, &mut found);
                    }
                    if let Guarded::Guards(branches) = &alternative.body {
                        for guard in branches.iter().flat_map(|branch| &branch.guards) {
                            if let Guard::Pattern { pattern, .. } = guard {
                                pattern_data(pattern, &mut found);
                            }
                        }
                    }
                }
            }
            _ => {}
        });
        shaped.extend(found.into_iter().filter(|data| is_map(data)));
    }
    shaped
}

fn pattern_data(pattern: &Pattern, found: &mut Vec<DataType>) {
    match &pattern.kind {
        PatternKind::Constructor { data, arguments, .. } => {
            found.push(data.clone());
            arguments.iter().for_each(|argument| pattern_data(argument, found));
        }
        PatternKind::Named { pattern, .. } => pattern_data(pattern, found),
        PatternKind::Array(patterns) => {
            patterns.iter().for_each(|pattern| pattern_data(pattern, found));
        }
        PatternKind::Record(fields) => {
            fields.iter().for_each(|(_, pattern)| pattern_data(pattern, found));
        }
        PatternKind::Wildcard | PatternKind::Variable(_) | PatternKind::Literal(_) => {}
    }
}

/// The key type of the map that `any` or `all` of `Data.Foldable` searches, specialized at the
/// types `a`, `b` and `f` of `(a -> b) -> f a -> b`: of `Map k` at `Boolean`.
/// The key of the `Data.Map.Internal` map that a set is, of its type.
fn set_key<Q>(
    context: &mut Context<'_, Q>,
    monotypes: &Monotypes,
    map: MonotypeId,
) -> Option<TypeId>
where
    Q: checking::ExternalQueries,
{
    let Monotype::Data(data) = monotypes.get(map) else { return None };
    let named_map = context.type_name(data.file_id, data.item).is_ok_and(|name| name == "Map");
    let module_is_map = context.module(data.file_id).is_ok_and(|module| module.name == MAP_MODULE);
    (named_map && module_is_map).then(|| data.arguments.first().copied()).flatten()
}

fn searched_map_key<Q>(context: &mut Context<'_, Q>, types: &[TypeId]) -> Option<TypeId>
where
    Q: checking::ExternalQueries,
{
    let &[_, answer, foldable] = types else { return None };
    let is_named = |context: &mut Context<'_, Q>, type_id: TypeId, module: &str, name: &str| {
        let Type::Constructor(file_id, item) = context.types.lookup(type_id).clone() else {
            return false;
        };
        let named = context.type_name(file_id, item).is_ok_and(|found| found == name);
        named && context.module(file_id).is_ok_and(|found| found.name == module)
    };
    let answer = expand_synonyms(context, answer).ok()?;
    let Type::Constructor(file_id, item) = context.types.lookup(answer).clone() else {
        return None;
    };
    let boolean = context.type_name(file_id, item).is_ok_and(|name| name == "Boolean");
    if file_id != context.queries.prim_id() || !boolean {
        return None;
    }
    let foldable = expand_synonyms(context, foldable).ok()?;
    let (head, arguments) = context.types.spine(foldable);
    let &[key] = &arguments[..] else { return None };
    is_named(context, head, MAP_MODULE, "Map").then_some(key)
}

/// Whether Go's `==` on the key's Go type is the key's `Eq`, and sorting by its `Ord` is a sort
/// Go can do: `Int`, `Char` and `String`, and the records and products of them whose `Ord`
/// compares their fields in turn, as a derived one does.
fn is_hashable_key<Q>(context: &mut Context<'_, Q>, key: TypeId) -> bool
where
    Q: checking::ExternalQueries,
{
    let mut leaves = KEY_LEAF_LIMIT;
    is_key_type(context, key, &mut leaves).unwrap_or(false)
}

const KEY_LEAF_LIMIT: usize = 8;

fn is_key_type<Q>(
    context: &mut Context<'_, Q>,
    key: TypeId,
    leaves: &mut usize,
) -> QueryResult<bool>
where
    Q: checking::ExternalQueries,
{
    let key = expand_synonyms(context, key)?;
    let (head, arguments) = context.types.spine(key);
    let Type::Constructor(file_id, item) = context.types.lookup(head).clone() else {
        return Ok(false);
    };
    if file_id == context.queries.prim_id() {
        let name = context.type_name(file_id, item)?;
        return match (name.as_str(), &arguments[..]) {
            ("Int" | "Char" | "String", []) => Ok(take_leaf(leaves)),
            ("Record", &[row]) => is_key_record(context, row, leaves),
            _ => Ok(false),
        };
    }
    if !derives_order(context, file_id, item)? {
        return Ok(false);
    }
    if is_enumeration(context, file_id, item)? {
        return Ok(take_leaf(leaves));
    }
    let Some(fields) = product_fields(context, file_id, item, &arguments)? else {
        return Ok(false);
    };
    if fields.is_empty() {
        return Ok(false);
    }
    for field in fields {
        if !is_key_type(context, field, leaves)? {
            return Ok(false);
        }
    }
    Ok(true)
}

fn take_leaf(leaves: &mut usize) -> bool {
    match leaves.checked_sub(1) {
        Some(left) => {
            *leaves = left;
            true
        }
        None => false,
    }
}

fn is_key_record<Q>(
    context: &mut Context<'_, Q>,
    row: TypeId,
    leaves: &mut usize,
) -> QueryResult<bool>
where
    Q: checking::ExternalQueries,
{
    let row = expand_synonyms(context, row)?;
    let Type::Row(row_id) = context.types.lookup(row).clone() else { return Ok(false) };
    let row_type = context.queries.lookup_row_type(row_id).clone();
    if row_type.tail.is_some() || row_type.fields.is_empty() {
        return Ok(false);
    }
    let labels: FxHashSet<&SmolStr> = row_type.fields.iter().map(|field| &field.label).collect();
    if labels.len() != row_type.fields.len() {
        return Ok(false);
    }
    for field in row_type.fields.iter() {
        if !is_key_type(context, field.id, leaves)? {
            return Ok(false);
        }
    }
    Ok(true)
}

fn derives_order<Q>(
    context: &mut Context<'_, Q>,
    file_id: FileId,
    item: TypeItemId,
) -> QueryResult<bool>
where
    Q: checking::ExternalQueries,
{
    let module = context.module(file_id)?;
    let mut derives_eq = false;
    let mut derives_ord = false;
    for instance in module.checked.derived_instances.values() {
        let (class_file, class_item) = instance.resolution;
        let class_module = context.module(class_file)?.name.clone();
        let class = context.type_name(class_file, class_item)?;
        let derives = match (class_module.as_str(), class.as_str()) {
            ("Data.Eq", "Eq") => &mut derives_eq,
            ("Data.Ord", "Ord") => &mut derives_ord,
            _ => continue,
        };
        let (_, body) = context.types.peel_quantifiers(instance.signature);
        let (_, head) = context.types.peel_constraints(body);
        let (_, arguments) = context.types.spine(head);
        let &[argument] = &arguments[..] else { continue };
        let (constructor, _) = context.types.spine(argument);
        if *context.types.lookup(constructor) == Type::Constructor(file_id, item) {
            *derives = true;
        }
    }
    Ok(derives_eq && derives_ord)
}

fn is_enumeration<Q>(
    context: &mut Context<'_, Q>,
    file_id: FileId,
    item: TypeItemId,
) -> QueryResult<bool>
where
    Q: checking::ExternalQueries,
{
    let module = context.module(file_id)?;
    let IndexedTypeItemKind::Data { constructors, .. } = &module.indexed.items[item].kind else {
        return Ok(false);
    };
    if constructors.is_empty() {
        return Ok(false);
    }
    for &term in constructors {
        let Some(signature) = module.checked.lookup_term_item_type(term) else { return Ok(false) };
        let (_, body) = context.types.peel_quantifiers(signature);
        if context.types.function_parts(body).is_some() {
            return Ok(false);
        }
    }
    Ok(true)
}

fn product_fields<Q>(
    context: &mut Context<'_, Q>,
    file_id: FileId,
    item: TypeItemId,
    arguments: &[TypeId],
) -> QueryResult<Option<Vec<TypeId>>>
where
    Q: checking::ExternalQueries,
{
    let module = context.module(file_id)?;
    let (IndexedTypeItemKind::Data { constructors, .. }
    | IndexedTypeItemKind::Newtype { constructors, .. }) = &module.indexed.items[item].kind
    else {
        return Ok(None);
    };
    let &[term] = &constructors[..] else { return Ok(None) };
    let Some(signature) = module.checked.lookup_term_item_type(term) else { return Ok(None) };
    let (_, body) = context.types.peel_quantifiers(signature);
    let mut fields = vec![];
    let mut current = body;
    while let Some((argument, result)) = context.types.function_parts(current) {
        fields.push(argument);
        current = result;
    }
    let (_, parameters) = context.types.spine(current);
    if parameters.len() != arguments.len() {
        return Ok(None);
    }
    let mut substitution = Substitution::default();
    for (parameter, &argument) in parameters.iter().zip(arguments) {
        let Type::Rigid(name, _, _) = context.types.lookup(*parameter) else { return Ok(None) };
        substitution.insert(*name, argument);
    }
    let fields = fields.into_iter().map(|field| context.types.substitute(field, &substitution));
    Ok(Some(fields.collect()))
}

/// What a Go map, or a map kept in order ([`crate::monotype::Monotype::OrderedMap`]), does for a
/// [`MapOperation`] of a map in that representation, and for turning one into the tree and back.
/// Only a map kept in order answers the entries next to a key.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HashMapOperation {
    /// `make(map[K]V, n)`, of the number of entries it is made for.
    New,
    /// `map[K]V{k: v}`, of the key and the value.
    Singleton,
    /// `m[k] = v`, of the key, the value and the map, which it answers.
    Insert,
    /// `delete(m, k)`, of the key and the map, which it answers.
    Delete,
    /// `m[k]` as a `Maybe`, of the key and the map.
    Lookup,
    /// Whether the map holds the key, of the key and the map.
    Member,
    /// `len(m)`.
    Size,
    /// `len(m) == 0`.
    IsEmpty,
    /// The map's keys in ascending order and its values in their order, as a record of the two
    /// arrays `keys` and `values`.
    SortedEntries,
    /// `m[k]` of a key the map holds, of the key and the map.
    Get,
    /// The height of a balanced tree of a number of entries, `bits.Len(uint(n))`.
    BalancedHeight,
    /// `for k := range other { delete(m, k) }`, of the map and the other, which it answers.
    Difference,
    /// The entry of the least key of a map kept in order, as a `Maybe { key, value }`.
    Min,
    /// The entry of the greatest key.
    Max,
    /// The entry of the greatest key at most the key, of the key and the map.
    AtMost,
    /// The entry of the greatest key below the key.
    Below,
    /// The entry of the least key at least the key.
    AtLeast,
    /// The entry of the least key above the key.
    Above,
    /// `maps.Clone(m)`: the same entries in a map of their own, which writes to either leave
    /// the other as it is.
    Copy,
    /// `m[k] += v`, of the key, the Int and the map, which it answers.
    Add,
    /// A new map of the entries of the map for which the callback, of each key and value,
    /// answers true: of the callback and the map, which it leaves as it is.
    Filtered,
    /// A new map of the same keys, each under what the callback makes of its key and value: of
    /// the callback and the map, which it leaves as it is.
    Mapped,
    /// `foldl f z m` of a map kept in order, a loop over its entries in place: of the callback,
    /// the seed and the map. With the key, the callback takes the key, the accumulator and the
    /// value.
    FoldedLeft { keyed: bool },
    /// `foldr f z m` of a map kept in order, a loop over its entries backward: of the callback,
    /// the seed and the map. With the key, the callback takes the key, the value and the
    /// accumulator.
    FoldedRight { keyed: bool },
    /// `union m other` of sets of Ints, which adds the keys of `other` to `m` a word at a time:
    /// of the set and the other, which it answers.
    UnitedInts,
    /// `intersection m other` of sets of Ints, a new set of the keys both hold, a word at a time.
    IntersectedInts,
    /// A fold of the entries of a map in no order the program can tell, a loop over them where
    /// they are: of the callback of the key, the accumulator and the value, the seed and the map.
    FoldedAnyOrder,
    /// Whether the callback answers true of some value of a map kept in order (`every` false),
    /// or of every one: of the callback and the map.
    Searched { every: bool },
    /// The map without the entries for which the callback, of each key and value, answers
    /// false: of the callback and the map, which it changes in place and answers.
    Retained,
    /// The map with each value replaced by what the callback makes of its key and value: of the
    /// callback and the map, which it changes in place and answers.
    Overwritten,
}

impl HashMapOperation {
    pub fn arity(self) -> usize {
        match self {
            HashMapOperation::New
            | HashMapOperation::Size
            | HashMapOperation::IsEmpty
            | HashMapOperation::SortedEntries
            | HashMapOperation::BalancedHeight
            | HashMapOperation::Min
            | HashMapOperation::Max
            | HashMapOperation::Copy => 1,
            HashMapOperation::Singleton
            | HashMapOperation::Delete
            | HashMapOperation::Lookup
            | HashMapOperation::Member
            | HashMapOperation::Get
            | HashMapOperation::Difference
            | HashMapOperation::UnitedInts
            | HashMapOperation::IntersectedInts
            | HashMapOperation::AtMost
            | HashMapOperation::Below
            | HashMapOperation::AtLeast
            | HashMapOperation::Above
            | HashMapOperation::Filtered
            | HashMapOperation::Mapped
            | HashMapOperation::Retained
            | HashMapOperation::Overwritten
            | HashMapOperation::Searched { .. } => 2,
            HashMapOperation::FoldedLeft { .. }
            | HashMapOperation::FoldedRight { .. }
            | HashMapOperation::FoldedAnyOrder => 3,
            HashMapOperation::Insert | HashMapOperation::Add => 3,
        }
    }
}

/// The map operations of a program by their names, which survive simplification's renumbering
/// of the functions.
#[derive(Default)]
pub struct KeptOperations {
    names: FxHashMap<SmolStr, MapOperation>,
    /// The operations no Go map does, which simplification nevertheless kept as calls.
    dropped: FxHashMap<SmolStr, MapOperation>,
}

impl KeptOperations {
    pub fn new(
        program: &Program,
        operations: &FxHashMap<FunctionId, MapOperation>,
    ) -> KeptOperations {
        let names = operations
            .iter()
            .map(|(&id, &operation)| (program.function(id).name.clone(), operation))
            .collect();
        KeptOperations { names, dropped: FxHashMap::default() }
    }

    pub fn is_empty(&self) -> bool {
        self.names.is_empty()
    }

    /// Keeps only the operations of the given functions; the others are dropped.
    pub fn retain(&mut self, names: &rustc_hash::FxHashSet<SmolStr>) {
        let dropped = self.names.extract_if(|name, _| !names.contains(name));
        self.dropped.extend(dropped);
    }

    pub fn keeps(&self, name: &str) -> bool {
        self.names.contains_key(name)
    }

    /// The map operations among the functions of the program, as it stands now.
    pub fn find(
        &self,
        program: &Program,
        modules: &Modules,
    ) -> FxHashMap<FunctionId, MapOperation> {
        operations_named(&self.names, program, modules)
    }

    /// The functions of the program, as it stands now, that were map operations before they
    /// were dropped: they work on trees.
    pub fn find_dropped(&self, program: &Program, modules: &Modules) -> FxHashSet<FunctionId> {
        operations_named(&self.dropped, program, modules).into_keys().collect()
    }
}

/// The functions of the program that are the operations `names` names.
fn operations_named(
    names: &FxHashMap<SmolStr, MapOperation>,
    program: &Program,
    modules: &Modules,
) -> FxHashMap<FunctionId, MapOperation> {
    let mut operations = FxHashMap::default();
    if names.is_empty() {
        return operations;
    }
    for (index, function) in program.functions.iter().enumerate() {
        let Some(&operation) = names.get(&function.name) else { continue };
        let Some(module) = function.origin.and_then(|origin| modules.index(origin)) else {
            continue;
        };
        if [MAP_MODULE, OBJECT_MODULE, FOLDABLE_MODULE, SET_MODULE].contains(&modules.name(module))
        {
            operations.insert(FunctionId(index as u32), operation);
        }
    }
    operations
}

const MAP_MODULE: &str = "Data.Map.Internal";

const FOLDABLE_MODULE: &str = "Data.Foldable";

const SET_MODULE: &str = "Data.Set";

const OBJECT_MODULE: &str = "Foreign.Object";

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ObjectOperation {
    Empty,
    Insert,
    Remove,
    Lookup,
    Size,
    IsEmpty,
    New,
    Poke,
    Delete,
    LookupST,
    Peek,
}

impl ObjectOperation {
    pub fn of(foreign: &Foreign, arguments: &[Expression]) -> Option<ObjectOperation> {
        let (Foreign::Call { function, arity, .. } | Foreign::Perform { function, arity, .. }) =
            *foreign
        else {
            return None;
        };
        if function.package != GoPackage::Object || arity != arguments.len() {
            return None;
        }
        let effectful = matches!(foreign, Foreign::Perform { .. });
        let operation = match (function.name, effectful) {
            ("Empty", false) => ObjectOperation::Empty,
            ("Insert", false) => ObjectOperation::Insert,
            ("Remove", false) => ObjectOperation::Remove,
            ("Lookup", false) => ObjectOperation::Lookup,
            ("Size", false) => ObjectOperation::Size,
            ("All", false) if answers_false(&arguments[0]) => ObjectOperation::IsEmpty,
            ("New", true) => ObjectOperation::New,
            ("Poke", true) => ObjectOperation::Poke,
            ("Delete", true) => ObjectOperation::Delete,
            ("LookupST", true) => ObjectOperation::LookupST,
            ("PeekImpl", true) => ObjectOperation::Peek,
            _ => return None,
        };
        Some(operation)
    }

    pub fn map_position(self) -> Option<usize> {
        match self {
            ObjectOperation::Empty | ObjectOperation::New => None,
            ObjectOperation::Size => Some(0),
            ObjectOperation::Remove | ObjectOperation::IsEmpty | ObjectOperation::Delete => Some(1),
            ObjectOperation::Insert | ObjectOperation::Poke => Some(2),
            ObjectOperation::Lookup | ObjectOperation::LookupST | ObjectOperation::Peek => Some(3),
        }
    }

    pub fn reads(self) -> bool {
        matches!(
            self,
            ObjectOperation::Lookup
                | ObjectOperation::Size
                | ObjectOperation::IsEmpty
                | ObjectOperation::LookupST
                | ObjectOperation::Peek
        )
    }

    pub fn answers_map(self) -> bool {
        matches!(
            self,
            ObjectOperation::Empty
                | ObjectOperation::Insert
                | ObjectOperation::Remove
                | ObjectOperation::New
                | ObjectOperation::Poke
                | ObjectOperation::Delete
        )
    }

    pub fn writes(self) -> bool {
        matches!(
            self,
            ObjectOperation::Insert
                | ObjectOperation::Remove
                | ObjectOperation::Poke
                | ObjectOperation::Delete
        )
    }
}

fn answers_false(predicate: &Expression) -> bool {
    matches!(
        &predicate.kind,
        ExpressionKind::Lambda { parameters, body }
            if parameters.len() == 2
                && matches!(body.kind, ExpressionKind::Literal(Literal::Boolean(false)))
    )
}

/// Whether a native map type is a set of Ints, `Map Int Unit`: iris-go's `intset.Set` holds it,
/// as words of bits where its keys lie close together, and answers the operations of a map kept
/// in order, walking its keys in order without a sort.
pub fn is_int_set(monotypes: &Monotypes, monotype: MonotypeId) -> bool {
    let Monotype::HashMap(key, value) = *monotypes.get(monotype) else { return false };
    matches!(monotypes.get(key), Monotype::Int) && matches!(monotypes.get(value), Monotype::Unit)
}

/// Whether a native map type is one of String or product keys, which iris-go's `oamap.Map`
/// holds: an open-addressed table that hashes its keys more cheaply than Go's map, keeps its
/// entries together for walks in no order, and sorts them once for walks in order. Its
/// operations are those of a map kept in order.
pub fn is_open_addressed(
    monotypes: &Monotypes,
    monotype: MonotypeId,
    enumerations: &FxHashSet<DataType>,
) -> bool {
    let Monotype::HashMap(key, _) = *monotypes.get(monotype) else { return false };
    match monotypes.get(key) {
        Monotype::Data(data) => !enumerations.contains(data),
        Monotype::String | Monotype::Record(_) => true,
        _ => false,
    }
}

/// Whether a native map type is one of Int keys other than a set, of Chars, or of the
/// constructors of a type of plain constructors (`enumerations`), which iris-go's `intmap.Map`
/// holds: a slice of values indexed by key where the keys lie close together, as a Go program
/// keeps an array per small number, walked in order of the keys without a sort. A type of plain
/// constructors that derives its order orders them as they are declared, which are its tags.
/// Its operations are those of a map kept in order.
pub fn is_dense(
    monotypes: &Monotypes,
    monotype: MonotypeId,
    enumerations: &FxHashSet<DataType>,
) -> bool {
    let Monotype::HashMap(key, value) = *monotypes.get(monotype) else { return false };
    match monotypes.get(key) {
        Monotype::Int => !matches!(monotypes.get(value), Monotype::Unit),
        Monotype::Char => true,
        Monotype::Data(data) => enumerations.contains(data),
        _ => false,
    }
}

/// The types of plain constructors among the keys of the program's native maps: those whose
/// constructors have no fields, at most as many as a tag holds.
pub fn key_enumerations<Q>(
    monotypes: &mut Monotypes,
    context: &mut Context<'_, Q>,
) -> FxHashSet<DataType>
where
    Q: checking::ExternalQueries,
{
    let keys = monotypes.ids().filter_map(|id| match monotypes.get(id) {
        Monotype::HashMap(key, _) => match monotypes.get(*key) {
            Monotype::Data(data) => Some(data.clone()),
            _ => None,
        },
        _ => None,
    });
    let keys: Vec<DataType> = keys.collect();
    let mut enumerations = FxHashSet::default();
    for data in keys {
        let Ok(constructors) = monotypes.constructors(context, &data) else { continue };
        let plain = constructors.iter().all(|constructor| constructor.fields.is_empty());
        if plain && !constructors.is_empty() && constructors.len() <= ENUMERATION_LIMIT {
            enumerations.insert(data);
        }
    }
    enumerations
}

/// The most constructors of a type whose maps are slots, which every such map makes room for.
const ENUMERATION_LIMIT: usize = 1024;
