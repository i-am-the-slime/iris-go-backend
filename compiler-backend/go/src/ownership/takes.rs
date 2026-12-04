//! Takes: lookups that take a value out of a Go map, which may then change it in place.
//!
//! A value a Go map holds is shared with the map, so a lookup answers it shared: a write into it
//! would change the map's too. Two things make it the lookup's alone.
//!
//! The map holds each of its values alone: every value stored in a map of its type is fresh
//! where it is stored, and the map hands a value out only by a take. A map type whose values
//! are searched, filtered, mapped, copied or compared, or that is filled from a tree that is not
//! empty, shares them, and none of its lookups take; so does one whose values are walked, unless
//! past the walk the map is only read, as a map a fold builds and then lists is.
//!
//! The lookup takes the value: the version of the map it reads is, past the lookup, only asked
//! whether it holds a key or how many, and written at the same key or not at all, directly or by
//! the functions it is passed to. The value under the key is then overwritten or dropped with the
//! map, and what the lookup answers is all that is left of it. No other lookup reads that version,
//! no function that runs later or more than once sees it, and no other local names it.
//!
//! ```purescript
//! step entries key = do
//!   let entry = fromMaybe empty (Map.lookup key entries)
//!   Map.insert key (entry { logs = Array.snoc entry.logs 1 }) entries
//! ```
//!
//! takes `entry` out of `entries`, so that the `snoc` appends to its logs in place.
//!
//! Only the code that may run in one go with the lookup counts, in the order it runs: of a `case`
//! or an `if` the lookup is inside of, the guards tried before it and its own branch, never the
//! body of another branch, which runs instead. A lookup that runs before the take answers for
//! itself. The version may be named by a parameter, by a let, or by a pattern that takes it alone
//! out of a record or a product nothing else names, as a fold's step takes its ledger out of the
//! tuple it is passed.
//!
//! A lookup whose value ends inside a plain value, as `(Map.lookup key items).units < wanted`
//! does, peeks: past that value nothing holds what it found, and the map type still takes
//! everywhere else.
//!
//! ```purescript
//! record event ledger = case event of
//!   Sale sku units
//!     | (itemOf sku).units < units -> ledger { backOrders = ledger.backOrders + 1 }
//!     | otherwise -> store sku (sell units (itemOf sku))
//!   Receipt sku lot -> store sku (receive lot (itemOf sku))
//! ```
//!
//! peeks in the guard and takes in each body.
//!
//! Whatever its map holds, a lookup whose value goes back under its key or is dropped with the
//! map searches once: on an open-addressed map it is `Take`, which keeps where it found the key,
//! and the inserts that put the value back are `PutBack`, which stores there.
//!
//! ```go
//! entry, found := entries.Take(key)
//! ...
//! if !entries.PutBack(key, updated) {
//!     entries.Insert(key, updated)
//! }
//! ```

use std::cell::RefCell;

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::places::Layout;
use crate::foreign::Foreign;
use crate::maps::HashMapOperation;
use crate::monomorphic::traversal::{
    for_each_alternative_child, for_each_child, free_local_references,
};
use crate::monomorphic::{
    Alternative, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, LocalId,
    Pattern, PatternKind, Program, RecordUpdate,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// The takes of a program, and the values stored in the maps whose lookups take.
pub(crate) struct Takes<'p> {
    /// Every lookup whose value goes back under its key or is dropped, whatever the map holds.
    written_back: Vec<&'p Expression>,
    /// The key arguments of the inserts that put such a value back.
    put_back: FxHashSet<*const Expression>,
    /// Those of them that take a value out of a map of its type that holds its values alone, by
    /// the map type.
    taking: FxHashMap<MonotypeId, Vec<&'p Expression>>,
    /// The lookups of `taking`, by address.
    lookups: FxHashSet<*const Expression>,
    /// The values stored in maps whose values are held alone, which must be fresh there.
    stored: Vec<Stored<'p>>,
}

/// A value stored in a map: in the function `function`, as the map type `map` says.
pub(crate) struct Stored<'p> {
    pub(crate) map: MonotypeId,
    pub(crate) function: FunctionId,
    pub(crate) value: &'p Expression,
}

impl<'p> Takes<'p> {
    pub(crate) fn find(program: &'p Program, monotypes: &'p Monotypes) -> Takes<'p> {
        let mut census = Census {
            program,
            monotypes,
            lookups: vec![],
            walks: vec![],
            stored: vec![],
            sharing: FxHashSet::default(),
        };
        for (index, function) in program.functions.iter().enumerate() {
            census.function(FunctionId(index as u32), function);
        }
        let summaries = Summaries { program, monotypes, overwrites: RefCell::default() };
        let mut written_back = vec![];
        let mut put_back = FxHashSet::default();
        let mut taking: FxHashMap<MonotypeId, Vec<&'p Expression>> = FxHashMap::default();
        for (map, function, lookup) in std::mem::take(&mut census.lookups) {
            let inserts = match summaries.reading(program.function(function), lookup) {
                Reading::Taken(inserts) => inserts,
                Reading::Peeked => continue,
                Reading::Shared => {
                    census.sharing.insert(map);
                    continue;
                }
            };
            written_back.push(lookup);
            put_back.extend(inserts);
            if census.holds_containers(map) {
                taking.entry(map).or_default().push(lookup);
            }
        }
        for (map, function, walk) in std::mem::take(&mut census.walks) {
            if !summaries.walks_last(program.function(function), walk) {
                census.sharing.insert(map);
            }
        }
        taking.retain(|map, _| !census.sharing.contains(map));
        let stored: Vec<Stored<'p>> =
            census.stored.into_iter().filter(|stored| taking.contains_key(&stored.map)).collect();
        let lookups = FxHashSet::default();
        let mut takes = Takes { written_back, put_back, taking, lookups, stored };
        takes.index();
        takes
    }

    /// Whether the lookup, a `Lookup` or a `Get` of a Go map, takes its value.
    pub(crate) fn takes(&self, lookup: &Expression) -> bool {
        self.lookups.contains(&std::ptr::from_ref(lookup))
    }

    /// The first argument, the key, of every lookup whose value goes back under its key: what
    /// the emitter sees of it.
    pub(crate) fn written_back_keys(&self) -> FxHashSet<*const Expression> {
        let key = |lookup: &&'p Expression| match &lookup.kind {
            ExpressionKind::Foreign { arguments, .. } => arguments.first().map(std::ptr::from_ref),
            _ => None,
        };
        self.written_back.iter().filter_map(key).collect()
    }

    /// The key arguments of the inserts that put back what a lookup found.
    pub(crate) fn put_back_keys(&self) -> FxHashSet<*const Expression> {
        self.put_back.clone()
    }

    /// The values stored in maps whose lookups take.
    pub(crate) fn stored(&self) -> &[Stored<'p>] {
        &self.stored
    }

    /// Takes no value out of maps of these types any more: one of their stored values is shared.
    pub(crate) fn share(&mut self, maps: &FxHashSet<MonotypeId>) {
        self.taking.retain(|map, _| !maps.contains(map));
        self.stored.retain(|stored| !maps.contains(&stored.map));
        self.index();
    }

    fn index(&mut self) {
        let lookups = self.taking.values().flatten();
        self.lookups = lookups.map(|lookup| std::ptr::from_ref(*lookup)).collect();
    }
}

/// Every operation on a Go map by what it does with the values: every lookup, and for maps whose
/// values hold containers, what stores and shares them.
struct Census<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    /// The lookups that could take, with the map type and the function they are in.
    lookups: Vec<(MonotypeId, FunctionId, &'p Expression)>,
    /// The walks over the values of maps whose values hold containers, with the map type and the
    /// function they are in, which share the values unless nothing takes from the map after them.
    walks: Vec<(MonotypeId, FunctionId, &'p Expression)>,
    stored: Vec<Stored<'p>>,
    /// The map types that hand their values out other than by a lookup.
    sharing: FxHashSet<MonotypeId>,
}

impl<'p> Census<'p> {
    fn function(&mut self, id: FunctionId, function: &'p Function) {
        let conversion = Conversion::of(function);
        visit_ref(&function.body, &mut |expression| match &expression.kind {
            ExpressionKind::Foreign { foreign: Foreign::HashMap(operation), arguments } => {
                self.operation(id, conversion, *operation, arguments, expression);
            }
            ExpressionKind::Apply { function: head, arguments } => {
                let ExpressionKind::Function(callee) = head.kind else { return };
                let called = self.program.function(callee);
                match Conversion::of(called) {
                    Some(Conversion::FromTree) => {
                        let empty = arguments
                            .first()
                            .is_some_and(|tree| is_empty_tree(self.program, function, tree, 0));
                        if !empty {
                            self.share(expression.monotype);
                        }
                    }
                    Some(Conversion::Fill) if conversion.is_none() => {
                        self.share(expression.monotype);
                    }
                    _ => {}
                }
            }
            _ => {}
        });
    }

    fn operation(
        &mut self,
        function: FunctionId,
        conversion: Option<Conversion>,
        operation: HashMapOperation,
        arguments: &'p [Expression],
        expression: &'p Expression,
    ) {
        let map = match operation {
            HashMapOperation::New | HashMapOperation::Singleton => expression.monotype,
            HashMapOperation::Difference
            | HashMapOperation::UnitedInts
            | HashMapOperation::IntersectedInts => arguments[0].monotype,
            _ => match arguments.last() {
                Some(map) => map.monotype,
                None => return,
            },
        };
        if let HashMapOperation::Lookup | HashMapOperation::Get = operation {
            self.lookups.push((map, function, expression));
            return;
        }
        if !self.holds_containers(map) {
            return;
        }
        match operation {
            HashMapOperation::New
            | HashMapOperation::Size
            | HashMapOperation::IsEmpty
            | HashMapOperation::Member
            | HashMapOperation::Delete
            | HashMapOperation::Difference
            | HashMapOperation::BalancedHeight
            | HashMapOperation::Add => {}
            // The tree a map is turned into shares its values, but nothing writes the map after.
            HashMapOperation::SortedEntries if conversion == Some(Conversion::ToTree) => {}
            // A map filled from an empty tree gets no value from it.
            HashMapOperation::Insert if conversion == Some(Conversion::Fill) => {}
            HashMapOperation::Insert | HashMapOperation::Singleton => {
                let value = &arguments[1];
                self.stored.push(Stored { map, function, value });
            }
            HashMapOperation::SortedEntries
            | HashMapOperation::FoldedLeft { .. }
            | HashMapOperation::FoldedRight { .. } => {
                self.walks.push((map, function, expression));
            }
            _ => self.share(map),
        }
    }

    fn share(&mut self, map: MonotypeId) {
        self.sharing.insert(map);
    }

    /// Whether the values of a Go map type hold containers that a take could change.
    fn holds_containers(&self, map: MonotypeId) -> bool {
        match self.monotypes.get(map) {
            Monotype::HashMap(_, value) | Monotype::OrderedMap(_, value) => {
                matches!(Layout::of(self.monotypes, *value), Layout::Tracked(_))
            }
            _ => false,
        }
    }
}

/// The functions that turn a Go map into its tree and back ([`crate::emit::hash_maps`]), made
/// without a source position.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Conversion {
    ToTree,
    FromTree,
    Fill,
}

impl Conversion {
    fn of(function: &Function) -> Option<Conversion> {
        if function.position.is_some() {
            return None;
        }
        match function.name.as_str() {
            "treeFromTable" => Some(Conversion::ToTree),
            "tableFromTree" => Some(Conversion::FromTree),
            "tableFromTreeInto" => Some(Conversion::Fill),
            _ => None,
        }
    }
}

fn visit_ref<'e>(expression: &'e Expression, visitor: &mut impl FnMut(&'e Expression)) {
    visitor(expression);
    for_each_child(expression, &mut |child| visit_ref(child, visitor));
}

/// Whether a tree is the empty map wherever it is made: a constructor of no fields, as it is,
/// through the locals, the fields of records and the constants that hold it.
fn is_empty_tree(program: &Program, function: &Function, tree: &Expression, depth: usize) -> bool {
    if depth > 8 {
        return false;
    }
    let deeper = |inner: &Expression| is_empty_tree(program, function, inner, depth + 1);
    match &tree.kind {
        ExpressionKind::Construct { arguments, .. } => arguments.is_empty(),
        ExpressionKind::Local(local) => binding(&function.body, *local).is_some_and(deeper),
        ExpressionKind::Function(id) => {
            let constant = program.function(*id);
            constant.parameters.is_empty()
                && is_empty_tree(program, constant, &constant.body, depth + 1)
        }
        ExpressionKind::Access { record, label } => {
            let (owner, record) = match &record.kind {
                ExpressionKind::Local(local) => match binding(&function.body, *local) {
                    Some(value) => (function, value),
                    None => return false,
                },
                _ => (function, record.as_ref()),
            };
            let (owner, record) = match &record.kind {
                ExpressionKind::Function(id) if program.function(*id).parameters.is_empty() => {
                    (program.function(*id), &program.function(*id).body)
                }
                _ => (owner, record),
            };
            let ExpressionKind::Record(fields) = &record.kind else { return false };
            fields
                .iter()
                .find(|(field, _)| field == label)
                .is_some_and(|(_, value)| is_empty_tree(program, owner, value, depth + 1))
        }
        _ => false,
    }
}

/// The value a let of the body binds the local to.
fn binding(body: &Expression, local: LocalId) -> Option<&Expression> {
    let mut found = None;
    visit_ref(body, &mut |expression| {
        if let ExpressionKind::Let { bindings, .. } = &expression.kind {
            for binding in bindings {
                if binding.local.id == local {
                    found = Some(&binding.value);
                }
            }
        }
    });
    found
}

/// A path of fields from a local.
#[derive(Clone, Debug, PartialEq, Eq)]
struct Path {
    root: LocalId,
    labels: Vec<SmolStr>,
}

impl Path {
    fn of(expression: &Expression) -> Option<Path> {
        match &expression.kind {
            ExpressionKind::Local(root) => Some(Path { root: *root, labels: vec![] }),
            ExpressionKind::Access { record, label } => {
                let mut path = Path::of(record)?;
                path.labels.push(label.clone());
                Some(path)
            }
            _ => None,
        }
    }

    /// How the path relates to the map's: apart from it, leading to it, or inside it.
    fn towards(&self, map: &Path) -> Towards {
        if self.root != map.root {
            return Towards::Apart;
        }
        let common = self.labels.len().min(map.labels.len());
        if self.labels[..common] != map.labels[..common] {
            return Towards::Apart;
        }
        match self.labels.len() <= map.labels.len() {
            true => Towards::Holding(map.labels[self.labels.len()..].to_vec()),
            false => Towards::Inside,
        }
    }

    fn extended(&self, labels: &[SmolStr]) -> Path {
        let mut extended = self.clone();
        extended.labels.extend_from_slice(labels);
        extended
    }
}

enum Towards {
    Apart,
    /// The path holds the map at these fields of it, none when it is the map.
    Holding(Vec<SmolStr>),
    Inside,
}

/// The key a version of a map is written at, as a path of a parameter of the function the
/// version is passed to.
#[derive(Clone, Debug, PartialEq, Eq)]
struct ParameterKey {
    parameter: usize,
    labels: Vec<SmolStr>,
}

/// What a function does with the map a place of a parameter holds, once a take has read it.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Overwrite {
    /// It writes the map at this key and nowhere else, or drops it; the keys of its inserts.
    At { key: Option<ParameterKey>, inserts: Vec<*const Expression> },
    /// Anything else.
    Anything,
}

type ParameterPlace = (FunctionId, usize, Vec<SmolStr>);

struct Summaries<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    /// What each function does with the map at a place of a parameter, `None` while it is found.
    overwrites: RefCell<FxHashMap<ParameterPlace, Option<Overwrite>>>,
}

/// What a lookup does with the value it finds.
enum Reading {
    /// It takes it: the value goes back under its key or is dropped with the map; the keys of the
    /// inserts that put it back, as the emitter sees them.
    Taken(Vec<*const Expression>),
    /// It peeks at it: the value is gone before anything else reads or writes the map.
    Peeked,
    /// Anything else: the value may be seen beside the map's.
    Shared,
}

impl Summaries<'_> {
    /// Whether the lookup takes the value it reads, peeks at it, or shares it.
    fn reading(&self, function: &Function, lookup: &Expression) -> Reading {
        let ExpressionKind::Foreign { arguments, .. } = &lookup.kind else {
            return Reading::Shared;
        };
        let [key, map] = arguments.as_slice() else { return Reading::Shared };
        let (Some(key), Some(map)) = (Path::of(key), Path::of(map)) else {
            return Reading::Shared;
        };
        let held = arguments[1].monotype;
        let Some(scope) = scope_of(self.monotypes, function, map.root, held) else {
            return Reading::Shared;
        };
        let at_key = |scan: &Scan| scan.keys.iter().all(|written| *written == key);
        let mut scan = Scan::new(self, &map, Some(lookup), None);
        if scan.expression(scope) && at_key(&scan) {
            return Reading::Taken(scan.inserts);
        }
        let Some(boundary) = peek_boundary(self.monotypes, scope, lookup) else {
            return Reading::Shared;
        };
        let mut scan = Scan::new(self, &map, Some(lookup), Some(boundary));
        match scan.expression(scope) && at_key(&scan) {
            true => Reading::Peeked,
            false => Reading::Shared,
        }
    }

    /// Whether nothing takes from the map once a walk has handed its values out: past the walk the
    /// map is only read, by lookups that answer for themselves, walks and its conversion to a
    /// tree, and never written, passed to what may write it, or kept.
    fn walks_last(&self, function: &Function, walk: &Expression) -> bool {
        let ExpressionKind::Foreign { arguments, .. } = &walk.kind else { return false };
        let Some(walked) = arguments.last() else { return false };
        let Some(map) = Path::of(walked) else { return false };
        let Some(scope) = scope_of(self.monotypes, function, map.root, walked.monotype) else {
            return false;
        };
        let mut scan = Scan::new(self, &map, Some(walk), None);
        scan.walk = true;
        scan.expression(scope)
    }

    /// What the function does with the map at `labels` of its parameter at `position`.
    fn overwrite(&self, callee: FunctionId, position: usize, labels: &[SmolStr]) -> Overwrite {
        let entry = (callee, position, labels.to_vec());
        if let Some(known) = self.overwrites.borrow().get(&entry) {
            // A function that passes the map on to itself is not followed round.
            return known.clone().unwrap_or(Overwrite::Anything);
        }
        self.overwrites.borrow_mut().insert(entry.clone(), None);
        let function = self.program.function(callee);
        let found = match function.parameters.get(position) {
            Some(parameter) => {
                let map = Path { root: parameter.id, labels: labels.to_vec() };
                let mut scan = Scan::new(self, &map, None, None);
                match scan.expression(&function.body) {
                    true => parameter_key(function, &scan.keys, scan.inserts),
                    false => Overwrite::Anything,
                }
            }
            None => Overwrite::Anything,
        };
        self.overwrites.borrow_mut().insert(entry, Some(found.clone()));
        found
    }
}

/// The one key of a parameter that every write of the map is at.
fn parameter_key(function: &Function, keys: &[Path], inserts: Vec<*const Expression>) -> Overwrite {
    let Some(first) = keys.first() else { return Overwrite::At { key: None, inserts } };
    if keys.iter().any(|key| key != first) {
        return Overwrite::Anything;
    }
    let parameter = function.parameters.iter().position(|parameter| parameter.id == first.root);
    match parameter {
        Some(parameter) => {
            let key = Some(ParameterKey { parameter, labels: first.labels.clone() });
            Overwrite::At { key, inserts }
        }
        None => Overwrite::Anything,
    }
}

/// The expression a local is seen in: the body of the function or lambda it is a parameter of,
/// the let that binds it to something that is not another local's field, or the `case` whose
/// pattern takes it alone out of a record or a product that nothing else names. Lets that only
/// name a field, and other patterns, may share the map with another name.
fn scope_of<'f>(
    monotypes: &Monotypes,
    function: &'f Function,
    local: LocalId,
    map: MonotypeId,
) -> Option<&'f Expression> {
    if function.parameters.iter().any(|parameter| parameter.id == local) {
        return Some(&function.body);
    }
    let mut scope = None;
    visit_ref(&function.body, &mut |expression| match &expression.kind {
        ExpressionKind::Let { bindings, .. } => {
            for binding in bindings {
                if binding.local.id == local && Path::of(&binding.value).is_none() {
                    scope = Some(expression);
                }
            }
        }
        ExpressionKind::Lambda { parameters, body }
            if parameters.iter().any(|parameter| parameter.id == local) =>
        {
            scope = Some(body.as_ref());
        }
        ExpressionKind::Case { scrutinees, alternatives }
            if takes_apart_alone(monotypes, function, scrutinees, alternatives, local, map) =>
        {
            scope = Some(expression);
        }
        _ => {}
    });
    scope
}

/// Whether an alternative binds the local to a field of a record or a product that one of the
/// scrutinees is, and nothing else names what the local holds: the scrutinee is computed there from
/// no local that may hold the map, or is a field of a local seen nowhere else, which is itself a local a scope
/// is known of; and every other local the pattern binds of it is of a type that cannot hold a
/// map of this type.
///
/// ```purescript
/// step (ledger /\ seed) event = ...
/// ```
///
/// binds `ledger` alone of the accumulator a fold passes, which only the pattern names.
fn takes_apart_alone(
    monotypes: &Monotypes,
    function: &Function,
    scrutinees: &[Expression],
    alternatives: &[Alternative],
    local: LocalId,
    map: MonotypeId,
) -> bool {
    let bound_here = |pattern: &Pattern| {
        let mut bound = false;
        pattern.for_each_local(&mut |other| bound |= other.id == local);
        bound
    };
    let found = alternatives.iter().find_map(|alternative| {
        let position = alternative.patterns.iter().position(bound_here)?;
        Some((&alternative.patterns[position], position))
    });
    let Some((pattern, position)) = found else { return false };
    let mut others_apart = true;
    pattern.for_each_local(&mut |other| {
        others_apart &= other.id == local || !may_hold(monotypes, other.monotype, map);
    });
    if !others_apart || !bound_alone(monotypes, pattern, local) {
        return false;
    }
    let Some(scrutinee) = scrutinees.get(position) else { return false };
    let Some(path) = Path::of(scrutinee) else {
        // What the case computes is named by its pattern alone, unless it holds a local that
        // may hold the map.
        let references = free_local_references(scrutinee);
        return !references.iter().any(|local| may_hold(monotypes, local.monotype, map));
    };
    let scrutinee = path;
    let mut mentions = 0;
    visit_ref(&function.body, &mut |expression| {
        mentions += usize::from(
            matches!(expression.kind, ExpressionKind::Local(id) if id == scrutinee.root),
        );
    });
    mentions == 1
        && scrutinee.root != local
        && scope_of(monotypes, function, scrutinee.root, map).is_some()
}

/// Whether the pattern reaches the local through fields of records and of constructors that
/// are alone in their type, naming nothing on the way.
fn bound_alone(monotypes: &Monotypes, pattern: &Pattern, local: LocalId) -> bool {
    match &pattern.kind {
        PatternKind::Variable(bound) | PatternKind::Named { local: bound, .. } => bound.id == local,
        PatternKind::Record(fields) => {
            fields.iter().any(|(_, field)| bound_alone(monotypes, field, local))
        }
        PatternKind::Constructor { data, arguments, .. } => {
            monotypes.known_constructors(data).is_some_and(|all| all.len() == 1)
                && arguments.iter().any(|argument| bound_alone(monotypes, argument, local))
        }
        _ => false,
    }
}

/// Whether a value of the type holds no reference at all.
fn is_plain(monotypes: &Monotypes, monotype: MonotypeId) -> bool {
    matches!(
        monotypes.get(monotype),
        Monotype::Int
            | Monotype::Number
            | Monotype::Boolean
            | Monotype::Char
            | Monotype::String
            | Monotype::Unit
            | Monotype::Int64
            | Monotype::UInt64
    )
}

/// The smallest expression of the scope around the lookup that answers a plain value: past its
/// end nothing holds what the lookup found, as in `(Map.lookup key items).units < wanted`.
fn peek_boundary(
    monotypes: &Monotypes,
    scope: &Expression,
    lookup: &Expression,
) -> Option<*const Expression> {
    let mut around = vec![];
    if !enclosing(scope, lookup, &mut around) {
        return None;
    }
    let plain = around.iter().rev().skip(1).find(|outer| is_plain(monotypes, outer.monotype));
    plain.map(|outer| std::ptr::from_ref(*outer))
}

/// Whether `target` is `expression` or inside it, with the expressions from `expression` down to
/// it pushed onto `around`.
fn enclosing<'e>(
    expression: &'e Expression,
    target: &Expression,
    around: &mut Vec<&'e Expression>,
) -> bool {
    around.push(expression);
    if std::ptr::eq(expression, target) {
        return true;
    }
    let mut found = false;
    for_each_child(expression, &mut |child| found = found || enclosing(child, target, around));
    if !found {
        around.pop();
    }
    found
}

fn contains(expression: &Expression, target: &Expression) -> bool {
    let mut found = false;
    visit_ref(expression, &mut |inner| found |= std::ptr::eq(inner, target));
    found
}

/// Where a walk of a scope is, in the order the code runs, against the lookup it is for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Phase {
    /// The lookup has not run. Another lookup of the map here answers for itself: it is a take,
    /// whose walk meets this lookup after it and fails, or a peek gone before this one runs.
    Before,
    /// What the lookup found is held.
    Holding,
    /// Past the end of a peek: nothing holds what it found any more.
    Gone,
}

/// A walk of a local's scope, in the order the code runs, that checks every mention of the map's
/// version. Of a `case` or an `if` that the lookup is inside of, it walks the code that may run
/// in one go with the lookup: never another branch's body, which runs instead.
struct Scan<'s, 'p> {
    summaries: &'s Summaries<'p>,
    map: &'s Path,
    /// The take, which reads the map; every other lookup of it after it is an error.
    lookup: Option<&'s Expression>,
    /// Whether `lookup` is a walk over the map's values instead, past which the map is only read.
    walk: bool,
    /// The expression past whose end a peek is gone.
    boundary: Option<*const Expression>,
    phase: Phase,
    /// The keys the map is written at, as paths of this function's locals.
    keys: Vec<Path>,
    /// The key arguments of the inserts that write it, here and in the functions it is passed to.
    inserts: Vec<*const Expression>,
}

impl<'s, 'p> Scan<'s, 'p> {
    fn new(
        summaries: &'s Summaries<'p>,
        map: &'s Path,
        lookup: Option<&'s Expression>,
        boundary: Option<*const Expression>,
    ) -> Self {
        let phase = if lookup.is_some() { Phase::Before } else { Phase::Holding };
        let (keys, inserts) = (vec![], vec![]);
        Scan { summaries, map, lookup, walk: false, boundary, phase, keys, inserts }
    }

    fn expression(&mut self, expression: &Expression) -> bool {
        if self.phase == Phase::Gone {
            return true;
        }
        let holds = self.visit(expression);
        if self.boundary == Some(std::ptr::from_ref(expression)) && self.phase == Phase::Holding {
            self.phase = Phase::Gone;
        }
        holds
    }

    fn visit(&mut self, expression: &Expression) -> bool {
        if let Some(path) = Path::of(expression) {
            return matches!(path.towards(self.map), Towards::Apart);
        }
        match &expression.kind {
            ExpressionKind::Foreign { foreign: Foreign::HashMap(operation), arguments }
                if arguments.last().and_then(Path::of).as_ref() == Some(self.map) =>
            {
                let [others @ .., _] = arguments.as_slice() else { return false };
                others.iter().all(|other| self.expression(other))
                    && self.operation(*operation, others, expression)
            }
            ExpressionKind::Update { record, updates } => {
                if !updates_hold(updates, &mut |value| self.expression(value)) {
                    return false;
                }
                match Path::of(record) {
                    Some(path) => match path.towards(self.map) {
                        Towards::Apart => true,
                        Towards::Holding(rest) => self.gone() || replaces(updates, &rest),
                        Towards::Inside => self.gone(),
                    },
                    None => self.expression(record),
                }
            }
            ExpressionKind::Apply { function, arguments } => {
                let callee = match function.kind {
                    ExpressionKind::Function(callee) => Some(callee),
                    _ => None,
                };
                if callee.is_none() && !self.expression(function) {
                    return false;
                }
                let evaluated = arguments
                    .iter()
                    .all(|argument| Path::of(argument).is_some() || self.expression(argument));
                // The callee runs once every argument is computed.
                evaluated
                    && arguments.iter().enumerate().all(|(position, argument)| {
                        let Some(path) = Path::of(argument) else { return true };
                        match (path.towards(self.map), callee) {
                            (Towards::Apart, _) => true,
                            _ if self.gone() => true,
                            (Towards::Holding(rest), Some(callee)) => {
                                self.passes(callee, position, &rest, arguments)
                            }
                            _ => false,
                        }
                    })
            }
            // What runs later or more than once must not see the map at all.
            ExpressionKind::Lambda { body, .. } => !mentions(body, self.map.root),
            ExpressionKind::EffectEach { array, body, .. } => {
                self.expression(array) && (self.gone() || !mentions(body, self.map.root))
            }
            ExpressionKind::If { condition, then, otherwise } => {
                if !self.expression(condition) {
                    return false;
                }
                match self.lookup {
                    Some(lookup) if contains(then, lookup) => self.expression(then),
                    Some(lookup) if contains(otherwise, lookup) => self.expression(otherwise),
                    _ => self.expression(then) && self.expression(otherwise),
                }
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                scrutinees.iter().all(|scrutinee| self.expression(scrutinee))
                    && self.alternatives(alternatives)
            }
            _ => {
                let mut holds = true;
                for_each_child(expression, &mut |child| holds = holds && self.expression(child));
                holds
            }
        }
    }

    fn gone(&self) -> bool {
        self.phase == Phase::Gone
    }

    /// The guards and bodies of a `case`'s alternatives that may run in one go with the lookup:
    /// when it is in a body, the guards tried before it and that body; when it is in a guard,
    /// everything that may run after that guard as well; otherwise all of them.
    fn alternatives(&mut self, alternatives: &[Alternative]) -> bool {
        let inside = |alternative: &Alternative| {
            self.lookup.is_some_and(|lookup| {
                guarded_branches(&alternative.body).iter().any(|(guards, body)| {
                    contains(body, lookup) || guards.iter().any(|guard| contains(guard, lookup))
                })
            })
        };
        let (Some(lookup), true) = (self.lookup, alternatives.iter().any(inside)) else {
            let mut holds = true;
            for_each_alternative_child(alternatives, &mut |child| {
                holds = holds && self.expression(child);
            });
            return holds;
        };
        let mut run = vec![];
        let mut past_guard = false;
        for alternative in alternatives {
            for (guards, body) in guarded_branches(&alternative.body) {
                let guarded = guards.iter().any(|guard| contains(guard, lookup));
                run.extend(guards);
                if past_guard || guarded {
                    run.push(body);
                    past_guard = true;
                } else if contains(body, lookup) {
                    run.push(body);
                    return run.into_iter().all(|code| self.expression(code));
                }
            }
        }
        run.into_iter().all(|code| self.expression(code))
    }
    /// Whether an operation on the map leaves the value the take read to it: it asks after keys,
    /// or writes the map at a key, which the caller checks is the take's.
    fn operation(
        &mut self,
        operation: HashMapOperation,
        others: &[Expression],
        expression: &Expression,
    ) -> bool {
        if self.gone() {
            return true;
        }
        if self.lookup.is_some_and(|lookup| std::ptr::eq(lookup, expression)) {
            self.phase = Phase::Holding;
            return true;
        }
        if self.walk {
            return match self.phase {
                Phase::Before => true,
                _ => only_reads(operation),
            };
        }
        match operation {
            HashMapOperation::Member | HashMapOperation::Size | HashMapOperation::IsEmpty => true,
            HashMapOperation::Insert | HashMapOperation::Delete => match Path::of(&others[0]) {
                Some(key) => {
                    self.keys.push(key);
                    if operation == HashMapOperation::Insert {
                        self.inserts.push(std::ptr::from_ref(&others[0]));
                    }
                    true
                }
                None => false,
            },
            HashMapOperation::Lookup | HashMapOperation::Get => self.phase == Phase::Before,
            _ => false,
        }
    }

    /// Whether a call that passes what holds the map at `rest` writes it only at a key of its
    /// arguments, which is then one of this function's.
    fn passes(
        &mut self,
        callee: FunctionId,
        position: usize,
        rest: &[SmolStr],
        arguments: &[Expression],
    ) -> bool {
        if self.walk && self.phase == Phase::Holding {
            // Past a walk the map is only read: turned into its tree, or passed to a function
            // that never writes it.
            let conversion = Conversion::of(self.summaries.program.function(callee));
            let unwritten = |overwrite| matches!(overwrite, Overwrite::At { key: None, ref inserts } if inserts.is_empty());
            return conversion == Some(Conversion::ToTree)
                || unwritten(self.summaries.overwrite(callee, position, rest));
        }
        match self.summaries.overwrite(callee, position, rest) {
            Overwrite::At { key: None, inserts } => {
                self.inserts.extend(inserts);
                true
            }
            Overwrite::At { key: Some(key), inserts } => {
                let passed = arguments.get(key.parameter).and_then(Path::of);
                match passed {
                    Some(passed) => {
                        self.keys.push(passed.extended(&key.labels));
                        self.inserts.extend(inserts);
                        true
                    }
                    None => false,
                }
            }
            Overwrite::Anything => false,
        }
    }
}

/// Whether the updates replace the field at `rest`, so that the record they make holds no map
/// of the one they update.
fn replaces(updates: &[RecordUpdate], rest: &[SmolStr]) -> bool {
    let Some((first, deeper)) = rest.split_first() else { return false };
    updates.iter().any(|update| match update {
        RecordUpdate::Leaf { label, .. } => label == first,
        RecordUpdate::Branch { label, updates } => label == first && replaces(updates, deeper),
    })
}

fn updates_hold(updates: &[RecordUpdate], check: &mut impl FnMut(&Expression) -> bool) -> bool {
    updates.iter().all(|update| match update {
        RecordUpdate::Leaf { value, .. } => check(value),
        RecordUpdate::Branch { updates, .. } => updates_hold(updates, check),
    })
}

fn mentions(expression: &Expression, local: LocalId) -> bool {
    crate::monomorphic::traversal::mentions_local(expression, local)
}

/// The branches of an alternative's right-hand side: the values of their guards, and the body.
fn guarded_branches(guarded: &Guarded) -> Vec<(Vec<&Expression>, &Expression)> {
    match guarded {
        Guarded::Unconditional(body) => vec![(vec![], body)],
        Guarded::Guards(branches) => branches
            .iter()
            .map(|branch| (branch.guards.iter().map(Guard::value).collect(), &branch.body))
            .collect(),
    }
}

/// Whether a value of type `outer` may hold a value of type `inner`: unknown types and functions,
/// which may close over anything, may.
fn may_hold(monotypes: &Monotypes, outer: MonotypeId, inner: MonotypeId) -> bool {
    let mut seen = FxHashSet::default();
    let mut pending = vec![outer];
    while let Some(monotype) = pending.pop() {
        if monotype == inner || monotypes.same_without_causes(monotype, inner) {
            return true;
        }
        if !seen.insert(monotype) {
            continue;
        }
        match monotypes.get(monotype) {
            Monotype::Int
            | Monotype::Number
            | Monotype::Boolean
            | Monotype::Char
            | Monotype::String
            | Monotype::Unit
            | Monotype::Int64
            | Monotype::UInt64
            | Monotype::BigInt
            | Monotype::Regex => {}
            Monotype::Array(element)
            | Monotype::FixedArray(_, element)
            | Monotype::Effect(element)
            | Monotype::Reference(element)
            | Monotype::MutableArray(element)
            | Monotype::Object(element)
            | Monotype::Nullable(element)
            | Monotype::Lazy(element)
            | Monotype::ConsList(element) => pending.push(*element),
            Monotype::HashMap(key, value) | Monotype::OrderedMap(key, value) => {
                pending.extend([*key, *value]);
            }
            Monotype::Record(fields) => pending.extend(fields.iter().map(|field| field.monotype)),
            Monotype::Data(data) | Monotype::Recursive(data) => {
                let Some(constructors) = monotypes.known_constructors(data) else { return true };
                for constructor in constructors.iter() {
                    pending.extend(constructor.fields.iter().copied());
                }
            }
            _ => return true,
        }
    }
    false
}

/// Whether an operation only reads the map, handing out at most its values, never a map that
/// holds them.
fn only_reads(operation: HashMapOperation) -> bool {
    matches!(
        operation,
        HashMapOperation::Member
            | HashMapOperation::Size
            | HashMapOperation::IsEmpty
            | HashMapOperation::Lookup
            | HashMapOperation::Get
            | HashMapOperation::SortedEntries
            | HashMapOperation::FoldedLeft { .. }
            | HashMapOperation::FoldedRight { .. }
            | HashMapOperation::Min
            | HashMapOperation::Max
            | HashMapOperation::AtMost
            | HashMapOperation::Below
            | HashMapOperation::AtLeast
            | HashMapOperation::Above
    )
}
