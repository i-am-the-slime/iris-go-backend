//! Lists that one producer builds and one consumer reads, streamed from the one into the other.
//!
//! `Map.values`, `Set.toUnfoldable` and `Map.toUnfoldable` at `List`, `List.fromFoldable` and
//! their kin build a `List` cell by cell, and the code that reads such a list often reads it once,
//! front to back: `Array.fromFoldable`, a fold such as `sum`, `length` or `foldl`, `for_`, or a
//! `List.filter`, `map`, `List.reverse` or `List.sortBy` on the way to one of those. In a view
//! that runs on every step of a reducer that is a heap of short-lived cells, each a pointer the
//! collector scans. Here the list is never built: the consumer's step runs where the producer
//! would have made a cell.
//!
//! ```go
//! // Map.values todos # Array.fromFoldable # Array.filter (not <<< _.done) <#> _.title
//! accumulator := []string{}
//! for _, value := range todos.All() {
//!     var result []string
//!     if !value.Done {
//!         result = append(accumulator, value.Title)
//!     } else {
//!         result = accumulator
//!     }
//!     accumulator = result
//! }
//! ```
//!
//! # Shape in
//!
//! A consumer applied to a list expression:
//!
//! - `Array.fromFoldable`, or `List.toUnfoldable` at `Array`, an `unfoldr` whose step takes the
//!   list apart cell by cell; and an array's `length`, `foldl`, `filter` or `map` of what
//!   `Array.fromFoldable` makes, through more `filter`s and `map`s;
//! - a *walker*: a function `go state list` that matches its list against `Nil` and `Cons x xs`
//!   and, for `Cons`, only calls itself on `xs` with the next state, as `foldl`'s `go` does and
//!   `sum`, `length`, `all` and `foldr` and `for_` through `List.reverse` come to.
//!
//! The list expression is a chain that ends in a producer:
//!
//! - a *builder*: a function with a list parameter, its *tail*, that answers the tail with
//!   elements consed in front, by itself or by calls of itself whose tail is again such an
//!   answer, as the walks of a `Map`'s or a `Set`'s tree that `foldr Cons Nil` and
//!   `foldrWithIndex` come to;
//! - an *accumulator*: a function that only conses onto one of its list parameters as it calls
//!   itself and answers it reversed wherever it stops, as `unfoldr` at `List` does, or as it is;
//! - a map kept in order, or an array, folded from the right with a step that conses onto its
//!   accumulator, as `Map.values` of such a map and `List.fromFoldable` of an array are;
//! - `Cons` and `Nil` themselves.
//!
//! In between may stand *transformers*, walkers that are accumulators of their state, as
//! `List.filter`'s and `List.reverse`'s walks are; `List.map`'s chunked walk; and small functions
//! that call one of the others, inlined to be seen through. `Array.fromFoldable` of what
//! `List.sortBy` sorts is the array of the list it sorts, sorted by `Array.sortBy`, as both sort
//! stably.
//!
//! # Shape out
//!
//! The consumer's fold over the producer's elements. A builder becomes a new function that
//! carries the consumer's state where the builder carried its tail and steps it where it consed,
//! an accumulator one that steps the state where it consed; a fold of a map or an array folds
//! with the consumer's step instead; a transformer's step runs inside the consumer's, or, over a
//! list nothing here produces, becomes such a new function. `Array.fromFoldable`'s step is
//! `snoc`, which grows the array in place, from room for every element where the count is known.
//! A list read back to front, through `List.reverse`, is folded from the right.
//!
//! A list that is bound and read twice, stored, or handed to anything else is still built, as is
//! one whose builder would recurse deeper as a fold from the left than it did building, as
//! `List.range`'s would.
//!
//! Such a list, when it is `List.map`'s, `List.filter`'s or `List.zipWith`'s, is built front to back
//! in one walk ([`super::forward_lists`]); when it is `List.sortBy`'s, it is the array of the list
//! sorted and consed up from the last element, as for a consumer.
//!
//! # Why not earlier
//!
//! A fold of a map kept in order takes a step of any type only once `hash-maps` has made it a
//! loop over the map; before, it is a call of a function specialized at the list. The walkers,
//! builders and accumulators are what simplification leaves of the library's folds.
//!
//! # Relies on
//!
//! `hash-maps`, whose folds of maps it reads and writes, and simplification, whose inlined and
//! specialized walks it recognises; `List.map`'s and `List.sortBy`'s by the local functions of the
//! lists library that `primitives::known_local` names. The arrays grow in place, which a
//! persistent program does not do, so there the lists are still built.
//!
//! # Leaves for
//!
//! The functions no longer called, for `reuse-cells`' pruning; lets that only rename, for
//! `substitute-aliases`.
//!
//! # Pays on
//!
//! <a reducer that renders a 100 000-entry map 80 times (go_style 1804900002 at scale), 95%>,
//! <sweep set.toUnfoldable-int, 78%>, <sweep map.keys-values, 29%>,
//! <a 300 000-cell list mapped, filtered, zipped and sorted by `comparing f` and `flip compare`
//! 30 times, 82%>, <the same without its sorts, 12%>.
//!
//! # Fires on
//!
//! go_style 1804900001 to 1804900004; go 1796900001 and the checked red-black fixtures,
//! 1801500001, 1802000002, 1803300004, 1804500002; go_style 1807500001.

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use crate::context::Context;
use crate::foreign::{self, Comparison, Foreign, Iteration, Operator};
use crate::maps::HashMapOperation;
use crate::modules::Modules;
use crate::monomorphic::traversal::{
    for_each_binder_mut, for_each_child, for_each_child_mut, free_local_references, mentions_local,
    visit,
};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, FunctionSpelling,
    Guard, Guarded, Literal, Local, LocalId, Pattern, PatternKind, Program,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};
use crate::primitives::{KnownLocal, known_local};

const LIST_MODULE: &str = "Data.List.Types";

const MAP_MODULE: &str = "Data.Map.Internal";

const TREE_NODE: &str = "Node";

const TREE_NODE_FIELDS: usize = 6;

const TREE_SIZE_FIELD: usize = 1;

/// The most expression nodes a function may have to be inlined to be seen through.
const LARGEST_INLINED: usize = 40;

/// How many inlined functions deep a list is followed to its producer.
const DEEPEST_INLINING: usize = 6;

/// Streams every list a known producer builds into the known consumer that reads it once.
pub(super) fn stream_lists<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
) where
    Q: checking::ExternalQueries,
{
    let list_module = modules.indices().find(|&module| modules.name(module) == LIST_MODULE);
    let Some(list_file) = list_module.map(|module| modules.file(module)) else { return };
    let lists = named_types(program, monotypes, list_file, "List", context);
    if lists.is_empty() {
        return;
    }
    let map_module = modules.indices().find(|&module| modules.name(module) == MAP_MODULE);
    let trees = match map_module {
        Some(module) => named_types(program, monotypes, modules.file(module), "Map", context),
        None => FxHashSet::default(),
    };
    let next_local = crate::emit::reuse::first_unused_local(program);
    let mut streams = Streams {
        functions: std::mem::take(&mut program.functions),
        monotypes,
        lists,
        trees,
        ordering: ordering_data(context),
        appending: false,
        next_local,
        shapes: FxHashMap::default(),
        accumulators: FxHashMap::default(),
        inlining: 0,
    };
    streams.classify();
    let mut index = 0;
    while index < streams.functions.len() {
        let placeholder = Expression::new(ExpressionKind::Unit, streams.functions[index].result);
        let mut body = std::mem::replace(&mut streams.functions[index].body, placeholder);
        streams.rewrite(&mut body);
        streams.functions[index].body = body;
        index += 1;
    }
    program.functions = streams.functions;
}

fn ordering_data<Q>(context: &mut Context<'_, Q>) -> Option<DataType>
where
    Q: checking::ExternalQueries,
{
    let file_id = context.queries.module_file("Data.Ordering")?;
    let module = context.module(file_id).ok()?;
    let (item, _) = module
        .indexed
        .items
        .iter_types()
        .find(|(_, item)| item.name.as_deref() == Some("Ordering"))?;
    Some(DataType { file_id, item, arguments: std::sync::Arc::from([]) })
}

fn named_types<Q>(
    program: &Program,
    monotypes: &Monotypes,
    file: files::FileId,
    type_name: &str,
    context: &mut Context<'_, Q>,
) -> FxHashSet<MonotypeId>
where
    Q: checking::ExternalQueries,
{
    let mut lists = FxHashSet::default();
    let mut seen = FxHashSet::default();
    let mut note = |monotype: MonotypeId| {
        if !seen.insert(monotype) {
            return;
        }
        if let Monotype::Data(data) = monotypes.get(monotype)
            && data.file_id == file
            && context.type_name(data.file_id, data.item).is_ok_and(|name| name == type_name)
        {
            lists.insert(monotype);
        }
    };
    for function in &program.functions {
        function.parameters.iter().for_each(|parameter| note(parameter.monotype));
        visit(&function.body, &mut |node| note(node.monotype));
    }
    lists
}

/// Which end of a list a fold starts at.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Direction {
    /// From the first element, as `foldl`.
    Left,
    /// From the last element, as `foldr`.
    Right,
}

impl Direction {
    fn flipped(self) -> Direction {
        match self {
            Direction::Left => Direction::Right,
            Direction::Right => Direction::Left,
        }
    }
}

/// What a consumer does with an element: the next state, in terms of the state and the element.
#[derive(Clone, Debug)]
struct Step {
    state: Local,
    element: Local,
    next: Expression,
}

/// What a function is to the lists it is handed or answers.
#[derive(Clone, Debug)]
enum Shape {
    /// Answers its parameter `tail` with elements consed in front. A fold from the left would
    /// make calls of it in tail position calls that are not, and so recurse deeper, when
    /// `deepens`.
    Builder {
        tail: usize,
        deepens: bool,
    },
    Walker(Box<Walker>),
    /// `List.map`'s chunked walk, which maps by `mapped`, a function of `element` and of the
    /// `captures` its leading parameters pass along unchanged; the parameter after them gathers
    /// the chunks.
    ChunkedMap {
        captures: Vec<Local>,
        element: Local,
        mapped: Box<Expression>,
    },
    /// Small and not recursive: inlined to be seen through.
    Inlined,
    Opaque,
}

#[derive(Clone, Debug)]
struct Walker {
    parameters: Vec<Local>,
    list: usize,
    /// The one parameter the walker's calls of itself change.
    state: usize,
    head: Option<Local>,
    /// What the walker does at `Cons`, its leaves its calls of itself.
    step: Guarded,
    /// What it answers at `Nil`.
    nil: Expression,
    /// When its state is a list it only conses onto: whether it answers it in the order it
    /// walked, reversed, rather than as it is.
    transforms: Option<Order>,
}

/// The order a transformer hands its elements on in.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Order {
    Kept,
    Reversed,
}

struct Streams<'s> {
    functions: Vec<Function>,
    monotypes: &'s mut Monotypes,
    lists: FxHashSet<MonotypeId>,
    trees: FxHashSet<MonotypeId>,
    ordering: Option<DataType>,
    appending: bool,
    next_local: u32,
    shapes: FxHashMap<FunctionId, Shape>,
    accumulators: FxHashMap<FunctionId, Accumulator>,
    inlining: usize,
}

/// A function that only conses onto its parameter `position` as it calls itself, and answers it
/// wherever it stops: reversed, so that it hands on what it conses in the order it consed it, or
/// as it is.
#[derive(Clone, Copy, Debug)]
struct Accumulator {
    position: usize,
    order: Order,
}

impl Streams<'_> {
    fn rewrite(&mut self, expression: &mut Expression) {
        let declared = self.functions.len();
        match self.consumed(expression) {
            Some(streamed) => {
                let position = expression.position;
                *expression = streamed.located(position);
            }
            // The folds derived on the way are of no use.
            None => {
                for id in declared..self.functions.len() {
                    self.shapes.remove(&FunctionId(id as u32));
                }
                self.functions.truncate(declared);
                if let Some(sorted) = self.sorted_list(expression) {
                    let position = expression.position;
                    *expression = sorted.located(position);
                } else if let Some(built) = self.forward_list(expression) {
                    let position = expression.position;
                    *expression = built.located(position);
                }
            }
        }
        for_each_child_mut(expression, &mut |child| self.rewrite(child));
    }

    fn is_list(&self, monotype: MonotypeId) -> bool {
        self.lists.contains(&monotype)
    }

    fn fresh(&mut self, name: &str, monotype: MonotypeId) -> Local {
        Local::fresh(&mut self.next_local, SmolStr::new(name), monotype)
    }

    fn shape(&self, id: FunctionId) -> &Shape {
        self.shapes.get(&id).unwrap_or(&Shape::Opaque)
    }

    // ---------------------------------------------------------------------------------------
    // What each function is

    fn classify(&mut self) {
        for index in 0..self.functions.len() {
            let id = FunctionId(index as u32);
            let shape = self.shape_of(id);
            self.shapes.insert(id, shape);
        }
        // An accumulator that answers its list reversed calls a function that reverses it, which
        // is known only once the walkers and the accumulators that answer theirs as it is are.
        for reversal in [false, true] {
            for index in 0..self.functions.len() {
                let id = FunctionId(index as u32);
                if self.accumulators.contains_key(&id) {
                    continue;
                }
                if let Some(accumulator) = self.accumulator(id, reversal) {
                    self.accumulators.insert(id, accumulator);
                }
            }
        }
        for (id, accumulator) in &self.accumulators {
            if let Some(Shape::Walker(walker)) = self.shapes.get_mut(id)
                && walker.state == accumulator.position
            {
                walker.transforms = Some(accumulator.order);
            }
        }
    }

    fn shape_of(&self, id: FunctionId) -> Shape {
        let function = &self.functions[id.0 as usize];
        if let Some(chunked) = self.chunked_map(id, function) {
            return chunked;
        }
        if let Some(walker) = self.walker(id, function) {
            return Shape::Walker(Box::new(walker));
        }
        if let Some(builder) = self.builder(id, function) {
            return builder;
        }
        let recursive = mentions_function(&function.body, id);
        if !recursive && size(&function.body) <= LARGEST_INLINED {
            return Shape::Inlined;
        }
        Shape::Opaque
    }

    /// `chunkedRevMap`, with the function it maps by read off its last chunk of one element,
    /// `Cons (f x1) Nil`.
    fn chunked_map(&self, id: FunctionId, function: &Function) -> Option<Shape> {
        let spelling = self.monotypes.function_spellings.get(&function.name);
        let chunked = matches!(spelling, Some(FunctionSpelling::Lifted { local, .. })
            if known_local(local) == Some(KnownLocal::MapChunks));
        let gathered = function.parameters.len().checked_sub(2)?;
        if !chunked || !self.calls_unrolled_map(function) {
            return None;
        }
        let captures = function.parameters[..gathered].to_vec();
        if !passes_unchanged(&function.body, id, &captures) {
            return None;
        }
        let mut found = None;
        visit(&function.body, &mut |node| {
            let ExpressionKind::Case { alternatives, .. } = &node.kind else { return };
            for alternative in alternatives {
                let ([pattern], Guarded::Unconditional(body)) =
                    (alternative.patterns.as_slice(), &alternative.body)
                else {
                    continue;
                };
                let PatternKind::Constructor { constructor: 1, arguments, .. } = &pattern.kind
                else {
                    continue;
                };
                let [head, rest] = arguments.as_slice() else { continue };
                let (
                    PatternKind::Variable(element),
                    PatternKind::Constructor { constructor: 0, .. },
                ) = (&head.kind, &rest.kind)
                else {
                    continue;
                };
                let ExpressionKind::Construct { constructor: 1, arguments: built, .. } = &body.kind
                else {
                    continue;
                };
                if let [mapped, nil] = built.as_slice()
                    && matches!(nil.kind, ExpressionKind::Construct { constructor: 0, .. })
                    && free_local_references(mapped).iter().all(|reference| {
                        matches!(reference.kind, ExpressionKind::Local(id)
                            if id == element.id || captures.iter().any(|capture| capture.id == id))
                    })
                {
                    found = Some(Shape::ChunkedMap {
                        captures: captures.clone(),
                        element: element.clone(),
                        mapped: Box::new(mapped.clone()),
                    });
                }
            }
        });
        found
    }

    /// Whether the function calls the `reverseUnrolledMap` that `chunkedRevMap` ends in.
    fn calls_unrolled_map(&self, function: &Function) -> bool {
        let mut found = false;
        visit(&function.body, &mut |node| {
            let ExpressionKind::Function(id) = node.kind else { return };
            let name = &self.functions[id.0 as usize].name;
            found |= matches!(self.monotypes.function_spellings.get(name),
                Some(FunctionSpelling::Lifted { local, .. })
                    if known_local(local) == Some(KnownLocal::MapUnrolled));
        });
        found
    }

    /// The function as a walker of one of its list parameters.
    fn walker(&self, id: FunctionId, function: &Function) -> Option<Walker> {
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return None;
        };
        let [scrutinee] = scrutinees.as_slice() else { return None };
        let ExpressionKind::Local(walked) = scrutinee.kind else { return None };
        let list = function.parameters.iter().position(|parameter| parameter.id == walked)?;
        if !self.is_list(scrutinee.monotype) {
            return None;
        }
        let mut nil = None;
        let mut cons = None;
        for alternative in alternatives {
            let [pattern] = alternative.patterns.as_slice() else { return None };
            match &pattern.kind {
                PatternKind::Constructor { constructor: 0, .. } if nil.is_none() => {
                    let Guarded::Unconditional(body) = &alternative.body else { return None };
                    nil = Some(body.clone());
                }
                PatternKind::Constructor { constructor: 1, arguments, .. } if cons.is_none() => {
                    let [head, tail] = arguments.as_slice() else { return None };
                    let head = match &head.kind {
                        PatternKind::Variable(local) => Some(local.clone()),
                        PatternKind::Wildcard => None,
                        _ => return None,
                    };
                    let tail = match &tail.kind {
                        PatternKind::Variable(local) => Some(local.id),
                        PatternKind::Wildcard => None,
                        _ => return None,
                    };
                    cons = Some((head, tail, alternative.body.clone()));
                }
                PatternKind::Wildcard if nil.is_none() && cons.is_some() => {
                    let Guarded::Unconditional(body) = &alternative.body else { return None };
                    nil = Some(body.clone());
                }
                PatternKind::Variable(local) if nil.is_none() && cons.is_some() => {
                    let Guarded::Unconditional(body) = &alternative.body else { return None };
                    if mentions_local(body, local.id) {
                        return None;
                    }
                    nil = Some(body.clone());
                }
                _ => return None,
            }
        }
        let (nil, (head, tail, step)) = (nil?, cons?);
        let tail = tail?;
        if !exhaustive(&step) {
            return None;
        }
        let count = function.parameters.len();
        let mut leaves = vec![];
        let mut leaves_ok = true;
        for_each_leaf(&step, &mut |leaf| match &leaf.kind {
            ExpressionKind::Apply { function: called, arguments }
                if matches!(called.kind, ExpressionKind::Function(callee) if callee == id)
                    && arguments.len() == count
                    && matches!(arguments[list].kind, ExpressionKind::Local(local) if local == tail) =>
            {
                leaves.push(arguments.clone());
            }
            _ => leaves_ok = false,
        });
        if !leaves_ok || leaves.is_empty() {
            return None;
        }
        let tail_uses = count_mentions_guarded(&step, tail);
        if tail_uses != leaves.len() || mentions_local(&nil, tail) {
            return None;
        }
        if mentions_local(&nil, walked) || guarded_mentions(&step, walked) {
            return None;
        }
        let changed: Vec<usize> = (0..count)
            .filter(|&position| position != list)
            .filter(|&position| {
                let parameter = function.parameters[position].id;
                leaves.iter().any(|arguments| {
                    !matches!(arguments[position].kind, ExpressionKind::Local(local) if local == parameter)
                })
            })
            .collect();
        let [state] = changed.as_slice() else { return None };
        let state = *state;
        let walker = Walker {
            parameters: function.parameters.clone(),
            list,
            state,
            head,
            step,
            nil,
            transforms: None,
        };
        Some(walker)
    }

    /// The function as an accumulator: a function that only conses onto one of its list
    /// parameters as it calls itself, and answers it, as it is or reversed, wherever it stops.
    /// `reversal` tells which calls reverse a list, `None` while none is known.
    fn accumulator(&self, id: FunctionId, reversal: bool) -> Option<Accumulator> {
        let function = &self.functions[id.0 as usize];
        let count = function.parameters.len();
        (0..count).find_map(|position| {
            let parameter = &function.parameters[position];
            if parameter.monotype != function.result || !self.is_list(parameter.monotype) {
                return None;
            }
            let order = self.accumulates(id, function, position, reversal)?;
            Some(Accumulator { position, order })
        })
    }

    fn accumulates(
        &self,
        id: FunctionId,
        function: &Function,
        position: usize,
        reversal: bool,
    ) -> Option<Order> {
        let accumulator = function.parameters[position].id;
        let count = function.parameters.len();
        let mut order = None;
        let mut calls = 0;
        let mut uses = 0;
        let mut fits = true;
        for_each_tail(&function.body, &mut |leaf| {
            let answered = match &leaf.kind {
                ExpressionKind::Apply { function: called, arguments } if matches!(called.kind, ExpressionKind::Function(callee) if callee == id) =>
                {
                    calls += 1;
                    uses += 1;
                    fits &= arguments.len() == count
                        && consed_onto(&arguments[position], accumulator).is_some()
                        && arguments.iter().enumerate().all(|(index, argument)| {
                            index == position || !mentions_local(argument, accumulator)
                        });
                    return;
                }
                ExpressionKind::Local(local) if *local == accumulator => Order::Reversed,
                _ if reversal && self.reversal_of(leaf) == Some(accumulator) => Order::Kept,
                _ => {
                    fits &= matches!(leaf.kind, ExpressionKind::Fail(_));
                    return;
                }
            };
            uses += 1;
            fits &= order.is_none_or(|known| known == answered);
            order = Some(answered);
        });
        let mentions = count_mentions(&function.body, accumulator);
        (fits && calls > 0 && mentions == uses).then_some(order?)
    }

    /// The list a call reverses: `List.reverse list`, or the walk that `List.reverse` comes to
    /// from `Nil`.
    fn reversal_of(&self, expression: &Expression) -> Option<LocalId> {
        let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
        let ExpressionKind::Function(id) = function.kind else { return None };
        let reversed = |argument: &Expression| match argument.kind {
            ExpressionKind::Local(local) => Some(local),
            _ => None,
        };
        if let [argument] = arguments.as_slice()
            && self.reverses(id)
        {
            return reversed(argument);
        }
        let Some(Shape::Walker(walker)) = self.shapes.get(&id) else { return None };
        let from_nil = matches!(
            arguments.get(walker.state)?.kind,
            ExpressionKind::Construct { constructor: 0, .. }
        );
        (self.reverses_as_walker(walker) && from_nil).then(|| reversed(&arguments[walker.list]))?
    }

    /// Whether the function is `List.reverse`: a call of a walker that conses every element
    /// onto its state, from `Nil`, and answers it as it is.
    fn reverses(&self, id: FunctionId) -> bool {
        let function = &self.functions[id.0 as usize];
        let [parameter] = function.parameters.as_slice() else { return false };
        let ExpressionKind::Apply { function: called, arguments } = &function.body.kind else {
            return false;
        };
        let ExpressionKind::Function(walker) = called.kind else { return false };
        let Some(Shape::Walker(walker)) = self.shapes.get(&walker) else { return false };
        let from_nil = matches!(
            arguments.get(walker.state).map(|argument| &argument.kind),
            Some(ExpressionKind::Construct { constructor: 0, .. })
        );
        let walks_parameter = matches!(arguments.get(walker.list).map(|argument| &argument.kind),
            Some(ExpressionKind::Local(local)) if *local == parameter.id);
        from_nil && walks_parameter && self.reverses_as_walker(walker)
    }

    /// Whether the walker conses every element it walks onto its state and answers it as it is.
    fn reverses_as_walker(&self, walker: &Walker) -> bool {
        let state = walker.parameters[walker.state].id;
        let answers_state =
            matches!(walker.nil.kind, ExpressionKind::Local(local) if local == state);
        let Guarded::Unconditional(step) = &walker.step else { return false };
        let Some(head) = &walker.head else { return false };
        let ExpressionKind::Apply { arguments: next, .. } = &step.kind else { return false };
        let conses_head = matches!(&next[walker.state].kind,
            ExpressionKind::Construct { constructor: 1, arguments: cell, .. }
                if matches!(cell[0].kind, ExpressionKind::Local(local) if local == head.id)
                    && matches!(cell[1].kind, ExpressionKind::Local(local) if local == state));
        answers_state && conses_head
    }

    /// The function as a builder of the list one of its parameters ends in.
    fn builder(&self, id: FunctionId, function: &Function) -> Option<Shape> {
        if !self.is_list(function.result) {
            return None;
        }
        let body = without_aliases(&function.body);
        let parameters = function.parameters.len();
        let tail = (0..parameters).find(|&position| {
            let parameter = &function.parameters[position];
            parameter.monotype == function.result
                && builds(&body, parameter.id, id, Some(position), parameters)
        })?;
        let tail_id = function.parameters[tail].id;
        let mut deepened = 0;
        let mut kept = 0;
        count_depth(&body, id, tail, tail_id, true, &mut deepened, &mut kept);
        let recursive = mentions_function(&function.body, id);
        recursive.then_some(Shape::Builder { tail, deepens: deepened > kept })
    }

    // ---------------------------------------------------------------------------------------
    // Consumers

    /// The expression streamed, when it consumes a list a producer builds.
    fn consumed(&mut self, expression: &Expression) -> Option<Expression> {
        match &expression.kind {
            ExpressionKind::Foreign { foreign, arguments }
                if foreign.calls(foreign::ARRAY_FROM_LIST) =>
            {
                self.array_of(&arguments[0], expression.monotype)
            }
            ExpressionKind::Foreign { foreign: Foreign::Unfoldr, arguments }
                if arguments.len() == 6 && self.takes_lists_apart(&arguments[4]) =>
            {
                self.array_of(&arguments[5], expression.monotype)
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                self.array_consumed(expression, foreign, arguments)
            }
            ExpressionKind::Apply { function, arguments } => {
                let ExpressionKind::Function(id) = function.kind else { return None };
                match self.shape(id).clone() {
                    Shape::Walker(walker) if walker.transforms.is_none() => {
                        self.walked(&walker, arguments, expression.monotype)
                    }
                    Shape::Inlined if self.inlining < DEEPEST_INLINING => {
                        let inlined = self.inlined(id, arguments)?;
                        self.inlining += 1;
                        let consumed = self.consumed_inside(&inlined);
                        self.inlining -= 1;
                        consumed
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// An array's `length`, `foldl`, `filter` or `map` of the array `Array.fromFoldable` makes
    /// of a produced list, maybe through more `filter`s and `map`s: the fold of its step over
    /// the list, so that no array but the one it answers is made.
    fn array_consumed(
        &mut self,
        expression: &Expression,
        foreign: &Foreign,
        arguments: &[Expression],
    ) -> Option<Expression> {
        let monotype = expression.monotype;
        let iteration = match foreign {
            Foreign::Call { boundary, .. } => boundary.iteration,
            _ => None,
        };
        let mut hoisted = vec![];
        let folded = match (foreign, iteration, arguments) {
            (Foreign::Operator(Operator::ArrayLength), _, [array]) => {
                let state = self.fresh("count", monotype);
                let element_type = self.array_element(array.monotype)?;
                let element = self.fresh("element", element_type);
                let one = Expression::new(ExpressionKind::Literal(Literal::Int(1)), monotype);
                let arguments = vec![state.expression(), one];
                let foreign = Foreign::Operator(Operator::IntAdd).interned();
                let next =
                    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype);
                let step = Step { state, element, next };
                let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), monotype);
                self.fold_array_of_list(array, zero, &step, &mut hoisted)?
            }
            (_, Some(Iteration::FoldLeft), [callback, seed, array]) => {
                let state = self.fresh("state", monotype);
                let element_type = self.array_element(array.monotype)?;
                let element = self.fresh("element", element_type);
                let callback = self.hoisted_callback(callback, &mut hoisted);
                let passed = vec![state.expression(), element.expression()];
                let next = self.applied(&callback, passed, monotype);
                let step = Step { state, element, next };
                self.fold_array_of_list(array, seed.clone(), &step, &mut hoisted)?
            }
            (_, Some(Iteration::Filter | Iteration::Map), [_, _]) => {
                let element_type = self.array_element(monotype)?;
                let state = self.fresh("elements", monotype);
                let element = self.fresh("element", element_type);
                let arguments = vec![state.expression(), element.expression()];
                let next = Expression::new(
                    ExpressionKind::Foreign { foreign: &Foreign::Snoc, arguments },
                    monotype,
                );
                let step = Step { state, element, next };
                let empty = Expression::new(ExpressionKind::Array(vec![]), monotype);
                let appending = std::mem::replace(&mut self.appending, true);
                let folded = self.fold_array_of_list(expression, empty, &step, &mut hoisted);
                self.appending = appending;
                folded?
            }
            _ => return None,
        };
        Some(let_bindings(hoisted, folded))
    }

    /// The fold of `step` over the array `Array.fromFoldable` makes of a produced list, through
    /// the `filter`s and `map`s around it.
    fn fold_array_of_list(
        &mut self,
        array: &Expression,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
        if foreign.calls(foreign::ARRAY_FROM_LIST) {
            return self.fold(&arguments[0], Direction::Left, seed, step, hoisted);
        }
        let Foreign::Call { boundary, .. } = foreign else { return None };
        let [callback, inner] = arguments.as_slice() else { return None };
        let input_type = self.array_element(inner.monotype)?;
        let state = self.fresh("state", step.state.monotype);
        let element = self.fresh("element", input_type);
        let next = match boundary.iteration? {
            Iteration::Filter => {
                let callback = self.hoisted_callback(callback, hoisted);
                let boolean = self.monotypes.intern(Monotype::Boolean);
                let kept = self.applied(&callback, vec![element.expression()], boolean);
                let stepped = self.apply(step, state.expression(), element.expression());
                let kind = ExpressionKind::If {
                    condition: Box::new(kept),
                    then: Box::new(stepped),
                    otherwise: Box::new(state.expression()),
                };
                Expression::new(kind, step.state.monotype)
            }
            Iteration::Map => {
                let callback = self.hoisted_callback(callback, hoisted);
                let output = self.array_element(array.monotype)?;
                let mapped = self.applied(&callback, vec![element.expression()], output);
                self.apply(step, state.expression(), mapped)
            }
            _ => return None,
        };
        let inner_step = Step { state, element, next };
        self.fold_array_of_list(inner, seed, &inner_step, hoisted)
    }

    fn array_element(&self, array: MonotypeId) -> Option<MonotypeId> {
        match *self.monotypes.get(array) {
            Monotype::Array(element) => Some(element),
            _ => None,
        }
    }

    /// A callback that is no lambda, bound once where it is passed.
    fn hoisted_callback(
        &mut self,
        callback: &Expression,
        hoisted: &mut Vec<Binding>,
    ) -> Expression {
        match callback.kind {
            ExpressionKind::Lambda { .. }
            | ExpressionKind::Local(_)
            | ExpressionKind::Function(_) => callback.clone(),
            _ => {
                let local = self.fresh("callback", callback.monotype);
                hoisted.push(Binding { local: local.clone(), value: callback.clone() });
                local.expression()
            }
        }
    }

    /// The callback applied: a lambda's body with its parameters bound, or a call.
    fn applied(
        &mut self,
        callback: &Expression,
        arguments: Vec<Expression>,
        result: MonotypeId,
    ) -> Expression {
        if let ExpressionKind::Lambda { parameters, body } = &callback.kind
            && parameters.len() == arguments.len()
        {
            let mut body = (**body).clone();
            let mut lambda_parameters = parameters.clone();
            let mut whole = Expression::new(
                ExpressionKind::Lambda {
                    parameters: lambda_parameters.clone(),
                    body: Box::new(body.clone()),
                },
                callback.monotype,
            );
            self.freshen(&mut whole);
            if let ExpressionKind::Lambda { parameters: fresh, body: fresh_body } = whole.kind {
                lambda_parameters = fresh;
                body = *fresh_body;
            }
            let bindings: Vec<Binding> = lambda_parameters
                .into_iter()
                .zip(arguments)
                .map(|(local, value)| Binding { local, value })
                .collect();
            return let_bindings(bindings, body);
        }
        let function = Box::new(callback.clone());
        Expression::new(ExpressionKind::Apply { function, arguments }, result)
    }

    /// A consumer under the lets an inlined function binds.
    fn consumed_inside(&mut self, expression: &Expression) -> Option<Expression> {
        match &expression.kind {
            ExpressionKind::Let { bindings, body } => {
                let body = self.consumed_inside(body)?;
                let kind = ExpressionKind::Let { bindings: bindings.clone(), body: Box::new(body) };
                Some(Expression::new(kind, expression.monotype))
            }
            _ => self.consumed(expression),
        }
    }

    /// `\xs -> case xs of Nil -> Nothing; Cons x rest -> Just (Tuple x rest)`.
    fn takes_lists_apart(&self, step: &Expression) -> bool {
        let ExpressionKind::Lambda { parameters, body } = &step.kind else { return false };
        let [parameter] = parameters.as_slice() else { return false };
        let ExpressionKind::Case { scrutinees, alternatives } = &body.kind else { return false };
        let [scrutinee] = scrutinees.as_slice() else { return false };
        if !matches!(scrutinee.kind, ExpressionKind::Local(id) if id == parameter.id)
            || !self.is_list(scrutinee.monotype)
            || alternatives.len() != 2
        {
            return false;
        }
        alternatives.iter().all(|alternative| {
            let ([pattern], Guarded::Unconditional(answer)) =
                (alternative.patterns.as_slice(), &alternative.body)
            else {
                return false;
            };
            let PatternKind::Constructor { constructor, arguments, .. } = &pattern.kind else {
                return false;
            };
            let ExpressionKind::Construct { arguments: answered, .. } = &answer.kind else {
                return false;
            };
            match (constructor, arguments.as_slice(), answered.as_slice()) {
                (0, [], []) => true,
                (1, [head, tail], [just]) => {
                    let (PatternKind::Variable(head), PatternKind::Variable(tail)) =
                        (&head.kind, &tail.kind)
                    else {
                        return false;
                    };
                    let ExpressionKind::Construct { arguments: pair, .. } = &just.kind else {
                        return false;
                    };
                    matches!(pair.as_slice(), [first, second]
                        if matches!(first.kind, ExpressionKind::Local(id) if id == head.id)
                            && matches!(second.kind, ExpressionKind::Local(id) if id == tail.id))
                }
                _ => false,
            }
        })
    }

    /// The array of the list's elements, snoced in order. A list `List.sortBy` sorts is the
    /// array of the list it sorts, sorted by `Array.sortBy`: both sorts are stable merge sorts.
    fn array_of(&mut self, list: &Expression, array: MonotypeId) -> Option<Expression> {
        if let Some((comparison, unsorted)) = self.sorted(list) {
            let elements = self.array_of(&unsorted, array)?;
            return Some(self.sort_by(comparison, elements));
        }
        let Monotype::Array(element) = *self.monotypes.get(array) else { return None };
        let state = self.fresh("elements", array);
        let element = self.fresh("element", element);
        let arguments = vec![state.expression(), element.expression()];
        let next =
            Expression::new(ExpressionKind::Foreign { foreign: &Foreign::Snoc, arguments }, array);
        let step = Step { state, element, next };
        let empty = Expression::new(ExpressionKind::Array(vec![]), array);
        let mut hoisted = vec![];
        let appending = std::mem::replace(&mut self.appending, true);
        let folded = self.fold(list, Direction::Left, empty, &step, &mut hoisted);
        self.appending = appending;
        let folded = folded?;
        Some(let_bindings(hoisted, folded))
    }

    /// `List.sortBy`'s `mergeAll (sequences list)`: the comparison `sequences` tests its first
    /// two elements by, as a function of both, and the list.
    fn sorted(&mut self, list: &Expression) -> Option<(Expression, Expression)> {
        let lifted = |streams: &Streams, expression: &Expression, known: KnownLocal| {
            let ExpressionKind::Apply { function, arguments } = &expression.kind else {
                return None;
            };
            let ExpressionKind::Function(id) = function.kind else { return None };
            let spelling =
                streams.monotypes.function_spellings.get(&streams.functions[id.0 as usize].name);
            let named = matches!(spelling, Some(FunctionSpelling::Lifted { local, .. })
                if known_local(local) == Some(known));
            match arguments.as_slice() {
                [argument] if named => Some((id, argument.clone())),
                _ => None,
            }
        };
        let (_, sequenced) = lifted(self, list, KnownLocal::SortMerge)?;
        let (sequences, unsorted) = lifted(self, &sequenced, KnownLocal::SortRuns)?;
        let body = self.functions[sequences.0 as usize].body.clone();
        let ExpressionKind::Case { alternatives, .. } = &body.kind else { return None };
        let (first, second, comparison) = alternatives.iter().find_map(compared_pair)?;
        let element_type = first.monotype;
        let x = self.fresh("x", element_type);
        let y = self.fresh("y", element_type);
        let mut compared = match comparison {
            Compared::Ordering(comparison) => comparison,
            Compared::Greater(left, right) => self.three_way(&left, &right)?,
        };
        self.freshen(&mut compared);
        let substitutions =
            FxHashMap::from_iter([(first.id, x.expression()), (second.id, y.expression())]);
        substitute_all(&mut compared, &substitutions);
        let lambda = self.lambda(vec![x, y], compared);
        Some((lambda, unsorted))
    }

    fn three_way(&mut self, left: &Expression, right: &Expression) -> Option<Expression> {
        let primitive = matches!(
            self.monotypes.get(left.monotype),
            Monotype::Int | Monotype::Char | Monotype::String
        );
        let ordering = self.ordering.clone().filter(|_| primitive)?;
        let monotype = self.monotypes.intern(Monotype::Data(ordering.clone()));
        let boolean = self.monotypes.intern(Monotype::Boolean);
        let constant = |constructor| {
            let kind = ExpressionKind::Construct {
                data: ordering.clone(),
                constructor,
                arguments: vec![],
            };
            Expression::new(kind, monotype)
        };
        let test = |comparison| {
            let foreign = Foreign::Operator(Operator::Compare(comparison)).interned();
            let arguments = vec![left.clone(), right.clone()];
            Expression::new(ExpressionKind::Foreign { foreign, arguments }, boolean)
        };
        let same = ExpressionKind::If {
            condition: Box::new(test(Comparison::Equal)),
            then: Box::new(constant(2)),
            otherwise: Box::new(constant(1)),
        };
        let kind = ExpressionKind::If {
            condition: Box::new(test(Comparison::LessThan)),
            then: Box::new(constant(0)),
            otherwise: Box::new(Expression::new(same, monotype)),
        };
        Some(Expression::new(kind, monotype))
    }

    fn sorted_list(&mut self, list: &Expression) -> Option<Expression> {
        if !self.is_list(list.monotype) {
            return None;
        }
        let Monotype::Data(data) = self.monotypes.get(list.monotype).clone() else { return None };
        let (comparison, unsorted) = self.sorted(list)?;
        let (element, _) = self.monotypes.function_parts(comparison.monotype)?;
        let array = self.monotypes.intern(Monotype::Array(element));
        let declared = self.functions.len();
        let elements = match self.array_of(&unsorted, array) {
            Some(elements) => elements,
            None => {
                self.functions.truncate(declared);
                let foreign = foreign::ARRAY_FROM_LIST.interned();
                let arguments = vec![unsorted];
                Expression::new(ExpressionKind::Foreign { foreign, arguments }, array)
            }
        };
        let sorted = self.sort_by(comparison, elements);
        let head = self.fresh("x", element);
        let tail = self.fresh("rest", list.monotype);
        let arguments = vec![head.expression(), tail.expression()];
        let cons = ExpressionKind::Construct { data: data.clone(), constructor: 1, arguments };
        let cons = Expression::new(cons, list.monotype);
        let step = self.lambda(vec![head, tail], cons);
        let nil = ExpressionKind::Construct { data, constructor: 0, arguments: vec![] };
        let nil = Expression::new(nil, list.monotype);
        let foreign = foreign::array_fold_right();
        let arguments = vec![step, nil, sorted];
        Some(Expression::new(ExpressionKind::Foreign { foreign, arguments }, list.monotype))
    }

    /// The values a chunked map's captures are passed, each bound once, and the list it maps.
    fn chunked_arguments<'a>(
        &mut self,
        captures: &[Local],
        arguments: &'a [Expression],
        hoisted: &mut Vec<Binding>,
    ) -> Option<(FxHashMap<LocalId, Expression>, &'a Expression)> {
        let (passed, [chunks, list]) = arguments.split_at_checked(captures.len())? else {
            return None;
        };
        if !matches!(chunks.kind, ExpressionKind::Construct { constructor: 0, .. }) {
            return None;
        }
        let mut substitutions = FxHashMap::default();
        for (capture, argument) in captures.iter().zip(passed) {
            let value = match argument.kind {
                ExpressionKind::Local(_) | ExpressionKind::Literal(_) => argument.clone(),
                _ => {
                    let local = self.fresh("passed", argument.monotype);
                    hoisted.push(Binding { local: local.clone(), value: argument.clone() });
                    local.expression()
                }
            };
            substitutions.insert(capture.id, value);
        }
        Some((substitutions, list))
    }

    /// A `List.map`, `List.filter` or `List.zipWith` that no consumer streams, built front to back
    /// ([`super::forward_lists`]) rather than back to front and turned round.
    fn forward_list(&mut self, expression: &Expression) -> Option<Expression> {
        if !self.is_list(expression.monotype) {
            return None;
        }
        let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
        let ExpressionKind::Function(id) = function.kind else { return None };
        let mut hoisted = vec![];
        let (foreign, arguments) = match self.shape(id).clone() {
            Shape::ChunkedMap { captures, element, mapped } => {
                let (passed, list) = self.chunked_arguments(&captures, arguments, &mut hoisted)?;
                let input = self.fresh(&element.name, element.monotype);
                let mut mapped = *mapped;
                self.freshen(&mut mapped);
                let mut substitutions = passed;
                substitutions.insert(element.id, input.expression());
                substitute_all(&mut mapped, &substitutions);
                let mapper = self.lambda(vec![input], mapped);
                (&Foreign::ListMap, vec![mapper, list.clone()])
            }
            Shape::Walker(walker) => {
                let test = self.kept_test(&walker, arguments, &mut hoisted)?;
                (&Foreign::ListFilter, vec![test, arguments[walker.list].clone()])
            }
            _ => {
                let (zipper, left, right) = self.zipped(id, arguments, &mut hoisted)?;
                (&Foreign::ListZipWith, vec![zipper, left, right])
            }
        };
        let kind = ExpressionKind::Foreign { foreign, arguments };
        Some(let_bindings(hoisted, Expression::new(kind, expression.monotype)))
    }

    /// `List.filter`'s walk from `Nil`, which conses the elements it keeps onto its state and
    /// answers the state reversed: the test, a function of the element, that keeps one.
    fn kept_test(
        &mut self,
        walker: &Walker,
        arguments: &[Expression],
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let head = walker.head.clone()?;
        let state = walker.parameters[walker.state].clone();
        if walker.transforms != Some(Order::Kept)
            || arguments.len() != walker.parameters.len()
            || !matches!(
                arguments[walker.state].kind,
                ExpressionKind::Construct { constructor: 0, .. }
            )
        {
            return None;
        }
        let boolean = self.monotypes.intern(Monotype::Boolean);
        let mut test = guarded_expression(walker.step.clone(), boolean);
        let mut failed = false;
        map_leaves(&mut test, boolean, &mut |leaf| {
            let ExpressionKind::Apply { arguments, .. } = &leaf.kind else {
                failed = true;
                return leaf.clone();
            };
            let kept = match &arguments[walker.state].kind {
                ExpressionKind::Local(local) if *local == state.id => false,
                ExpressionKind::Construct { constructor: 1, arguments: cell, .. }
                    if matches!(cell.as_slice(), [element, rest]
                        if matches!(element.kind, ExpressionKind::Local(local) if local == head.id)
                            && matches!(rest.kind, ExpressionKind::Local(local) if local == state.id)) =>
                {
                    true
                }
                _ => {
                    failed = true;
                    false
                }
            };
            Expression::new(ExpressionKind::Literal(Literal::Boolean(kept)), boolean)
        });
        if failed || mentions_local(&test, state.id) {
            return None;
        }
        self.freshen(&mut test);
        let element = self.fresh(&head.name, head.monotype);
        let mut substitutions = self.passed(walker, arguments, hoisted);
        substitutions.insert(head.id, element.expression());
        substitute_all(&mut test, &substitutions);
        Some(self.lambda(vec![element], test))
    }

    /// `List.zipWith`'s walk of both lists from `Nil`, which conses `f a b` onto its accumulator
    /// and answers it reversed: `f` as a function of both elements, and the lists.
    fn zipped(
        &mut self,
        id: FunctionId,
        arguments: &[Expression],
        hoisted: &mut Vec<Binding>,
    ) -> Option<(Expression, Expression, Expression)> {
        let [reversed] = arguments else { return None };
        if !self.reverses(id) {
            return None;
        }
        let ExpressionKind::Apply { function, arguments } = &reversed.kind else { return None };
        let ExpressionKind::Function(walk) = function.kind else { return None };
        let function = &self.functions[walk.0 as usize];
        let captured = function.parameters.len().checked_sub(3)?;
        let (captures, [left, right, accumulator]) = function.parameters.split_at(captured) else {
            return None;
        };
        let local = |expression: &Expression, local: &Local| matches!(expression.kind, ExpressionKind::Local(id) if id == local.id);
        let from_nil = matches!(
            arguments.get(captured + 2).map(|argument| &argument.kind),
            Some(ExpressionKind::Construct { constructor: 0, .. })
        );
        if !from_nil
            || arguments.len() != function.parameters.len()
            || accumulator.monotype != function.result
            || !self.is_list(left.monotype)
            || !self.is_list(right.monotype)
        {
            return None;
        }
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return None;
        };
        if !matches!(scrutinees.as_slice(), [first, second] if local(first, left) && local(second, right))
        {
            return None;
        }
        let mut zipped = None;
        for alternative in alternatives {
            let [first, second] = alternative.patterns.as_slice() else { return None };
            let Guarded::Unconditional(body) = &alternative.body else { return None };
            let cells = (&first.kind, &second.kind);
            if let (
                PatternKind::Constructor { constructor: 1, arguments: first, .. },
                PatternKind::Constructor { constructor: 1, arguments: second, .. },
            ) = cells
                && zipped.is_none()
            {
                let ([head, rest], [other_head, other_rest]) =
                    (first.as_slice(), second.as_slice())
                else {
                    return None;
                };
                let (
                    PatternKind::Variable(head),
                    PatternKind::Variable(rest),
                    PatternKind::Variable(other_head),
                    PatternKind::Variable(other_rest),
                ) = (&head.kind, &rest.kind, &other_head.kind, &other_rest.kind)
                else {
                    return None;
                };
                let ExpressionKind::Apply { function: called, arguments: next } = &body.kind else {
                    return None;
                };
                let ExpressionKind::Construct { constructor: 1, arguments: cell, .. } =
                    &next.get(captured + 2)?.kind
                else {
                    return None;
                };
                let [value, tail] = cell.as_slice() else { return None };
                let walks_on = matches!(called.kind, ExpressionKind::Function(callee) if callee == walk)
                    && next.len() == function.parameters.len()
                    && captures
                        .iter()
                        .zip(next.iter())
                        .all(|(capture, passed)| local(passed, capture))
                    && local(&next[captured], rest)
                    && local(&next[captured + 1], other_rest)
                    && local(tail, accumulator);
                let reads_only_heads = free_local_references(value).iter().all(|reference| {
                    matches!(reference.kind, ExpressionKind::Local(id)
                        if id == head.id || id == other_head.id || captures.iter().any(|capture| capture.id == id))
                });
                if !walks_on || !reads_only_heads {
                    return None;
                }
                zipped = Some((head.clone(), other_head.clone(), value.clone()));
                continue;
            }
            let either_nil = [first, second].iter().any(|pattern| {
                matches!(pattern.kind, PatternKind::Constructor { constructor: 0, .. })
            });
            if !local(body, accumulator) || (zipped.is_none() && !either_nil) {
                return None;
            }
        }
        let (head, other_head, mut value) = zipped?;
        let captures = captures.to_vec();
        let lists = (arguments[captured].clone(), arguments[captured + 1].clone());
        let passed: Vec<Expression> = arguments[..captured].to_vec();
        self.freshen(&mut value);
        let first = self.fresh(&head.name, head.monotype);
        let second = self.fresh(&other_head.name, other_head.monotype);
        let mut substitutions = FxHashMap::default();
        substitutions.insert(head.id, first.expression());
        substitutions.insert(other_head.id, second.expression());
        for (capture, argument) in captures.iter().zip(passed) {
            let value = match argument.kind {
                ExpressionKind::Local(_) | ExpressionKind::Literal(_) => argument,
                _ => {
                    let local = self.fresh("passed", argument.monotype);
                    hoisted.push(Binding { local: local.clone(), value: argument });
                    local.expression()
                }
            };
            substitutions.insert(capture.id, value);
        }
        substitute_all(&mut value, &substitutions);
        let zipper = self.lambda(vec![first, second], value);
        Some((zipper, lists.0, lists.1))
    }

    /// `Array.sortBy comparison elements`, its orderings read as `-1`, `0` and `1`.
    fn sort_by(&mut self, comparison: Expression, elements: Expression) -> Expression {
        let ordering = self.monotypes.result_after(comparison.monotype, 2);
        let int = self.monotypes.intern(Monotype::Int);
        let Monotype::Data(data) = self.monotypes.get(ordering).clone() else {
            unreachable!("invariant violated: a comparison that answers no Ordering")
        };
        let value = self.fresh("ordering", ordering);
        // `data Ordering = LT | GT | EQ`.
        let alternatives = [(1, 1), (2, 0), (0, -1)]
            .into_iter()
            .map(|(constructor, answer)| {
                let kind =
                    PatternKind::Constructor { data: data.clone(), constructor, arguments: vec![] };
                let pattern = crate::monomorphic::Pattern { kind, monotype: ordering };
                let answer = Expression::new(ExpressionKind::Literal(Literal::Int(answer)), int);
                Alternative {
                    patterns: vec![pattern],
                    body: Guarded::Unconditional(answer),
                    position: None,
                }
            })
            .collect();
        let scrutinees = vec![value.expression()];
        let case = Expression::new(ExpressionKind::Case { scrutinees, alternatives }, int);
        let to_int = self.lambda(vec![value], case);
        let monotype = elements.monotype;
        let foreign = foreign::ARRAY_SORT_BY.interned();
        let arguments = vec![comparison, to_int, elements];
        Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
    }

    /// A walker called on a list a producer builds: its answer at `Nil` to the fold of its step
    /// over the list.
    fn walked(
        &mut self,
        walker: &Walker,
        arguments: &[Expression],
        monotype: MonotypeId,
    ) -> Option<Expression> {
        if arguments.len() != walker.parameters.len() {
            return None;
        }
        let mut hoisted = vec![];
        let passed = self.passed(walker, arguments, &mut hoisted);
        let step = self.walker_step(walker, &passed, None)?;
        let seed = arguments[walker.state].clone();
        let folded =
            self.fold(&arguments[walker.list], Direction::Left, seed, &step, &mut hoisted)?;
        let answer = self.walker_nil(walker, &passed, folded, monotype);
        Some(let_bindings(hoisted, answer))
    }

    /// The walker's arguments other than its list and state, bound once where they are passed.
    fn passed(
        &mut self,
        walker: &Walker,
        arguments: &[Expression],
        hoisted: &mut Vec<Binding>,
    ) -> FxHashMap<LocalId, Expression> {
        let mut passed = FxHashMap::default();
        for (position, argument) in arguments.iter().enumerate() {
            if position == walker.list || position == walker.state {
                continue;
            }
            let value = match argument.kind {
                ExpressionKind::Local(_) | ExpressionKind::Literal(_) => argument.clone(),
                _ => {
                    let local = self.fresh("passed", argument.monotype);
                    hoisted.push(Binding { local: local.clone(), value: argument.clone() });
                    local.expression()
                }
            };
            passed.insert(walker.parameters[position].id, value);
        }
        passed
    }

    /// The walker's step. A transformer's step hands each element it conses on to `then`.
    fn walker_step(
        &mut self,
        walker: &Walker,
        passed: &FxHashMap<LocalId, Expression>,
        then: Option<&Step>,
    ) -> Option<Step> {
        let parameter = walker.parameters[walker.state].clone();
        let state_type = then.map_or(parameter.monotype, |then| then.state.monotype);
        let state = self.fresh("state", state_type);
        // A walker that ignores its elements never reads the element's type.
        let element_type = match &walker.head {
            Some(head) => head.monotype,
            None => walker.parameters[walker.list].monotype,
        };
        let element = self.fresh("element", element_type);
        let mut body = guarded_expression(walker.step.clone(), parameter.monotype);
        let mut failed = false;
        map_leaves(&mut body, state_type, &mut |leaf| {
            let ExpressionKind::Apply { arguments, .. } = &leaf.kind else {
                failed = true;
                return leaf.clone();
            };
            let next = arguments[walker.state].clone();
            match then {
                None => next,
                Some(then) => match &next.kind {
                    ExpressionKind::Local(local) if *local == parameter.id => state.expression(),
                    ExpressionKind::Construct { constructor: 1, arguments: cell, .. } => {
                        self.apply(then, state.expression(), cell[0].clone())
                    }
                    _ => {
                        failed = true;
                        leaf.clone()
                    }
                },
            }
        });
        if failed {
            return None;
        }
        let mut substitutions = passed.clone();
        if let Some(head) = &walker.head {
            substitutions.insert(head.id, element.expression());
        }
        substitutions.insert(parameter.id, state.expression());
        substitute_all(&mut body, &substitutions);
        Some(Step { state, element, next: body })
    }

    /// The walker's answer at `Nil` to the folded state.
    fn walker_nil(
        &mut self,
        walker: &Walker,
        passed: &FxHashMap<LocalId, Expression>,
        folded: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let mut nil = walker.nil.clone();
        self.freshen(&mut nil);
        substitute_all(&mut nil, passed);
        let state = &walker.parameters[walker.state];
        let local = self.fresh(&state.name, state.monotype);
        substitute_all(&mut nil, &FxHashMap::from_iter([(state.id, local.expression())]));
        let mut answer = let_bindings(vec![Binding { local, value: folded }], nil);
        answer.monotype = monotype;
        answer
    }

    // ---------------------------------------------------------------------------------------
    // Producers

    /// The fold of `step` over the elements of `list`, from `seed`, or `None` when the list is
    /// not built by a producer this knows.
    fn fold(
        &mut self,
        list: &Expression,
        direction: Direction,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let state_type = step.state.monotype;
        match &list.kind {
            ExpressionKind::Construct { constructor: 0, .. } if self.is_list(list.monotype) => {
                Some(seed)
            }
            ExpressionKind::Construct { constructor: 1, arguments, .. }
                if self.is_list(list.monotype) =>
            {
                let [head, tail] = arguments.as_slice() else { return None };
                match direction {
                    Direction::Left => {
                        let next = self.apply(step, seed, head.clone());
                        self.fold(tail, direction, next, step, hoisted)
                    }
                    Direction::Right => {
                        let rest = self.fold(tail, direction, seed, step, hoisted)?;
                        Some(self.apply(step, rest, head.clone()))
                    }
                }
            }
            ExpressionKind::Let { bindings, body } => {
                let body = self.fold(body, direction, seed, step, hoisted)?;
                let kind = ExpressionKind::Let { bindings: bindings.clone(), body: Box::new(body) };
                Some(Expression::new(kind, state_type))
            }
            ExpressionKind::If { .. } | ExpressionKind::Case { .. } => {
                let (seed_binding, seed) = self.bound(seed);
                let mut branches = list.clone();
                let mut failed = false;
                map_leaves(&mut branches, state_type, &mut |leaf| match self.fold(
                    &leaf.clone(),
                    direction,
                    seed.clone(),
                    step,
                    hoisted,
                ) {
                    Some(folded) => folded,
                    None => {
                        failed = true;
                        leaf.clone()
                    }
                });
                if failed {
                    return None;
                }
                Some(let_bindings(seed_binding, branches))
            }
            ExpressionKind::Apply { function, arguments } => {
                let ExpressionKind::Function(id) = function.kind else { return None };
                self.fold_call(id, arguments, direction, seed, step, hoisted)
            }
            ExpressionKind::Foreign { foreign: Foreign::HashMap(operation), arguments } => {
                let HashMapOperation::FoldedRight { keyed } = *operation else { return None };
                self.fold_map(keyed, arguments, direction, seed, step, hoisted)
            }
            ExpressionKind::Foreign { foreign, arguments }
                if foreign.calls(foreign::ARRAY_FOLD_RIGHT) =>
            {
                self.fold_array(arguments, direction, seed, step, hoisted)
            }
            _ if direction == Direction::Right && self.snocs_from_empty(&seed, step) => {
                Some(self.turned_round(list.clone(), step.state.monotype))
            }
            _ => None,
        }
    }

    /// Whether the fold only snocs each element onto an empty array, as `Array.fromFoldable`'s
    /// does.
    fn snocs_from_empty(&self, seed: &Expression, step: &Step) -> bool {
        let empty = matches!(&seed.kind, ExpressionKind::Array(elements) if elements.is_empty());
        let local = |expression: &Expression, local: &Local| matches!(expression.kind, ExpressionKind::Local(id) if id == local.id);
        let snocs = matches!(&step.next.kind,
            ExpressionKind::Foreign { foreign: Foreign::Snoc, arguments }
                if local(&arguments[0], &step.state) && local(&arguments[1], &step.element));
        self.appending && empty && snocs
    }

    /// The array of a list nothing here produces, read from its last element: its elements in
    /// one walk from the first, turned round in place, rather than the reversed list's cells.
    fn turned_round(&mut self, list: Expression, array: MonotypeId) -> Expression {
        let foreign = foreign::ARRAY_FROM_LIST.interned();
        let kind = ExpressionKind::Foreign { foreign, arguments: vec![list] };
        let elements = Expression::new(kind, array);
        let kind =
            ExpressionKind::Foreign { foreign: &Foreign::TurnRound, arguments: vec![elements] };
        Expression::new(kind, array)
    }

    fn fold_call(
        &mut self,
        id: FunctionId,
        arguments: &[Expression],
        direction: Direction,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        match self.shape(id).clone() {
            Shape::Builder { tail, deepens } => {
                if arguments.len() != self.functions[id.0 as usize].parameters.len() {
                    return None;
                }
                if direction == Direction::Left && deepens {
                    return None;
                }
                // The tail is folded first in either direction only once the builder's own
                // elements are known to be folded, so that nothing is derived in vain.
                let (derived, extras) = self.derive(id, tail, direction, step)?;
                let mut arguments = arguments.to_vec();
                let mut room = vec![];
                let seed = match direction {
                    Direction::Left => self.with_room(id, tail, &mut arguments, seed, &mut room),
                    Direction::Right => seed,
                };
                let mut passed: Vec<Expression> = arguments
                    .iter()
                    .enumerate()
                    .filter(|&(position, _)| position != tail)
                    .map(|(_, argument)| argument.clone())
                    .collect();
                let derived_type = self.function_type_of(derived);
                match direction {
                    Direction::Left => {
                        passed.push(seed);
                        passed.extend(extras);
                        let inner = call(derived, derived_type, passed, step.state.monotype);
                        let folded =
                            self.fold(&arguments[tail], direction, inner, step, hoisted)?;
                        Some(let_bindings(room, folded))
                    }
                    Direction::Right => {
                        let rest = self.fold(&arguments[tail], direction, seed, step, hoisted)?;
                        passed.insert(tail, rest);
                        passed.extend(extras);
                        Some(call(derived, derived_type, passed, step.state.monotype))
                    }
                }
            }
            Shape::Walker(walker) if walker.transforms.is_some() => {
                let mark = hoisted.len();
                let transformed =
                    self.transformed(&walker, arguments, direction, seed.clone(), step, hoisted);
                if transformed.is_some() {
                    return transformed;
                }
                hoisted.truncate(mark);
                self.accumulated(id, arguments, direction, seed, step)
            }
            Shape::ChunkedMap { captures, element, mapped } => {
                let (passed, list) = self.chunked_arguments(&captures, arguments, hoisted)?;
                let state = self.fresh("state", step.state.monotype);
                let input = self.fresh(&element.name, element.monotype);
                let mut mapped = *mapped;
                self.freshen(&mut mapped);
                let mut substitutions = passed;
                substitutions.insert(element.id, input.expression());
                substitute_all(&mut mapped, &substitutions);
                let next = self.apply(step, state.expression(), mapped);
                let inner = Step { state, element: input, next };
                self.fold(list, direction, seed, &inner, hoisted)
            }
            Shape::Inlined if self.inlining < DEEPEST_INLINING => {
                let inlined = self.inlined(id, arguments)?;
                self.inlining += 1;
                let folded = self.fold(&inlined, direction, seed, step, hoisted);
                self.inlining -= 1;
                folded
            }
            _ => self.accumulated(id, arguments, direction, seed, step),
        }
    }

    fn with_room(
        &mut self,
        id: FunctionId,
        tail: usize,
        arguments: &mut [Expression],
        seed: Expression,
        room: &mut Vec<Binding>,
    ) -> Expression {
        let empty = matches!(&seed.kind, ExpressionKind::Array(elements) if elements.is_empty());
        if !self.appending || !empty {
            return seed;
        }
        let Some((position, node)) = self.tree_walk(id, tail) else { return seed };
        let tree = match arguments[position].kind {
            ExpressionKind::Local(_) => arguments[position].clone(),
            _ => {
                let local = self.fresh("tree", arguments[position].monotype);
                let value = std::mem::replace(&mut arguments[position], local.expression());
                room.push(Binding { local: local.clone(), value });
                local.expression()
            }
        };
        let size = self.tree_size(tree, &node);
        let foreign = &Foreign::ArrayWithRoom;
        Expression::new(ExpressionKind::Foreign { foreign, arguments: vec![size] }, seed.monotype)
    }

    fn tree_walk(&self, id: FunctionId, tail: usize) -> Option<(usize, Pattern)> {
        let function = &self.functions[id.0 as usize];
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return None;
        };
        let [scrutinee] = scrutinees.as_slice() else { return None };
        let ExpressionKind::Local(walked) = scrutinee.kind else { return None };
        let position = function.parameters.iter().position(|parameter| parameter.id == walked)?;
        if position == tail || !self.trees.contains(&scrutinee.monotype) {
            return None;
        }
        let mut node = None;
        for alternative in alternatives {
            let ([pattern], Guarded::Unconditional(body)) =
                (alternative.patterns.as_slice(), &alternative.body)
            else {
                return None;
            };
            let subtrees: Vec<LocalId> = match &pattern.kind {
                PatternKind::Constructor { data, constructor, arguments }
                    if self.is_tree_node(data, *constructor, arguments) =>
                {
                    node = Some(pattern.clone());
                    arguments
                        .iter()
                        .filter_map(|argument| match &argument.kind {
                            PatternKind::Variable(local)
                                if local.monotype == scrutinee.monotype =>
                            {
                                Some(local.id)
                            }
                            _ => None,
                        })
                        .collect()
                }
                PatternKind::Constructor { arguments, .. } if arguments.is_empty() => vec![],
                PatternKind::Wildcard => vec![],
                _ => return None,
            };
            if self.conses(body) > 1 || !walks_each_once(body, id, position, &subtrees) {
                return None;
            }
        }
        node.map(|node| (position, node))
    }

    fn is_tree_node(&self, data: &DataType, constructor: usize, fields: &[Pattern]) -> bool {
        let named = self.monotypes.constructor_name(data, constructor);
        let int = |field: &Pattern| matches!(self.monotypes.get(field.monotype), Monotype::Int);
        fields.len() == TREE_NODE_FIELDS
            && named.is_some_and(|name| name == TREE_NODE)
            && int(&fields[TREE_SIZE_FIELD])
    }

    fn conses(&self, expression: &Expression) -> usize {
        let mut count = 0;
        visit(expression, &mut |node| {
            let consed = matches!(node.kind, ExpressionKind::Construct { constructor: 1, .. });
            count += usize::from(consed && self.is_list(node.monotype));
        });
        count
    }

    fn tree_size(&mut self, tree: Expression, node: &Pattern) -> Expression {
        let PatternKind::Constructor { data, constructor, arguments } = &node.kind else {
            unreachable!("invariant violated: a tree's node is a constructor pattern")
        };
        let size_type = arguments[TREE_SIZE_FIELD].monotype;
        let size = self.fresh("size", size_type);
        let fields = arguments.iter().enumerate().map(|(index, argument)| {
            let kind = match index == TREE_SIZE_FIELD {
                true => PatternKind::Variable(size.clone()),
                false => PatternKind::Wildcard,
            };
            Pattern { kind, monotype: argument.monotype }
        });
        let kind = PatternKind::Constructor {
            data: data.clone(),
            constructor: *constructor,
            arguments: fields.collect(),
        };
        let sized = Pattern { kind, monotype: node.monotype };
        let leaf = Pattern { kind: PatternKind::Wildcard, monotype: node.monotype };
        let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), size_type);
        let alternatives = vec![
            Alternative {
                patterns: vec![sized],
                body: Guarded::Unconditional(size.expression()),
                position: None,
            },
            Alternative {
                patterns: vec![leaf],
                body: Guarded::Unconditional(zero),
                position: None,
            },
        ];
        let kind = ExpressionKind::Case { scrutinees: vec![tree], alternatives };
        Expression::new(kind, size_type)
    }

    /// A transformer's step run inside `step`, over the list the transformer walks.
    fn transformed(
        &mut self,
        walker: &Walker,
        arguments: &[Expression],
        direction: Direction,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let order = walker.transforms?;
        if arguments.len() != walker.parameters.len()
            || !matches!(
                arguments[walker.state].kind,
                ExpressionKind::Construct { constructor: 0, .. }
            )
        {
            return None;
        }
        let passed = self.passed(walker, arguments, hoisted);
        let inner = self.walker_step(walker, &passed, Some(step))?;
        let direction = match order {
            Order::Kept => direction,
            Order::Reversed => direction.flipped(),
        };
        self.fold(&arguments[walker.list], direction, seed, &inner, hoisted)
    }

    /// A map's fold from the right whose step conses onto its accumulator, folded with `step`.
    fn fold_map(
        &mut self,
        keyed: bool,
        arguments: &[Expression],
        direction: Direction,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let [callback, built_on, table] = arguments else { return None };
        let ExpressionKind::Lambda { parameters, body } = &callback.kind else { return None };
        let body = &without_aliases(body);
        let accumulator = parameters.last()?;
        if !builds(body, accumulator.id, FunctionId(u32::MAX), None, 0) {
            return None;
        }
        let state_type = step.state.monotype;
        let state = self.fresh("accumulator", state_type);
        let entry: Vec<Local> = parameters[..parameters.len() - 1].to_vec();
        match direction {
            Direction::Left => {
                let folded =
                    self.derived_body(body, accumulator.id, &state, direction, step, None)?;
                let mut lambda_parameters = entry.clone();
                lambda_parameters.insert(usize::from(keyed), state.clone());
                let lambda = self.lambda(lambda_parameters, folded);
                let walked = hash_map(
                    HashMapOperation::FoldedLeft { keyed },
                    vec![lambda, seed, table.clone()],
                    state_type,
                );
                self.fold(built_on, direction, walked, step, hoisted)
            }
            Direction::Right => {
                let rest = self.fold(built_on, direction, seed, step, hoisted)?;
                let folded =
                    self.derived_body(body, accumulator.id, &state, direction, step, None)?;
                let mut lambda_parameters = entry;
                lambda_parameters.push(state);
                let lambda = self.lambda(lambda_parameters, folded);
                Some(hash_map(
                    HashMapOperation::FoldedRight { keyed },
                    vec![lambda, rest, table.clone()],
                    state_type,
                ))
            }
        }
    }

    /// An array's fold from the right whose step conses onto its accumulator, folded with `step`.
    fn fold_array(
        &mut self,
        arguments: &[Expression],
        direction: Direction,
        seed: Expression,
        step: &Step,
        hoisted: &mut Vec<Binding>,
    ) -> Option<Expression> {
        let [callback, built_on, array] = arguments else { return None };
        let ExpressionKind::Lambda { parameters, body } = &callback.kind else { return None };
        let body = &without_aliases(body);
        let [element, accumulator] = parameters.as_slice() else { return None };
        if !builds(body, accumulator.id, FunctionId(u32::MAX), None, 0) {
            return None;
        }
        let state_type = step.state.monotype;
        let state = self.fresh("accumulator", state_type);
        match direction {
            Direction::Left => {
                let folded =
                    self.derived_body(body, accumulator.id, &state, direction, step, None)?;
                let lambda = self.lambda(vec![state, element.clone()], folded);
                let foreign = foreign::array_fold();
                let walked = Expression::new(
                    ExpressionKind::Foreign {
                        foreign,
                        arguments: vec![lambda, seed, array.clone()],
                    },
                    state_type,
                );
                self.fold(built_on, direction, walked, step, hoisted)
            }
            Direction::Right => {
                let rest = self.fold(built_on, direction, seed, step, hoisted)?;
                let folded =
                    self.derived_body(body, accumulator.id, &state, direction, step, None)?;
                let lambda = self.lambda(vec![element.clone(), state], folded);
                let foreign = foreign::array_fold_right();
                Some(Expression::new(
                    ExpressionKind::Foreign {
                        foreign,
                        arguments: vec![lambda, rest, array.clone()],
                    },
                    state_type,
                ))
            }
        }
    }

    fn lambda(&mut self, parameters: Vec<Local>, body: Expression) -> Expression {
        let types: Vec<MonotypeId> =
            parameters.iter().map(|parameter| parameter.monotype).collect();
        let monotype = self.function_type(&types, body.monotype);
        Expression::new(ExpressionKind::Lambda { parameters, body: Box::new(body) }, monotype)
    }

    /// The step with the locals it reads from where it was written turned into parameters of a
    /// function of its own: the step, those parameters, and what to pass them.
    fn localized(&mut self, step: &Step) -> (Step, Vec<Local>, Vec<Expression>) {
        let mut free: Vec<Expression> = free_local_references(&step.next)
            .into_iter()
            .filter(|reference| {
                !matches!(reference.kind, ExpressionKind::Local(local)
                    if local == step.state.id || local == step.element.id)
            })
            .collect();
        free.sort_by_key(|reference| match reference.kind {
            ExpressionKind::Local(local) => local.0,
            _ => 0,
        });
        let mut extras = vec![];
        let mut localized = step.clone();
        let mut renaming = FxHashMap::default();
        for reference in &free {
            let ExpressionKind::Local(local) = reference.kind else { continue };
            let parameter = self.fresh("captured", reference.monotype);
            renaming.insert(local, parameter.expression());
            extras.push(parameter);
        }
        substitute_all(&mut localized.next, &renaming);
        (localized, extras, free)
    }

    /// A copy of the function's body and parameters, every local of it fresh.
    fn copied(&mut self, id: FunctionId) -> (Vec<Local>, Expression) {
        let function = self.functions[id.0 as usize].clone();
        let mut body = without_aliases(&function.body);
        let mut parameters = vec![];
        let mut renaming = FxHashMap::default();
        for parameter in &function.parameters {
            let fresh = self.fresh(&parameter.name, parameter.monotype);
            renaming.insert(parameter.id, fresh.expression());
            parameters.push(fresh);
        }
        self.freshen(&mut body);
        substitute_all(&mut body, &renaming);
        (parameters, body)
    }

    /// Adds a function, to be given its body once it is known.
    fn declare(
        &mut self,
        of: FunctionId,
        name: String,
        parameters: Vec<Local>,
        result: MonotypeId,
    ) -> FunctionId {
        let original = &self.functions[of.0 as usize];
        let (origin, position) = (original.origin, original.position);
        let id = FunctionId(self.functions.len() as u32);
        self.functions.push(Function {
            name: SmolStr::new(&name),
            origin,
            parameters,
            result,
            body: Expression::new(ExpressionKind::Unit, result),
            position,
            on_first_use: false,
        });
        self.shapes.insert(id, Shape::Opaque);
        id
    }

    /// Takes back the last function declared, whose body could not be written.
    fn undeclare(&mut self, id: FunctionId) {
        debug_assert_eq!(id.0 as usize + 1, self.functions.len());
        self.functions.pop();
        self.shapes.remove(&id);
    }

    /// The accumulator `id` as a fold of `step` over what it conses, in the order it hands it on:
    /// its parameters but the accumulator, then the state, then the locals the step reads.
    fn accumulated(
        &mut self,
        id: FunctionId,
        arguments: &[Expression],
        direction: Direction,
        seed: Expression,
        step: &Step,
    ) -> Option<Expression> {
        let accumulator = *self.accumulators.get(&id)?;
        let hands_on = match accumulator.order {
            Order::Kept => Direction::Left,
            Order::Reversed => Direction::Right,
        };
        if direction != hands_on
            || arguments.len() != self.functions[id.0 as usize].parameters.len()
            || !matches!(
                arguments[accumulator.position].kind,
                ExpressionKind::Construct { constructor: 0, .. }
            )
        {
            return None;
        }
        let (step, extras, free) = self.localized(step);
        let (parameters, mut body) = self.copied(id);
        let list = parameters[accumulator.position].id;
        let state = self.fresh("state", step.state.monotype);
        let mut derived_parameters = parameters.clone();
        derived_parameters.remove(accumulator.position);
        derived_parameters.push(state.clone());
        derived_parameters.extend(extras.iter().cloned());
        let types: Vec<MonotypeId> =
            derived_parameters.iter().map(|parameter| parameter.monotype).collect();
        let derived_type = self.function_type(&types, step.state.monotype);
        let name = format!("{}Folded", self.functions[id.0 as usize].name);
        let derived = self.declare(id, name, derived_parameters, step.state.monotype);
        let mut failed = false;
        map_leaves(&mut body, step.state.monotype, &mut |leaf| match &leaf.kind {
            ExpressionKind::Apply { function, arguments: passed } if matches!(function.kind, ExpressionKind::Function(callee) if callee == id) =>
            {
                let next = match consed_onto(&passed[accumulator.position], list) {
                    Some(None) => state.expression(),
                    Some(Some(element)) => self.apply(&step, state.expression(), element.clone()),
                    None => {
                        failed = true;
                        return leaf.clone();
                    }
                };
                let mut passed = passed.clone();
                passed.remove(accumulator.position);
                passed.push(next);
                passed.extend(extras.iter().map(Local::expression));
                call(derived, derived_type, passed, step.state.monotype)
            }
            ExpressionKind::Fail(_) => {
                let mut failure = leaf.clone();
                failure.monotype = step.state.monotype;
                failure
            }
            _ => state.expression(),
        });
        if failed {
            self.undeclare(derived);
            return None;
        }
        self.functions[derived.0 as usize].body = body;
        let mut passed: Vec<Expression> = arguments.to_vec();
        passed.remove(accumulator.position);
        passed.push(seed);
        passed.extend(free);
        Some(call(derived, derived_type, passed, step.state.monotype))
    }

    /// The builder `id` as a fold of `step`: its parameters but the tail, then the state
    /// (from the left) or with the state where the tail was (from the right), then the locals the
    /// step reads from where it was written.
    fn derive(
        &mut self,
        id: FunctionId,
        tail: usize,
        direction: Direction,
        step: &Step,
    ) -> Option<(FunctionId, Vec<Expression>)> {
        let (localized, extras, free) = self.localized(step);
        let (parameters, body) = self.copied(id);
        let tail_local = parameters[tail].clone();
        let state = self.fresh("state", step.state.monotype);
        let mut derived_parameters = parameters;
        match direction {
            Direction::Left => {
                derived_parameters.remove(tail);
                derived_parameters.push(state.clone());
            }
            Direction::Right => derived_parameters[tail] = state.clone(),
        }
        derived_parameters.extend(extras.iter().cloned());
        let types: Vec<MonotypeId> =
            derived_parameters.iter().map(|parameter| parameter.monotype).collect();
        let derived_type = self.function_type(&types, step.state.monotype);
        let name = match direction {
            Direction::Left => format!("{}Folded", self.functions[id.0 as usize].name),
            Direction::Right => format!("{}FoldedRight", self.functions[id.0 as usize].name),
        };
        let derived = self.declare(id, name, derived_parameters, step.state.monotype);
        let recursion = Recursion {
            builder: id,
            derived,
            derived_type,
            tail,
            extras: extras.iter().map(Local::expression).collect(),
        };
        let folded = self.derived_body(
            &body,
            tail_local.id,
            &state,
            direction,
            &localized,
            Some(&recursion),
        );
        let Some(folded) = folded else {
            self.undeclare(derived);
            return None;
        };
        self.functions[derived.0 as usize].body = folded;
        Some((derived, free))
    }

    /// A builder's body, or a fold's step that conses onto `tail`, as a fold of `step` that
    /// carries `state` where the body carried its tail.
    fn derived_body(
        &mut self,
        body: &Expression,
        tail: LocalId,
        state: &Local,
        direction: Direction,
        step: &Step,
        recursion: Option<&Recursion>,
    ) -> Option<Expression> {
        match direction {
            Direction::Left => self.left(body, tail, state.expression(), step, recursion),
            Direction::Right => self.right(body, tail, state, step, recursion),
        }
    }

    /// The fold from the left of what `built` conses in front of `tail`, from `seed`.
    fn left(
        &mut self,
        built: &Expression,
        tail: LocalId,
        seed: Expression,
        step: &Step,
        recursion: Option<&Recursion>,
    ) -> Option<Expression> {
        let state_type = step.state.monotype;
        match &built.kind {
            ExpressionKind::Local(local) if *local == tail => Some(seed),
            ExpressionKind::Construct { constructor: 1, arguments, .. } => {
                let [head, rest] = arguments.as_slice() else { return None };
                let next = self.apply(step, seed, head.clone());
                self.left(rest, tail, next, step, recursion)
            }
            ExpressionKind::Apply { function, arguments } => {
                let recursion = recursion?;
                if !matches!(function.kind, ExpressionKind::Function(id) if id == recursion.builder)
                {
                    return None;
                }
                let mut passed: Vec<Expression> = arguments
                    .iter()
                    .enumerate()
                    .filter(|&(position, _)| position != recursion.tail)
                    .map(|(_, argument)| argument.clone())
                    .collect();
                passed.push(seed);
                passed.extend(recursion.extras.iter().cloned());
                let inner = call(recursion.derived, recursion.derived_type, passed, state_type);
                self.left(&arguments[recursion.tail], tail, inner, step, Some(recursion))
            }
            ExpressionKind::Let { bindings, body } => {
                let body = self.left(body, tail, seed, step, recursion)?;
                let kind = ExpressionKind::Let { bindings: bindings.clone(), body: Box::new(body) };
                Some(Expression::new(kind, state_type))
            }
            ExpressionKind::If { .. } | ExpressionKind::Case { .. } => {
                let (seed_binding, seed) = self.bound(seed);
                let mut branches = built.clone();
                let mut failed = false;
                map_leaves(&mut branches, state_type, &mut |leaf| match self.left(
                    &leaf.clone(),
                    tail,
                    seed.clone(),
                    step,
                    recursion,
                ) {
                    Some(folded) => folded,
                    None => {
                        failed = true;
                        leaf.clone()
                    }
                });
                (!failed).then(|| let_bindings(seed_binding, branches))
            }
            _ => None,
        }
    }

    /// The fold from the right of what `built` conses in front of `tail`, from `state`.
    fn right(
        &mut self,
        built: &Expression,
        tail: LocalId,
        state: &Local,
        step: &Step,
        recursion: Option<&Recursion>,
    ) -> Option<Expression> {
        let state_type = step.state.monotype;
        match &built.kind {
            ExpressionKind::Local(local) if *local == tail => Some(state.expression()),
            ExpressionKind::Construct { constructor: 1, arguments, .. } => {
                let [head, rest] = arguments.as_slice() else { return None };
                let rest = self.right(rest, tail, state, step, recursion)?;
                Some(self.apply(step, rest, head.clone()))
            }
            ExpressionKind::Apply { function, arguments } => {
                let recursion = recursion?;
                if !matches!(function.kind, ExpressionKind::Function(id) if id == recursion.builder)
                {
                    return None;
                }
                let mut passed = arguments.clone();
                passed[recursion.tail] =
                    self.right(&arguments[recursion.tail], tail, state, step, Some(recursion))?;
                passed.extend(recursion.extras.iter().cloned());
                Some(call(recursion.derived, recursion.derived_type, passed, state_type))
            }
            ExpressionKind::Let { bindings, body } => {
                let body = self.right(body, tail, state, step, recursion)?;
                let kind = ExpressionKind::Let { bindings: bindings.clone(), body: Box::new(body) };
                Some(Expression::new(kind, state_type))
            }
            ExpressionKind::If { .. } | ExpressionKind::Case { .. } => {
                let mut branches = built.clone();
                let mut failed = false;
                map_leaves(&mut branches, state_type, &mut |leaf| match self.right(
                    &leaf.clone(),
                    tail,
                    state,
                    step,
                    recursion,
                ) {
                    Some(folded) => folded,
                    None => {
                        failed = true;
                        leaf.clone()
                    }
                });
                (!failed).then_some(branches)
            }
            _ => None,
        }
    }

    // ---------------------------------------------------------------------------------------
    // Expressions

    /// The step's next state from `state` and `element`, its own locals fresh.
    fn apply(&mut self, step: &Step, state: Expression, element: Expression) -> Expression {
        let mut next = step.next.clone();
        self.freshen(&mut next);
        let mut bindings = vec![];
        let mut substitutions = FxHashMap::default();
        for (local, value) in [(&step.state, state), (&step.element, element)] {
            // A value read once is read in its place, unless a lambda would read it every time it
            // is called. The state is the fold so far, which runs before the step does, so that
            // an effect the steps perform, unsafely, comes in the order of the elements.
            let once =
                count_mentions(&next, local.id) <= 1 && !mentioned_in_lambda(&next, local.id);
            let so_far = local.id == step.state.id;
            let trivial =
                matches!(value.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_));
            if trivial || (once && !so_far) {
                substitutions.insert(local.id, value);
            } else {
                let bound = self.fresh(&local.name, local.monotype);
                substitutions.insert(local.id, bound.expression());
                bindings.push(Binding { local: bound, value });
            }
        }
        substitute_all(&mut next, &substitutions);
        let_bindings(bindings, next)
    }

    /// The expression bound to a local, unless it is one or a literal already.
    fn bound(&mut self, expression: Expression) -> (Vec<Binding>, Expression) {
        if matches!(expression.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_)) {
            return (vec![], expression);
        }
        let local = self.fresh("folded", expression.monotype);
        let reference = local.expression();
        (vec![Binding { local, value: expression }], reference)
    }

    /// The body of a function, its parameters bound to the arguments, its locals fresh. An
    /// argument its parameter is read once by, outside any lambda, takes the parameter's place,
    /// so that a list handed through stays in sight.
    fn inlined(&mut self, id: FunctionId, arguments: &[Expression]) -> Option<Expression> {
        let function = &self.functions[id.0 as usize];
        let mut parameters = function.parameters.clone();
        let mut body = function.body.clone();
        self.freshen(&mut body);
        // A function written without its parameters answers a lambda of them.
        if parameters.is_empty()
            && let ExpressionKind::Lambda { parameters: lambda, body: inner } = body.kind
        {
            parameters = lambda;
            body = *inner;
        }
        if arguments.len() != parameters.len() {
            return None;
        }
        let mut bindings = vec![];
        let mut substitutions = FxHashMap::default();
        for (parameter, argument) in parameters.iter().zip(arguments) {
            let once = count_mentions(&body, parameter.id) <= 1
                && !mentioned_in_lambda(&body, parameter.id);
            if once
                || matches!(argument.kind, ExpressionKind::Local(_) | ExpressionKind::Literal(_))
            {
                substitutions.insert(parameter.id, argument.clone());
            } else {
                let local = self.fresh(&parameter.name, parameter.monotype);
                substitutions.insert(parameter.id, local.expression());
                bindings.push(Binding { local, value: argument.clone() });
            }
        }
        substitute_all(&mut body, &substitutions);
        Some(let_bindings(bindings, body))
    }

    /// Gives every local the expression binds a fresh id, so that a copy of it binds its own.
    fn freshen(&mut self, expression: &mut Expression) {
        let mut renaming = FxHashMap::default();
        let next_local = &mut self.next_local;
        for_each_binder_mut(expression, &mut |local| {
            let fresh = Local::fresh(next_local, local.name.clone(), local.monotype);
            renaming.insert(local.id, fresh.id);
            local.id = fresh.id;
        });
        rename_all(expression, &renaming);
    }

    fn function_type(&mut self, parameters: &[MonotypeId], result: MonotypeId) -> MonotypeId {
        parameters
            .iter()
            .rev()
            .fold(result, |result, &parameter| self.monotypes.function(parameter, result))
    }

    fn function_type_of(&mut self, id: FunctionId) -> MonotypeId {
        let function = &self.functions[id.0 as usize];
        let types: Vec<MonotypeId> =
            function.parameters.iter().map(|parameter| parameter.monotype).collect();
        let result = function.result;
        self.function_type(&types, result)
    }
}

/// A builder's calls of itself, which its fold calls the fold for.
struct Recursion {
    builder: FunctionId,
    derived: FunctionId,
    derived_type: MonotypeId,
    tail: usize,
    extras: Vec<Expression>,
}

/// Whether `built` answers `tail` with elements consed in front, by itself or through calls of
/// `builder` whose parameter `position` is again such an answer, and reads `tail` nowhere else.
fn builds(
    built: &Expression,
    tail: LocalId,
    builder: FunctionId,
    position: Option<usize>,
    parameters: usize,
) -> bool {
    let clear = |expression: &Expression| !mentions_local(expression, tail);
    match &built.kind {
        ExpressionKind::Local(local) => *local == tail,
        ExpressionKind::Construct { constructor: 1, arguments, .. } => {
            matches!(arguments.as_slice(), [head, rest]
                if clear(head) && builds(rest, tail, builder, position, parameters))
        }
        ExpressionKind::Apply { function, arguments } => {
            let Some(position) = position else { return false };
            matches!(function.kind, ExpressionKind::Function(id) if id == builder)
                && arguments.len() == parameters
                && arguments.iter().enumerate().all(|(index, argument)| match index == position {
                    true => builds(argument, tail, builder, Some(position), parameters),
                    false => clear(argument),
                })
        }
        ExpressionKind::Let { bindings, body } => {
            bindings.iter().all(|binding| clear(&binding.value))
                && builds(body, tail, builder, position, parameters)
        }
        ExpressionKind::If { condition, then, otherwise } => {
            clear(condition)
                && builds(then, tail, builder, position, parameters)
                && builds(otherwise, tail, builder, position, parameters)
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            scrutinees.iter().all(clear)
                && alternatives.iter().all(|alternative| match &alternative.body {
                    Guarded::Unconditional(body) => {
                        builds(body, tail, builder, position, parameters)
                    }
                    Guarded::Guards(branches) => branches.iter().all(|branch| {
                        branch.guards.iter().all(|guard| clear(guard.value()))
                            && builds(&branch.body, tail, builder, position, parameters)
                    }),
                })
        }
        _ => false,
    }
}

/// Counts the builder's calls of itself in tail position whose tail is more than the tail,
/// which a fold from the left calls out of tail position (`deepened`), and the calls inside
/// tails, which it calls in tail position (`kept`).
fn count_depth(
    built: &Expression,
    builder: FunctionId,
    position: usize,
    tail: LocalId,
    in_tail_position: bool,
    deepened: &mut usize,
    kept: &mut usize,
) {
    match &built.kind {
        ExpressionKind::Construct { constructor: 1, arguments, .. } => {
            count_depth(&arguments[1], builder, position, tail, false, deepened, kept);
        }
        ExpressionKind::Apply { function, arguments } if matches!(function.kind, ExpressionKind::Function(id) if id == builder) =>
        {
            let tail_argument = &arguments[position];
            let bare = matches!(tail_argument.kind, ExpressionKind::Local(local) if local == tail);
            match (in_tail_position, bare) {
                (true, false) => *deepened += 1,
                (false, _) => *kept += 1,
                (true, true) => {}
            }
            count_depth(tail_argument, builder, position, tail, false, deepened, kept);
        }
        ExpressionKind::Let { body, .. } => {
            count_depth(body, builder, position, tail, in_tail_position, deepened, kept);
        }
        ExpressionKind::If { then, otherwise, .. } => {
            count_depth(then, builder, position, tail, in_tail_position, deepened, kept);
            count_depth(otherwise, builder, position, tail, in_tail_position, deepened, kept);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                match &alternative.body {
                    Guarded::Unconditional(body) => {
                        count_depth(body, builder, position, tail, in_tail_position, deepened, kept)
                    }
                    Guarded::Guards(branches) => {
                        for branch in branches {
                            count_depth(
                                &branch.body,
                                builder,
                                position,
                                tail,
                                in_tail_position,
                                deepened,
                                kept,
                            );
                        }
                    }
                }
            }
        }
        _ => {}
    }
}

/// Whether the guarded body answers in every case, never falling through to an alternative
/// after it, and its guards are only tests.
fn exhaustive(guarded: &Guarded) -> bool {
    match guarded {
        Guarded::Unconditional(_) => true,
        Guarded::Guards(branches) => {
            branches.last().is_some_and(|branch| branch.guards.is_empty())
                && branches.iter().all(|branch| {
                    branch.guards.iter().all(|guard| matches!(guard, Guard::Boolean(_)))
                })
        }
    }
}

/// A guarded body as an expression of its own.
fn guarded_expression(guarded: Guarded, monotype: MonotypeId) -> Expression {
    match guarded {
        Guarded::Unconditional(body) => body,
        guarded @ Guarded::Guards(_) => {
            let alternative = Alternative { patterns: vec![], body: guarded, position: None };
            let kind = ExpressionKind::Case { scrutinees: vec![], alternatives: vec![alternative] };
            Expression::new(kind, monotype)
        }
    }
}

/// Every expression in tail position of the guarded body.
fn for_each_leaf<'e>(guarded: &'e Guarded, visit_leaf: &mut impl FnMut(&'e Expression)) {
    fn leaves<'e>(expression: &'e Expression, visit_leaf: &mut impl FnMut(&'e Expression)) {
        match &expression.kind {
            ExpressionKind::Let { body, .. } => leaves(body, visit_leaf),
            ExpressionKind::If { then, otherwise, .. } => {
                leaves(then, visit_leaf);
                leaves(otherwise, visit_leaf);
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    for_each_leaf(&alternative.body, visit_leaf);
                }
            }
            _ => visit_leaf(expression),
        }
    }
    match guarded {
        Guarded::Unconditional(body) => leaves(body, visit_leaf),
        Guarded::Guards(branches) => {
            branches.iter().for_each(|branch| leaves(&branch.body, visit_leaf))
        }
    }
}

/// Replaces every expression in tail position, retyping what holds them as `monotype`.
fn map_leaves(
    expression: &mut Expression,
    monotype: MonotypeId,
    replace: &mut impl FnMut(&Expression) -> Expression,
) {
    match &mut expression.kind {
        ExpressionKind::Let { body, .. } => map_leaves(body, monotype, replace),
        ExpressionKind::If { then, otherwise, .. } => {
            map_leaves(then, monotype, replace);
            map_leaves(otherwise, monotype, replace);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                match &mut alternative.body {
                    Guarded::Unconditional(body) => map_leaves(body, monotype, replace),
                    Guarded::Guards(branches) => {
                        for branch in branches {
                            map_leaves(&mut branch.body, monotype, replace);
                        }
                    }
                }
            }
        }
        _ => {
            *expression = replace(expression);
            return;
        }
    }
    expression.monotype = monotype;
}

/// The expression without the lets that only rename a local, each name read as the local.
fn without_aliases(expression: &Expression) -> Expression {
    let mut copy = expression.clone();
    drop_aliases(&mut copy);
    copy
}

fn drop_aliases(expression: &mut Expression) {
    if let ExpressionKind::Let { bindings, body } = &mut expression.kind {
        let mut aliases = FxHashMap::default();
        bindings.retain(|binding| match binding.value.kind {
            ExpressionKind::Local(_) => {
                aliases.insert(binding.local.id, binding.value.clone());
                false
            }
            _ => true,
        });
        if !aliases.is_empty() {
            // An alias of an alias reads the local the first one renames.
            let resolved: Vec<(LocalId, Expression)> = aliases
                .keys()
                .map(|&id| {
                    let mut value = aliases[&id].clone();
                    while let ExpressionKind::Local(next) = value.kind
                        && let Some(further) = aliases.get(&next)
                    {
                        value = further.clone();
                    }
                    (id, value)
                })
                .collect();
            let aliases: FxHashMap<LocalId, Expression> = resolved.into_iter().collect();
            for binding in bindings.iter_mut() {
                substitute_all(&mut binding.value, &aliases);
            }
            substitute_all(body, &aliases);
        }
        if bindings.is_empty() {
            let body = std::mem::replace(
                body.as_mut(),
                Expression::new(ExpressionKind::Unit, expression.monotype),
            );
            *expression = body;
            drop_aliases(expression);
            return;
        }
    }
    for_each_child_mut(expression, &mut drop_aliases);
}

fn let_bindings(bindings: Vec<Binding>, body: Expression) -> Expression {
    if bindings.is_empty() {
        return body;
    }
    let monotype = body.monotype;
    Expression::new(ExpressionKind::Let { bindings, body: Box::new(body) }, monotype)
}

fn call(
    id: FunctionId,
    function_type: MonotypeId,
    arguments: Vec<Expression>,
    result: MonotypeId,
) -> Expression {
    let function = Box::new(Expression::new(ExpressionKind::Function(id), function_type));
    Expression::new(ExpressionKind::Apply { function, arguments }, result)
}

fn hash_map(
    operation: HashMapOperation,
    arguments: Vec<Expression>,
    monotype: MonotypeId,
) -> Expression {
    let foreign = Foreign::HashMap(operation).interned();
    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
}

fn substitute_all(expression: &mut Expression, substitutions: &FxHashMap<LocalId, Expression>) {
    if substitutions.is_empty() {
        return;
    }
    if let ExpressionKind::Local(id) = expression.kind
        && let Some(value) = substitutions.get(&id)
    {
        let position = expression.position;
        *expression = value.clone().located(position);
        return;
    }
    for_each_child_mut(expression, &mut |child| substitute_all(child, substitutions));
}

fn rename_all(expression: &mut Expression, renaming: &FxHashMap<LocalId, LocalId>) {
    if let ExpressionKind::Local(id) = &mut expression.kind
        && let Some(renamed) = renaming.get(id)
    {
        *id = *renamed;
    }
    for_each_child_mut(expression, &mut |child| rename_all(child, renaming));
}

fn count_mentions(expression: &Expression, local: LocalId) -> usize {
    let mut count = 0;
    visit(expression, &mut |node| {
        count += usize::from(matches!(node.kind, ExpressionKind::Local(id) if id == local));
    });
    count
}

fn count_mentions_guarded(guarded: &Guarded, local: LocalId) -> usize {
    match guarded {
        Guarded::Unconditional(body) => count_mentions(body, local),
        Guarded::Guards(branches) => branches
            .iter()
            .map(|branch| {
                let guards: usize =
                    branch.guards.iter().map(|guard| count_mentions(guard.value(), local)).sum();
                guards + count_mentions(&branch.body, local)
            })
            .sum(),
    }
}

fn guarded_mentions(guarded: &Guarded, local: LocalId) -> bool {
    count_mentions_guarded(guarded, local) > 0
}

fn mentioned_in_lambda(expression: &Expression, local: LocalId) -> bool {
    let mut found = false;
    visit(expression, &mut |node| {
        if let ExpressionKind::Lambda { body, .. } = &node.kind {
            found |= mentions_local(body, local);
        }
    });
    found
}

fn mentions_function(expression: &Expression, function: FunctionId) -> bool {
    let mut found = false;
    visit(expression, &mut |node| {
        found |= matches!(node.kind, ExpressionKind::Function(id) if id == function);
    });
    found
}

fn size(expression: &Expression) -> usize {
    let mut count = 1;
    for_each_child(expression, &mut |child| count += size(child));
    count
}

/// Every expression in tail position.
fn for_each_tail<'e>(expression: &'e Expression, visit_leaf: &mut impl FnMut(&'e Expression)) {
    match &expression.kind {
        ExpressionKind::Let { body, .. } => for_each_tail(body, visit_leaf),
        ExpressionKind::If { then, otherwise, .. } => {
            for_each_tail(then, visit_leaf);
            for_each_tail(otherwise, visit_leaf);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                for_each_leaf(&alternative.body, visit_leaf);
            }
        }
        _ => visit_leaf(expression),
    }
}

/// What `list` conses onto `accumulator`: nothing when it is the accumulator itself.
fn consed_onto(list: &Expression, accumulator: LocalId) -> Option<Option<&Expression>> {
    match &list.kind {
        ExpressionKind::Local(local) if *local == accumulator => Some(None),
        ExpressionKind::Construct { constructor: 1, arguments, .. } => match arguments.as_slice() {
            [head, tail]
                if matches!(tail.kind, ExpressionKind::Local(local) if local == accumulator)
                    && !mentions_local(head, accumulator) =>
            {
                Some(Some(head))
            }
            _ => None,
        },
        _ => None,
    }
}

/// The alternative of `sequences` that tests its first two elements, `a : b : _`, by
/// `cmp a b == GT`: the two and `cmp a b`.
fn compared_pair(alternative: &Alternative) -> Option<(&Local, &Local, Compared)> {
    let [pattern] = alternative.patterns.as_slice() else { return None };
    let PatternKind::Constructor { constructor: 1, arguments, .. } = &pattern.kind else {
        return None;
    };
    let [first, rest] = arguments.as_slice() else { return None };
    let PatternKind::Constructor { constructor: 1, arguments: rest, .. } = &rest.kind else {
        return None;
    };
    let (PatternKind::Variable(first), Some(PatternKind::Variable(second))) =
        (&first.kind, rest.first().map(|pattern| &pattern.kind))
    else {
        return None;
    };
    let Guarded::Guards(branches) = &alternative.body else { return None };
    let [Guard::Boolean(test)] = branches.first()?.guards.as_slice() else { return None };
    let test = &without_keys(test);
    let ExpressionKind::Foreign {
        foreign: Foreign::Operator(Operator::Compare(tested)),
        arguments,
    } = &test.kind
    else {
        return None;
    };
    let [left, right] = arguments.as_slice() else { return None };
    let reads_only = |expression: &Expression, locals: &[LocalId]| {
        free_local_references(expression).iter().all(
            |reference| matches!(reference.kind, ExpressionKind::Local(id) if locals.contains(&id)),
        )
    };
    match tested {
        Comparison::Equal => {
            let is_greater = matches!(right.kind, ExpressionKind::Construct { constructor: 1, ref arguments, .. } if arguments.is_empty());
            (is_greater && reads_only(left, &[first.id, second.id])).then_some((
                first,
                second,
                Compared::Ordering(left.clone()),
            ))
        }
        Comparison::GreaterThan | Comparison::LessThan => {
            let apart = |one: LocalId, other: LocalId| {
                reads_only(left, &[one]) && reads_only(right, &[other])
            };
            if !apart(first.id, second.id) && !apart(second.id, first.id) {
                return None;
            }
            let (greater, lesser) = match tested {
                Comparison::GreaterThan => (left, right),
                _ => (right, left),
            };
            Some((first, second, Compared::Greater(greater.clone(), lesser.clone())))
        }
        _ => None,
    }
}

enum Compared {
    Ordering(Expression),
    Greater(Expression, Expression),
}

/// The test with the keys a `let` binds for it, `let i = f a; j = f b in i > j`, read in place.
fn without_keys(test: &Expression) -> Expression {
    let ExpressionKind::Let { bindings, body } = &test.kind else { return test.clone() };
    let mut keyed = (**body).clone();
    for binding in bindings.iter().rev() {
        if count_mentions(&keyed, binding.local.id) > 1 {
            return test.clone();
        }
        let substitution = FxHashMap::from_iter([(binding.local.id, binding.value.clone())]);
        substitute_all(&mut keyed, &substitution);
    }
    keyed
}

fn walks_each_once(
    body: &Expression,
    walker: FunctionId,
    position: usize,
    subtrees: &[LocalId],
) -> bool {
    let mut walked = vec![];
    let mut calls = 0;
    let mut mentions = 0;
    let mut stray = false;
    visit(body, &mut |node| match &node.kind {
        ExpressionKind::Function(id) if *id == walker => mentions += 1,
        ExpressionKind::Apply { function, arguments } if matches!(function.kind, ExpressionKind::Function(id) if id == walker) =>
        {
            calls += 1;
            match arguments.get(position).map(|argument| &argument.kind) {
                Some(ExpressionKind::Local(local)) if subtrees.contains(local) => {
                    walked.push(*local)
                }
                _ => stray = true,
            }
        }
        _ => {}
    });
    let visits = walked.len();
    walked.sort();
    walked.dedup();
    !stray && calls == mentions && walked.len() == visits
}

/// Whether every call of `function` in `body` passes each of `captures` on as it is.
fn passes_unchanged(body: &Expression, function: FunctionId, captures: &[Local]) -> bool {
    let mut unchanged = true;
    visit(body, &mut |node| {
        let ExpressionKind::Apply { function: called, arguments } = &node.kind else { return };
        if !matches!(called.kind, ExpressionKind::Function(callee) if callee == function) {
            return;
        }
        unchanged &= captures.iter().enumerate().all(|(position, capture)| {
            matches!(arguments.get(position).map(|argument| &argument.kind),
                Some(ExpressionKind::Local(local)) if *local == capture.id)
        });
    });
    unchanged
}
