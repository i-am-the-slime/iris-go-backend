//! A `Set`'s folds walk the tree of its `Map` in order, rather than the list of its keys.
//!
//! `Data.Set`'s `Foldable` folds a set as `foldl f z <<< toList`: every fold first conses all
//! of the set's elements into a `List`, a cell per element and a call per element on the Go
//! stack, and only then folds that list. `Data.Map`'s own folds walk the tree instead, as
//! `foldableMap` and `foldableWithIndexMap` are written. The set's folds are written here the
//! same way over the keys of its map, a `Set a` being the `Map a Unit` it wraps:
//!
//! ```purescript
//! foldl f z = go z      where go acc = case _ of Leaf -> acc
//!                                                Node _ _ k _ l r -> go (f (go acc l) k) r
//! foldr f z = \s -> go s z where go m acc = case m of Leaf -> acc
//!                                                     Node _ _ k _ l r -> go l (f k (go r acc))
//! foldMap f = go        where go = case _ of Leaf -> mempty
//!                                            Node _ _ k _ l r -> go l <> (f k <> go r)
//! ```
//!
//! They visit the elements in ascending order as the list did, and allocate nothing of their
//! own. Every other fold of a set (`sum`, `length`, `any`, `find`, `for_`, ...) is one of these
//! three. A `foldMap` whose `<>` stops early, as `any`'s and `all`'s do, stops the walk there
//! too. A `foldr` into an action, as `for_`'s, still builds the action of each element, as it
//! does over a `Map`.
//!
//! The functions are rewritten as specialization leaves them, before anything is inlined, so
//! that their bodies are still `Data.Set`'s and `Data.List.Types`'s as written.

use smol_str::SmolStr;

use crate::context::Context;
use crate::foreign::Foreign;
use crate::modules::Modules;
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionSpelling, Guarded, Literal,
    Local, Pattern, PatternKind, Program,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};

const SET_MODULE: &str = "Data.Set";

const MAP_MODULE: &str = "Data.Map.Internal";

/// Rewrites the `Foldable` members of every `Set` the program folds into walks of its tree.
pub fn walk_set_folds<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
    next_local: &mut u32,
) where
    Q: checking::ExternalQueries,
{
    let Some(set_file) = file_of(modules, SET_MODULE) else { return };
    let Some(map_file) = file_of(modules, MAP_MODULE) else { return };
    let folds: Vec<(usize, Fold)> = program
        .functions
        .iter()
        .enumerate()
        .filter(|(_, function)| function.origin == Some(set_file))
        .filter_map(|(index, function)| Some((index, Fold::member(function, monotypes)?)))
        .collect();
    for (index, fold) in folds {
        let function = &program.functions[index];
        let Some(tree) = Tree::of_set(function, map_file, monotypes, context) else { continue };
        let mut walks = Walks { tree, monotypes, next_local, position: function.position };
        let walk = match fold {
            Fold::Left => Some(walks.fold_left(function)),
            Fold::Right => Some(walks.fold_right(function)),
            Fold::Map => Monoid::of_fold_map(function, program)
                .map(|monoid| walks.fold_map(function, &monoid)),
        };
        if let Some(walk) = walk {
            program.functions[index].body = walk;
        }
    }
}

pub fn walk_map_unfolds<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
    next_local: &mut u32,
) where
    Q: checking::ExternalQueries,
{
    let Some(map_file) = file_of(modules, MAP_MODULE) else { return };
    for index in 0..program.functions.len() {
        let function = &program.functions[index];
        let spelling = monotypes.function_spellings.get(&function.name);
        let is_to_unfoldable = matches!(spelling, Some(FunctionSpelling::Specialized { name, .. })
            if name == "toUnfoldable");
        if function.origin != Some(map_file) || !is_to_unfoldable {
            continue;
        }
        let Some(entries) = Entries::of(function, map_file, monotypes, context) else { continue };
        let tree = entries.tree;
        let mut walks = Walks { tree, monotypes, next_local, position: function.position };
        let walk = walks.appended_entries(function, &entries.pair);
        program.functions[index].body = walk;
    }
}

struct Entries {
    tree: Tree,
    pair: Pair,
}

struct Pair {
    array: MonotypeId,
    element: MonotypeId,
    tuple: DataType,
}

impl Entries {
    fn of<Q>(
        function: &Function,
        map_file: files::FileId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Entries>
    where
        Q: checking::ExternalQueries,
    {
        let (map, array) = match function.parameters.as_slice() {
            [map] => (map.monotype, function.result),
            [] => monotypes.function_parts(function.result)?,
            _ => return None,
        };
        let tree = Tree::of_map(map, map_file, monotypes, context)?;
        let &Monotype::Array(element) = monotypes.get(array) else { return None };
        let Monotype::Data(tuple) = monotypes.get(element).clone() else { return None };
        let constructors = monotypes.constructors(context, &tuple).ok()?;
        let [constructor] = &constructors[..] else { return None };
        let fits =
            constructor.name == "Tuple" && constructor.fields[..] == [tree.key(), tree.value()];
        fits.then_some(Entries { tree, pair: Pair { array, element, tuple } })
    }
}

fn file_of(modules: &Modules, name: &str) -> Option<files::FileId> {
    let module = modules.indices().find(|&module| modules.name(module) == name)?;
    Some(modules.file(module))
}

/// The member of `Data.Set`'s `Foldable` instance a function specializes.
#[derive(Clone, Copy)]
enum Fold {
    Left,
    Right,
    Map,
}

impl Fold {
    /// The member, when the function is one taking its arguments as `Data.Set` writes them:
    /// the callback and seed, or the callback, with the set left to the function it answers.
    fn member(function: &Function, monotypes: &Monotypes) -> Option<Fold> {
        let spelling = monotypes.function_spellings.get(&function.name);
        let Some(FunctionSpelling::Specialized { name, .. }) = spelling else { return None };
        let (fold, parameters) = match name.as_str() {
            "foldl" => (Fold::Left, 2),
            "foldr" => (Fold::Right, 2),
            "foldMap" => (Fold::Map, 1),
            _ => return None,
        };
        (function.parameters.len() == parameters).then_some(fold)
    }
}

/// The tree of a set's map: its data type, its two constructors and the types of their fields.
struct Tree {
    map: MonotypeId,
    data: DataType,
    leaf: usize,
    node: usize,
    fields: Vec<MonotypeId>,
}

impl Tree {
    /// The tree of the set a fold's function answers a function of.
    fn of_set<Q>(
        function: &Function,
        map_file: files::FileId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Tree>
    where
        Q: checking::ExternalQueries,
    {
        let (map, _) = monotypes.function_parts(function.result)?;
        Tree::of_map(map, map_file, monotypes, context)
    }

    fn of_map<Q>(
        map: MonotypeId,
        map_file: files::FileId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Tree>
    where
        Q: checking::ExternalQueries,
    {
        let Monotype::Data(data) = monotypes.get(map).clone() else { return None };
        let named_map = context.type_name(data.file_id, data.item).is_ok_and(|name| name == "Map");
        if data.file_id != map_file || !named_map {
            return None;
        }
        let constructors = monotypes.constructors(context, &data).ok()?;
        let leaf = constructors.iter().position(|constructor| constructor.name == "Leaf")?;
        let node = constructors.iter().position(|constructor| constructor.name == "Node")?;
        let fields = constructors[node].fields.clone();
        let shaped = constructors[leaf].fields.is_empty()
            && fields.len() == 6
            && fields[4] == map
            && fields[5] == map;
        shaped.then_some(Tree { map, data, leaf, node, fields })
    }

    fn key(&self) -> MonotypeId {
        self.fields[2]
    }

    fn value(&self) -> MonotypeId {
        self.fields[3]
    }
}

/// The `<>` and `mempty` a `foldMap` of a set appends with.
///
/// `Data.Set` writes it `foldMap f = foldMap f <<< toList`, and `Data.List.Types` the list's
/// `foldMap f = foldl (\acc -> append acc <<< f) mempty`; the two are read off those bodies.
struct Monoid {
    append: Expression,
    empty: Expression,
}

impl Monoid {
    fn of_fold_map(function: &Function, program: &Program) -> Option<Monoid> {
        let callback = function.parameters[0].id;
        let [list_fold_map, _] = applied(&function.body)? else { return None };
        let [only] = applied(list_fold_map)? else { return None };
        if !matches!(only.kind, ExpressionKind::Local(local) if local == callback) {
            return None;
        }
        let ExpressionKind::Apply { function: list_fold_map, .. } = &list_fold_map.kind else {
            return None;
        };
        let ExpressionKind::Function(list_fold_map) = list_fold_map.kind else { return None };
        let list_fold_map = program.function(list_fold_map);
        let [list_callback] = list_fold_map.parameters.as_slice() else { return None };
        let [step, empty] = applied(&list_fold_map.body)? else { return None };
        let ExpressionKind::Lambda { parameters, body } = &step.kind else { return None };
        let [accumulator] = parameters.as_slice() else { return None };
        let [appended, composed] = applied(body)? else { return None };
        if !matches!(composed.kind, ExpressionKind::Local(local) if local == list_callback.id) {
            return None;
        }
        let ExpressionKind::Apply { function: append, arguments } = &appended.kind else {
            return None;
        };
        let [appended_to] = arguments.as_slice() else { return None };
        if !matches!(appended_to.kind, ExpressionKind::Local(local) if local == accumulator.id) {
            return None;
        }
        let closed = |expression: &Expression| !mentions_any_local(expression);
        (closed(append) && closed(empty))
            .then(|| Monoid { append: (**append).clone(), empty: empty.clone() })
    }
}

/// The arguments of an application of a function the program names.
fn applied(expression: &Expression) -> Option<&[Expression]> {
    let ExpressionKind::Apply { function, arguments } = &expression.kind else { return None };
    matches!(function.kind, ExpressionKind::Function(_)).then_some(arguments.as_slice())
}

fn mentions_any_local(expression: &Expression) -> bool {
    let mut mentions = false;
    visit(expression, &mut |node| mentions |= matches!(node.kind, ExpressionKind::Local(_)));
    mentions
}

/// Builds the walks of a set's tree in place of its folds.
struct Walks<'m> {
    tree: Tree,
    monotypes: &'m mut Monotypes,
    next_local: &'m mut u32,
    position: Option<crate::monomorphic::SourcePosition>,
}

/// The locals a `Node` alternative binds: its key and its two subtrees.
struct Node {
    key: Local,
    value: Option<Local>,
    left: Local,
    right: Local,
}

impl Walks<'_> {
    /// `\set -> go z set`, where `go acc` walks the left subtree into `acc`, adds the key and
    /// goes on into the right subtree, which Go makes the loop of the walk.
    fn fold_left(&mut self, function: &Function) -> Expression {
        let [callback, seed] = [&function.parameters[0], &function.parameters[1]];
        let result = seed.monotype;
        let walk = self.walk_local(&[result, self.tree.map], result);
        let accumulator = self.local("acc", result);
        let tree = self.local("tree", self.tree.map);
        let node = self.node();
        let left = self.call(&walk, vec![accumulator.expression(), node.left.expression()], result);
        let stepped = self.apply(callback.expression(), vec![left, node.key.expression()], result);
        let onward = self.call(&walk, vec![stepped, node.right.expression()], result);
        let case = self.case(&tree, accumulator.expression(), &node, onward, result);
        let set = self.local("members", self.tree.map);
        let start = self.call(&walk, vec![seed.expression(), set.expression()], result);
        self.walking(walk, vec![accumulator, tree], case, set, start, function.result)
    }

    /// `\set -> go set z`, where `go m acc` folds the right subtree into `acc` first, then the
    /// key, then goes on into the left subtree.
    fn fold_right(&mut self, function: &Function) -> Expression {
        let [callback, seed] = [&function.parameters[0], &function.parameters[1]];
        let result = seed.monotype;
        let walk = self.walk_local(&[self.tree.map, result], result);
        let tree = self.local("tree", self.tree.map);
        let accumulator = self.local("acc", result);
        let node = self.node();
        let right =
            self.call(&walk, vec![node.right.expression(), accumulator.expression()], result);
        let stepped = self.apply(callback.expression(), vec![node.key.expression(), right], result);
        let onward = self.call(&walk, vec![node.left.expression(), stepped], result);
        let case = self.case(&tree, accumulator.expression(), &node, onward, result);
        let set = self.local("members", self.tree.map);
        let start = self.call(&walk, vec![set.expression(), seed.expression()], result);
        self.walking(walk, vec![tree, accumulator], case, set, start, function.result)
    }

    /// `\set -> go set`, where `go` appends the left subtree's, the key's and the right
    /// subtree's values, as `Data.Map`'s `foldMap` does.
    fn fold_map(&mut self, function: &Function, monoid: &Monoid) -> Expression {
        let callback = &function.parameters[0];
        let result = monoid.empty.monotype;
        let walk = self.walk_local(&[self.tree.map], result);
        let tree = self.local("tree", self.tree.map);
        let node = self.node();
        let left = self.call(&walk, vec![node.left.expression()], result);
        let key = self.apply(callback.expression(), vec![node.key.expression()], result);
        let right = self.call(&walk, vec![node.right.expression()], result);
        let later = self.apply(monoid.append.clone(), vec![key, right], result);
        let appended = self.apply(monoid.append.clone(), vec![left, later], result);
        let case = self.case(&tree, monoid.empty.clone(), &node, appended, result);
        let set = self.local("members", self.tree.map);
        let start = self.call(&walk, vec![set.expression()], result);
        self.walking(walk, vec![tree], case, set, start, function.result)
    }

    fn appended_entries(&mut self, function: &Function, pair: &Pair) -> Expression {
        let array = pair.array;
        let walk = self.walk_local(&[array, self.tree.map], array);
        let accumulator = self.local("acc", array);
        let tree = self.local("tree", self.tree.map);
        let mut node = self.node();
        let value = self.local("v", self.tree.value());
        node.value = Some(value.clone());
        let left = self.call(&walk, vec![accumulator.expression(), node.left.expression()], array);
        let arguments = vec![node.key.expression(), value.expression()];
        let data = pair.tuple.clone();
        let entry = ExpressionKind::Construct { data, constructor: 0, arguments };
        let entry = self.located(entry, pair.element);
        let snoc =
            ExpressionKind::Foreign { foreign: &Foreign::Snoc, arguments: vec![left, entry] };
        let appended = self.located(snoc, array);
        let onward = self.call(&walk, vec![appended, node.right.expression()], array);
        let case = self.case(&tree, accumulator.expression(), &node, onward, array);
        let walker =
            ExpressionKind::Lambda { parameters: vec![accumulator, tree], body: Box::new(case) };
        let walker = self.located(walker, walk.monotype);
        let map = match function.parameters.as_slice() {
            [map] => map.clone(),
            _ => self.local("m", self.tree.map),
        };
        let size = self.size(map.expression());
        let room =
            ExpressionKind::Foreign { foreign: &Foreign::ArrayWithRoom, arguments: vec![size] };
        let room = self.located(room, array);
        let start = self.call(&walk, vec![room, map.expression()], array);
        let bindings = vec![Binding { local: walk, value: walker }];
        let body = self.located(ExpressionKind::Let { bindings, body: Box::new(start) }, array);
        match function.parameters.is_empty() {
            true => {
                let lambda = ExpressionKind::Lambda { parameters: vec![map], body: Box::new(body) };
                self.located(lambda, function.result)
            }
            false => body,
        }
    }

    fn size(&mut self, tree: Expression) -> Expression {
        let size_type = self.tree.fields[1];
        let size = self.local("size", size_type);
        let fields = self.tree.fields.iter().enumerate().map(|(index, &monotype)| {
            let kind = match index {
                1 => PatternKind::Variable(size.clone()),
                _ => PatternKind::Wildcard,
            };
            Pattern { kind, monotype }
        });
        let kind = PatternKind::Constructor {
            data: self.tree.data.clone(),
            constructor: self.tree.node,
            arguments: fields.collect(),
        };
        let node = Pattern { kind, monotype: self.tree.map };
        let leaf = Pattern { kind: PatternKind::Wildcard, monotype: self.tree.map };
        let zero = self.located(ExpressionKind::Literal(Literal::Int(0)), size_type);
        let alternative = |pattern, body| Alternative {
            patterns: vec![pattern],
            body: Guarded::Unconditional(body),
            position: self.position,
        };
        let alternatives = vec![alternative(node, size.expression()), alternative(leaf, zero)];
        self.located(ExpressionKind::Case { scrutinees: vec![tree], alternatives }, size_type)
    }

    /// `\set -> let go = \parameters -> case in start`.
    fn walking(
        &mut self,
        walk: Local,
        parameters: Vec<Local>,
        case: Expression,
        set: Local,
        start: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let walker = ExpressionKind::Lambda { parameters, body: Box::new(case) };
        let walker = self.located(walker, walk.monotype);
        let bindings = vec![Binding { local: walk, value: walker }];
        let body = ExpressionKind::Let { bindings, body: Box::new(start) };
        let body = self.located(body, start_monotype(self.monotypes, monotype));
        let lambda = ExpressionKind::Lambda { parameters: vec![set], body: Box::new(body) };
        self.located(lambda, monotype)
    }

    /// `case tree of Leaf -> empty; Node _ _ key _ left right -> node`.
    fn case(
        &mut self,
        tree: &Local,
        empty: Expression,
        node: &Node,
        onward: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let fields = &self.tree.fields;
        let wildcard = |monotype| Pattern { kind: PatternKind::Wildcard, monotype };
        let variable = |local: &Local| Pattern {
            kind: PatternKind::Variable(local.clone()),
            monotype: local.monotype,
        };
        let constructor = |constructor, arguments| Pattern {
            kind: PatternKind::Constructor { data: self.tree.data.clone(), constructor, arguments },
            monotype: self.tree.map,
        };
        let leaf = constructor(self.tree.leaf, vec![]);
        let arguments = vec![
            wildcard(fields[0]),
            wildcard(fields[1]),
            variable(&node.key),
            node.value.as_ref().map_or_else(|| wildcard(fields[3]), variable),
            variable(&node.left),
            variable(&node.right),
        ];
        let branch = constructor(self.tree.node, arguments);
        let alternative = |pattern, body| Alternative {
            patterns: vec![pattern],
            body: Guarded::Unconditional(body),
            position: self.position,
        };
        let alternatives = vec![alternative(leaf, empty), alternative(branch, onward)];
        let scrutinees = vec![tree.expression()];
        self.located(ExpressionKind::Case { scrutinees, alternatives }, monotype)
    }

    fn node(&mut self) -> Node {
        let key = self.local("k", self.tree.key());
        let left = self.local("l", self.tree.map);
        let right = self.local("r", self.tree.map);
        Node { key, value: None, left, right }
    }

    /// The local the walk is bound to, a function of the given parameters.
    fn walk_local(&mut self, parameters: &[MonotypeId], result: MonotypeId) -> Local {
        let monotype = parameters
            .iter()
            .rev()
            .fold(result, |monotype, &parameter| self.monotypes.function(parameter, monotype));
        self.local("go", monotype)
    }

    fn call(&mut self, walk: &Local, arguments: Vec<Expression>, result: MonotypeId) -> Expression {
        self.apply(walk.expression(), arguments, result)
    }

    fn apply(
        &mut self,
        function: Expression,
        arguments: Vec<Expression>,
        result: MonotypeId,
    ) -> Expression {
        let apply = ExpressionKind::Apply { function: Box::new(function), arguments };
        self.located(apply, result)
    }

    fn local(&mut self, name: &'static str, monotype: MonotypeId) -> Local {
        Local::fresh(self.next_local, SmolStr::new_static(name), monotype)
    }

    fn located(&self, kind: ExpressionKind, monotype: MonotypeId) -> Expression {
        Expression::new(kind, monotype).located(self.position)
    }
}

/// What a function of the set answers.
fn start_monotype(monotypes: &Monotypes, function: MonotypeId) -> MonotypeId {
    monotypes.result_after(function, 1)
}
