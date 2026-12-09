//! What `IRIS_GO_EXPLAIN` says of small programs' maps.

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::explain::{self, Explaining, How, Line, Reason};
use super::{analyse, map_shapes};
use crate::maps::MapOperation;
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Literal, Local, Program,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::ownership::Summaries;

/// `f m = lookup 1 (insert 1 1 m)`: the only version of `m` is written in place.
#[test]
fn a_map_used_linearly_is_a_go_map_and_needs_no_reason() {
    let mut world = World::new();
    let m = world.local("m", world.map);
    let inserted = world.insert(m.expression());
    let body = world.lookup(world.key(), inserted);
    world.function("f", vec![m], world.int, body);
    let [line] = world.lines().try_into().expect("one web");
    assert_eq!(line.representation, "go-map");
    assert!(line.explained.is_none());
    assert_eq!(line.web.function, "f");
    assert_eq!(line.web.binding.as_deref(), Some("m"));
    assert_eq!(line.operations, ["insert", "lookup"]);
}

/// `f m = lookup (lookup 1 (insert 1 1 m)) m`: `m` is read after the version made of it.
#[test]
fn a_map_read_after_its_next_version_is_a_tree_for_its_shared_use() {
    let mut world = World::new();
    let m = world.local("m", world.map);
    let inserted = world.insert(m.expression());
    let key = world.lookup(world.key(), inserted);
    let body = world.lookup(key, m.expression());
    world.function("f", vec![m], world.int, body);
    let [line] = world.lines().try_into().expect("one web");
    assert_eq!(line.representation, "tree");
    let explained = line.explained.expect("a reason");
    assert_eq!((explained.reason, explained.how), (Reason::SharedUse, How::Direct));
    assert_eq!(explained.at.function, "f");
    assert_eq!(explained.at.binding.as_deref(), Some("m"));
}

/// `table = insert 1 1 empty`: a constant is one map that every use shares.
#[test]
fn a_constant_map_is_a_tree_every_use_shares() {
    let mut world = World::new();
    let empty = world.empty();
    let body = world.insert(empty);
    world.function("table", vec![], world.map, body);
    let [line] = world.lines().try_into().expect("one web");
    let explained = line.explained.expect("a reason");
    assert_eq!(explained.reason, Reason::Constant);
    assert_eq!(explained.at.detail.as_deref(), Some("the constant `table`"));
}

/// A loop that writes the map on one of every eight calls of itself owns it: the constant tree it
/// is entered with is converted to a Go map there.
#[test]
fn a_loop_that_writes_on_enough_turns_converts_the_tree_it_is_entered_with() {
    let world = entered_loop(8);
    assert_eq!(loop_representation(&world), "go-map");
}

/// A loop that writes the map on fewer of its turns reads the tree it is handed.
#[test]
fn a_loop_that_writes_on_few_turns_keeps_the_tree_it_is_entered_with() {
    let world = entered_loop(9);
    assert_eq!(loop_representation(&world), "tree");
}

/// `walk m = if true then walk (insert 1 1 m) else if true then walk m else ... lookup 1 m`, of
/// `turns` calls of itself of which one writes, and `entry = walk table` of the constant `table`.
fn entered_loop(turns: usize) -> World {
    let mut world = World::new();
    let empty = world.empty();
    let table_body = world.insert(empty);
    let table = world.function("table", vec![], world.map, table_body);
    let walk = FunctionId(table.0 + 2);
    let call_walk = |world: &World, map: Expression| {
        let function = Box::new(Expression::new(ExpressionKind::Function(walk), world.int));
        Expression::new(ExpressionKind::Apply { function, arguments: vec![map] }, world.int)
    };
    let constant = Expression::new(ExpressionKind::Function(table), world.map);
    let entered = call_walk(&world, constant);
    world.function("entry", vec![], world.int, entered);
    let m = world.local("m", world.map);
    let boolean = world.monotypes.intern(Monotype::Boolean);
    let condition = Expression::new(ExpressionKind::Literal(Literal::Boolean(true)), boolean);
    let mut body = world.lookup(world.key(), m.expression());
    for turn in 0..turns {
        let handed = match turn {
            0 => world.insert(m.expression()),
            _ => m.expression(),
        };
        let then = Box::new(call_walk(&world, handed));
        let otherwise = Box::new(body);
        let choice = ExpressionKind::If { condition: Box::new(condition.clone()), then, otherwise };
        body = Expression::new(choice, world.int);
    }
    world.function("walk", vec![m], world.int, body);
    world
}

fn loop_representation(world: &World) -> String {
    let lines = world.lines();
    let walk = lines.iter().find(|line| line.web.function == "walk").expect("the loop's web");
    walk.representation.to_string()
}

/// Explaining only notes: the webs are decided as they are without it.
#[test]
fn explaining_decides_every_web_as_without_it() {
    let mut world = World::new();
    let m = world.local("m", world.map);
    let inserted = world.insert(m.expression());
    let key = world.lookup(world.key(), inserted);
    let body = world.lookup(key, m.expression());
    world.function("f", vec![m], world.int, body);
    let n = world.local("n", world.map);
    let inserted = world.insert(n.expression());
    let body = world.lookup(world.key(), inserted);
    world.function("g", vec![n], world.int, body);
    let quiet = world.decide(None);
    let explaining = world.decide(Some(&Explaining::default()));
    assert_eq!(quiet.native_nodes, explaining.native_nodes);
    assert!(quiet.web_sites.is_empty() && quiet.why.is_empty());
    let representations: Vec<_> = world.lines().iter().map(|line| line.representation).collect();
    assert_eq!(representations, ["tree", "go-map"]);
}

/// The file has a header and a tab-separated line of every web, its reason spelled by name.
#[test]
fn the_file_names_each_webs_reason_and_where_it_is() {
    let mut world = World::new();
    let empty = world.empty();
    let body = world.insert(empty);
    world.function("table", vec![], world.map, body);
    let file = explain::render(&world.lines(), |_| Some("Main".to_string()), |_| None);
    let mut lines = file.lines();
    let header = lines.next().expect("a header");
    assert_eq!(
        header.split('\t').collect::<Vec<_>>()[..4],
        ["container", "representation", "reason", "how"]
    );
    let line: Vec<&str> = lines.next().expect("the web").split('\t').collect();
    assert_eq!(line[..4], ["map", "tree", "constant", "direct"]);
    assert_eq!(line[4], "table");
    assert_eq!(line[6], "insert");
    assert!(lines.next().is_none());
}

#[test]
fn every_reason_and_way_has_a_distinct_kebab_case_name() {
    let names: Vec<&str> = Reason::ALL.iter().map(|reason| reason.name()).collect();
    let ways: Vec<&str> = How::ALL.iter().map(|how| how.name()).collect();
    for list in [&names, &ways] {
        for name in list.iter() {
            assert!(name.chars().all(|c| c.is_ascii_lowercase() || c == '-'), "{name}");
            assert_eq!(list.iter().filter(|other| *other == name).count(), 1, "{name}");
        }
    }
}

struct World {
    monotypes: Monotypes,
    functions: Vec<Function>,
    operations: FxHashMap<FunctionId, MapOperation>,
    int: MonotypeId,
    map: MonotypeId,
    next_local: u32,
    operation_ids: FxHashMap<&'static str, FunctionId>,
}

impl World {
    fn new() -> World {
        let mut monotypes = Monotypes::default();
        let int = monotypes.intern(Monotype::Int);
        let map = monotypes.intern(Monotype::HashMap(int, int));
        let mut world = World {
            monotypes,
            functions: vec![],
            operations: FxHashMap::default(),
            int,
            map,
            next_local: 0,
            operation_ids: FxHashMap::default(),
        };
        world.operation("empty", vec![], map, MapOperation::Empty);
        let key = world.local("key", int);
        let value = world.local("value", int);
        let into = world.local("map", map);
        world.operation("insert", vec![key, value, into], map, MapOperation::Insert);
        let key = world.local("key", int);
        let from = world.local("map", map);
        world.operation("lookup", vec![key, from], int, MapOperation::Lookup);
        world
    }

    fn operation(
        &mut self,
        name: &'static str,
        parameters: Vec<Local>,
        result: MonotypeId,
        operation: MapOperation,
    ) {
        let unit = Expression::new(ExpressionKind::Unit, self.int);
        let id = self.function(name, parameters, result, unit);
        self.operations.insert(id, operation);
        self.operation_ids.insert(name, id);
    }

    fn function(
        &mut self,
        name: &str,
        parameters: Vec<Local>,
        result: MonotypeId,
        body: Expression,
    ) -> FunctionId {
        let name = SmolStr::new(name);
        self.functions.push(Function {
            name,
            origin: None,
            parameters,
            result,
            body,
            position: None,
            on_first_use: false,
        });
        FunctionId(self.functions.len() as u32 - 1)
    }

    fn local(&mut self, name: &str, monotype: MonotypeId) -> Local {
        Local::fresh(&mut self.next_local, SmolStr::new(name), monotype)
    }

    fn key(&self) -> Expression {
        Expression::new(ExpressionKind::Literal(crate::monomorphic::Literal::Int(1)), self.int)
    }

    fn call(&self, name: &str, arguments: Vec<Expression>) -> Expression {
        let id = self.operation_ids[name];
        let result = self.functions[id.0 as usize].result;
        let function = Box::new(Expression::new(ExpressionKind::Function(id), self.int));
        Expression::new(ExpressionKind::Apply { function, arguments }, result)
    }

    fn empty(&self) -> Expression {
        Expression::new(ExpressionKind::Function(self.operation_ids["empty"]), self.map)
    }

    fn insert(&self, map: Expression) -> Expression {
        self.call("insert", vec![self.key(), self.key(), map])
    }

    fn lookup(&self, key: Expression, map: Expression) -> Expression {
        self.call("lookup", vec![key, map])
    }

    fn program(&self) -> Program {
        Program { functions: self.functions.clone(), entry: FunctionId(0) }
    }

    fn decide(&self, explaining: Option<&Explaining>) -> super::Decided {
        let program = self.program();
        let shapes = map_shapes(&program, &self.monotypes, &self.operations);
        let summaries = Summaries::analyse(&program, &self.monotypes, &self.operations);
        let trees = FxHashSet::default();
        analyse(
            &program,
            &self.monotypes,
            &self.operations,
            &shapes,
            &summaries,
            &trees,
            explaining,
        )
    }

    fn lines(&self) -> Vec<Line> {
        let decided = self.decide(Some(&Explaining::default()));
        decided.lines(&self.program(), &self.monotypes, &|id| id, &Explaining::default())
    }
}
