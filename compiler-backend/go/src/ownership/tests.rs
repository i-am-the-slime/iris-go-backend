//! What functions built by hand do with what they are passed.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use super::places::{DEPTH_LIMIT, Layout, PLACE_LIMIT, Place, Step};
use super::summaries::{Summaries, Use};
use crate::emit::hash_maps::HASHED;
use crate::foreign::{self, Foreign};
use crate::maps::MapOperation;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, Guarded, Local,
    Pattern, PatternKind, Program, RecordUpdate,
};
use crate::monotype::{DataConstructor, DataType, Monotype, MonotypeId, Monotypes, RecordField};

#[test]
fn a_parameter_only_looked_up_is_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let m = world.local("m", map);
    let lookup = world.lookup();
    let body = world.call(lookup, vec![world.key(), m.expression()]);
    let f = world.function("f", vec![m], world.int, body);
    assert_eq!(world.uses(f, 0), Use::Borrowed);
}

#[test]
fn a_parameter_the_function_answers_is_owned_not_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let m = world.local("m", map);
    let f = world.function("f", vec![m.clone()], map, m.expression());
    assert_eq!(world.uses(f, 0), Use::Linear);
}

#[test]
fn a_parameter_stored_in_a_record_is_owned_not_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let holder = world.record(&[("held", map)]);
    let m = world.local("m", map);
    let built = expression(ExpressionKind::Record(vec![("held".into(), m.expression())]), holder);
    let f = world.function("f", vec![m], holder, built);
    assert_eq!(world.uses(f, 0), Use::Linear);
}

#[test]
fn a_parameter_passed_to_a_borrowing_function_is_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let reads = world.function("reads", vec![m], world.int, looked_up);
    let n = world.local("n", map);
    let body = world.call(reads, vec![n.expression()]);
    let passes = world.function("passes", vec![n], world.int, body);
    assert_eq!(world.uses(passes, 0), Use::Borrowed);
}

/// The ledger: `balanceOf name ledger = lookup name ledger.accounts`, and the step that asks it
/// for a balance before it inserts into the same field.
#[test]
fn a_helper_reading_a_record_field_borrows_it_while_its_caller_then_inserts() {
    let mut world = World::new();
    let map = world.map();
    let ledger = world.record(&[("accounts", map), ("rejected", world.int)]);
    let lookup = world.lookup();
    let insert = world.insert();
    let read = world.local("ledger", ledger);
    let accounts = access(read.expression(), "accounts", map);
    let balance = world.call(lookup, vec![world.key(), accounts]);
    let balance_of = world.function("balanceOf", vec![read], world.int, balance);
    let step = world.local("ledger", ledger);
    let peeked = world.call(balance_of, vec![step.expression()]);
    let inserted =
        world.call(insert, vec![world.key(), peeked, access(step.expression(), "accounts", map)]);
    let updates = vec![RecordUpdate::Leaf { label: "accounts".into(), value: inserted }];
    let updated = Box::new(step.expression());
    let body = expression(ExpressionKind::Update { record: updated, updates }, ledger);
    let record = world.function("record", vec![step], ledger, body);
    assert_eq!(world.uses(balance_of, 0), Use::Borrowed);
    assert_eq!(world.place_use(record, 0, &field("accounts")), Use::Linear);
    assert!(world.summaries().borrows(&world.program(), balance_of, 0));
    assert!(!world.summaries().borrows(&world.program(), record, 0));
}

#[test]
fn a_field_the_function_never_reads_is_unused() {
    let mut world = World::new();
    let map = world.map();
    let ledger = world.record(&[("accounts", map), ("rejected", world.int)]);
    let r = world.local("r", ledger);
    let body = access(r.expression(), "rejected", world.int);
    let f = world.function("f", vec![r], world.int, body);
    assert_eq!(world.place_use(f, 0, &field("accounts")), Use::Unused);
}

#[test]
fn an_eager_let_consumes_the_map_on_every_path_after_it() {
    let mut world = World::new();
    let map = world.map();
    let insert = world.insert();
    let m = world.local("m", map);
    let early = world.local("early", map);
    let inserted = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let again = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let chosen = world.conditional(early.expression(), again);
    let body = binding(early, inserted, chosen);
    let f = world.function("f", vec![m], map, body);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_closure_that_captures_a_parameter_shares_it() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let key = world.local("key", world.int);
    let looked_up = world.call(lookup, vec![key.expression(), m.expression()]);
    let lambda = ExpressionKind::Lambda { parameters: vec![key], body: Box::new(looked_up) };
    let closure = expression(lambda, MonotypeId::for_tests());
    let f = world.function("f", vec![m], MonotypeId::for_tests(), closure);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_callback_that_runs_now_and_only_reads_peeks() {
    let mut world = World::new();
    let map = world.map();
    let array = world.array();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let xs = world.local("xs", array);
    let key = world.local("key", world.int);
    let looked_up = world.call(lookup, vec![key.expression(), m.expression()]);
    let lambda = ExpressionKind::Lambda { parameters: vec![key], body: Box::new(looked_up) };
    let callback = expression(lambda, MonotypeId::for_tests());
    let any = world.foreign(&foreign::ARRAY_ANY, vec![callback, xs.expression()]);
    let f = world.function("f", vec![m, xs], world.int, any);
    assert_eq!(world.uses(f, 0), Use::Borrowed);
    assert_eq!(world.uses(f, 1), Use::Borrowed);
}

#[test]
fn functions_that_call_each_other_borrow_together() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let (m, n) = (world.local("m", map), world.local("n", map));
    let f = world.declare("f", vec![m.clone()], world.int);
    let g = world.declare("g", vec![n.clone()], world.int);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let calls_g = world.call(g, vec![m.expression()]);
    let f_body = world.conditional(calls_g, looked_up);
    world.define(f, f_body);
    let calls_f = world.call(f, vec![n.expression()]);
    world.define(g, calls_f);
    assert_eq!(world.uses(f, 0), Use::Borrowed);
    assert_eq!(world.uses(g, 0), Use::Borrowed);
}

#[test]
fn one_function_of_a_cycle_that_answers_the_map_makes_all_of_them_own_it() {
    let mut world = World::new();
    let map = world.map();
    let (m, n) = (world.local("m", map), world.local("n", map));
    let f = world.declare("f", vec![m.clone()], map);
    let g = world.declare("g", vec![n.clone()], map);
    let calls_g = world.call(g, vec![m.expression()]);
    world.define(f, calls_g);
    let calls_f = world.call(f, vec![n.expression()]);
    let g_body = world.conditional(calls_f, n.expression());
    world.define(g, g_body);
    assert_eq!(world.uses(f, 0), Use::Linear);
    assert_eq!(world.uses(g, 0), Use::Linear);
}

#[test]
fn a_parameter_a_tail_call_passes_on_in_its_place_stays_linear() {
    let mut world = World::new();
    let map = world.map();
    let insert = world.insert();
    let m = world.local("m", map);
    let go = world.declare("go", vec![m.clone()], map);
    let inserted = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let again = world.call(go, vec![inserted]);
    let body = world.conditional(m.expression(), again);
    world.define(go, body);
    assert_eq!(world.uses(go, 0), Use::Linear);
}

#[test]
fn a_record_of_more_places_than_a_mask_holds_is_shared() {
    let mut world = World::new();
    let array = world.array();
    let labels: Vec<String> = (0..=PLACE_LIMIT).map(|index| format!("field{index}")).collect();
    let fields: Vec<(&str, MonotypeId)> =
        labels.iter().map(|label| (label.as_str(), array)).collect();
    let wide = world.record(&fields);
    assert_eq!(Layout::of(&world.monotypes, wide), Layout::Overflowing);
    let r = world.local("r", wide);
    let body = access(r.expression(), "field0", array);
    let f = world.function("f", vec![r], array, body);
    assert_eq!(world.place_use(f, 0, &field("field1")), Use::Shared);
}

#[test]
fn a_place_deeper_than_the_limit_is_shared() {
    let mut world = World::new();
    let mut nested = world.map();
    for _ in 0..=DEPTH_LIMIT {
        nested = world.record(&[("inner", nested)]);
    }
    assert_eq!(Layout::of(&world.monotypes, nested), Layout::Overflowing);
    let r = world.local("r", nested);
    let f = world.function("f", vec![r], world.int, world.key());
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_constant_called_with_a_map_shares_it() {
    let mut world = World::new();
    let map = world.map();
    let constant = world.function("constant", vec![], MonotypeId::for_tests(), world.key());
    let m = world.local("m", map);
    let body = world.call(constant, vec![m.expression()]);
    let f = world.function("f", vec![m], world.int, body);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_call_of_another_arity_shares_what_it_passes() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let reads = world.function("reads", vec![m], world.int, looked_up);
    let n = world.local("n", map);
    let body = world.call(reads, vec![n.expression(), world.key()]);
    let f = world.function("f", vec![n], world.int, body);
    assert_eq!(world.uses(reads, 0), Use::Borrowed);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_call_whose_result_runs_later_captures_what_it_is_passed() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let effect = world.monotypes.intern(Monotype::Effect(world.int));
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let later = world.function("later", vec![m], effect, looked_up);
    let n = world.local("n", map);
    let body = world.call(later, vec![n.expression()]);
    let f = world.function("f", vec![n], effect, body);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

#[test]
fn a_map_written_into_a_cell_is_shared() {
    let mut world = World::new();
    let map = world.map();
    let cell = world.monotypes.intern(Monotype::Reference(map));
    let m = world.local("m", map);
    let r = world.local("r", cell);
    let write = world.foreign(&Foreign::ReferenceWrite, vec![m.expression(), r.expression()]);
    let f = world.function("f", vec![m.clone(), r], MonotypeId::for_tests(), write);
    assert_eq!(world.uses(f, 0), Use::Shared);
    let n = world.local("n", map);
    let new = world.foreign(&Foreign::ReferenceNew, vec![n.expression()]);
    let g = world.function("g", vec![n], cell, new);
    assert_eq!(world.uses(g, 0), Use::Shared);
}

#[test]
fn a_cell_holds_no_place_of_its_own() {
    let mut world = World::new();
    let map = world.map();
    let cell = world.monotypes.intern(Monotype::Reference(map));
    assert_eq!(Layout::of(&world.monotypes, cell), Layout::Untracked);
    let r = world.local("r", cell);
    let read = world.foreign(&Foreign::ReferenceRead, vec![r.expression()]);
    let f = world.function("f", vec![r], map, read);
    assert_eq!(world.uses(f, 0), Use::Unused);
}

#[test]
fn a_coercion_that_keeps_the_layout_keeps_the_places() {
    let mut world = World::new();
    let map = world.map();
    let other_map = world.monotypes.intern(Monotype::Object(world.int));
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let reads = world.function("reads", vec![m], world.int, looked_up);
    let n = world.local("n", other_map);
    let coerced = expression(ExpressionKind::Coerce(Box::new(n.expression())), map);
    let body = world.call(reads, vec![coerced]);
    let f = world.function("f", vec![n], world.int, body);
    assert_eq!(world.uses(f, 0), Use::Borrowed);
}

#[test]
fn a_coercion_that_changes_the_layout_shares_the_value() {
    let mut world = World::new();
    let map = world.map();
    let pair = world.record(&[("left", map), ("right", map)]);
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let reads = world.function("reads", vec![m], world.int, looked_up);
    let p = world.local("p", pair);
    let coerced = expression(ExpressionKind::Coerce(Box::new(p.expression())), map);
    let body = world.call(reads, vec![coerced]);
    let f = world.function("f", vec![p], world.int, body);
    assert_eq!(world.uses(f, 0), Use::Shared);
}

/// `insert k (lookup k m) m`: Go computes every argument before the call takes the map.
#[test]
fn a_call_hands_its_locals_on_after_its_other_arguments_read_them() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let insert = world.insert();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let body = world.call(insert, vec![world.key(), looked_up, m.expression()]);
    let f = world.function("f", vec![m], map, body);
    assert_eq!(world.uses(f, 0), Use::Linear);
    let holder = world.record(&[("held", map)]);
    let r = world.local("r", holder);
    let held = |r: &Local| access(r.expression(), "held", map);
    let looked_up = world.call(lookup, vec![world.key(), held(&r)]);
    let body = world.call(insert, vec![world.key(), looked_up, held(&r)]);
    let g = world.function("g", vec![r], map, body);
    assert_eq!(world.place_use(g, 0, &field("held")), Use::Linear);
}

#[test]
fn a_field_a_record_pattern_binds_and_the_function_answers_is_not_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let holder = world.record(&[("held", map)]);
    let r = world.local("r", holder);
    let alias = world.local("alias", map);
    let pattern = record_pattern(&alias, holder);
    let body = world.case(r.expression(), pattern, alias.expression(), map);
    let f = world.function("f", vec![r], map, body);
    assert_eq!(world.place_use(f, 0, &field("held")), Use::Linear);
}

#[test]
fn a_field_a_record_pattern_binds_and_the_function_only_reads_is_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let holder = world.record(&[("held", map)]);
    let lookup = world.lookup();
    let r = world.local("r", holder);
    let alias = world.local("alias", map);
    let pattern = record_pattern(&alias, holder);
    let looked_up = world.call(lookup, vec![world.key(), alias.expression()]);
    let body = world.case(r.expression(), pattern, looked_up, world.int);
    let f = world.function("f", vec![r], world.int, body);
    assert_eq!(world.place_use(f, 0, &field("held")), Use::Borrowed);
}

#[test]
fn a_field_of_a_product_that_a_pattern_binds_and_the_function_answers_is_not_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let pair = world.data("Pair", &[vec![map, world.int]]);
    let p = world.local("p", pair);
    let held = world.local("held", map);
    let pattern = constructor_pattern(&world, pair, 0, vec![variable(&held), wildcard(world.int)]);
    let body = world.case(p.expression(), pattern, held.expression(), map);
    let f = world.function("f", vec![p], map, body);
    let place = Place(vec![Step::Constructor { constructor: 0, field: 0 }]);
    assert_eq!(world.place_use(f, 0, &place), Use::Linear);
}

/// `lookup k (Node l _ _) = lookup k l`: a search that walks down the subtrees it matches.
#[test]
fn a_search_that_walks_down_its_subtrees_borrows_the_tree() {
    let mut world = World::new();
    let tree = world.recursive("Tree");
    let left = world.local("left", tree);
    let t = world.local("t", tree);
    let search = world.declare("search", vec![t.clone()], world.int);
    let node = constructor_pattern(&world, tree, 1, vec![variable(&left), wildcard(tree)]);
    let deeper = world.call(search, vec![left.expression()]);
    let body = world.case(t.expression(), node, deeper, world.int);
    world.define(search, body);
    assert_eq!(world.uses(search, 0), Use::Borrowed);
}

#[test]
fn a_subtree_the_function_answers_is_not_borrowed() {
    let mut world = World::new();
    let tree = world.recursive("Tree");
    let left = world.local("left", tree);
    let t = world.local("t", tree);
    let node = constructor_pattern(&world, tree, 1, vec![variable(&left), wildcard(tree)]);
    let body = world.case(t.expression(), node, left.expression(), tree);
    let f = world.function("leftOf", vec![t], tree, body);
    assert_ne!(world.uses(f, 0), Use::Borrowed);
}

#[test]
fn a_variant_of_a_function_borrows_what_the_function_does() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let reads = world.function("reads", vec![m.clone()], world.int, looked_up.clone());
    let summaries = world.summaries();
    let variant = format!("reads{HASHED}");
    world.function(&variant, vec![m], world.int, looked_up);
    let variant = FunctionId(world.functions.len() as u32 - 1);
    let program = world.program();
    assert!(summaries.borrows(&program, reads, 0));
    assert!(summaries.borrows(&program, variant, 0));
}

#[test]
fn a_variant_named_like_a_function_of_the_analysed_program_borrows_nothing() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let m = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), m.expression()]);
    let variant = format!("reads{HASHED}");
    world.function("reads", vec![m.clone()], world.int, looked_up.clone());
    let named = world.function(&variant, vec![m], world.int, looked_up);
    let summaries = world.summaries();
    assert!(!summaries.borrows(&world.program(), named, 0));
}

#[test]
fn a_function_the_summaries_do_not_know_shares() {
    let mut world = World::new();
    let map = world.map();
    let summaries = world.summaries();
    let m = world.local("m", map);
    let unknown = world.function("unknown", vec![m], world.int, world.key());
    assert_eq!(summaries.parameter_use(&world.program(), unknown, 0, &Place::whole()), Use::Shared);
}

#[test]
fn a_map_operation_kept_as_a_call_does_what_the_table_says() {
    let mut world = World::new();
    let lookup = world.lookup();
    let insert = world.insert();
    let summaries = world.summaries();
    let program = world.program();
    assert!(summaries.borrows(&program, lookup, 1));
    assert_eq!(summaries.parameter_use(&program, insert, 2, &Place::whole()), Use::Linear);
}

fn field(label: &str) -> Place {
    Place(vec![Step::Field(label.into())])
}

/// A program and its types, built a function at a time.
struct World {
    monotypes: Monotypes,
    functions: Vec<Function>,
    operations: FxHashMap<FunctionId, MapOperation>,
    int: MonotypeId,
    next_local: u32,
    file: files::FileId,
    items: la_arena::Arena<()>,
}

impl World {
    fn new() -> World {
        let mut monotypes = Monotypes::default();
        // Expressions whose type nothing looks up have the first type, which holds no place.
        let int = monotypes.intern(Monotype::Int);
        assert_eq!(int, MonotypeId::for_tests());
        let file = files::Files::default().insert("Test.purs", "");
        let functions = vec![];
        let operations = FxHashMap::default();
        World {
            monotypes,
            functions,
            operations,
            int,
            next_local: 0,
            file,
            items: Default::default(),
        }
    }

    fn map(&mut self) -> MonotypeId {
        self.monotypes.intern(Monotype::HashMap(self.int, self.int))
    }

    fn array(&mut self) -> MonotypeId {
        self.monotypes.intern(Monotype::Array(self.int))
    }

    fn record(&mut self, fields: &[(&str, MonotypeId)]) -> MonotypeId {
        let fields =
            fields.iter().map(|&(label, monotype)| RecordField { label: label.into(), monotype });
        self.monotypes.intern(Monotype::Record(fields.collect()))
    }

    fn data_type(&mut self) -> DataType {
        let raw = self.items.alloc(()).into_raw();
        let item = la_arena::Idx::from_raw(raw);
        DataType { file_id: self.file, item, arguments: std::sync::Arc::from([]) }
    }

    /// A data type of the given constructors, each with its fields.
    fn data(&mut self, name: &str, constructors: &[Vec<MonotypeId>]) -> MonotypeId {
        let data = self.data_type();
        let monotype = self.monotypes.intern(Monotype::Data(data.clone()));
        let constructors = constructors.iter().map(|fields| DataConstructor {
            term: None,
            name: name.into(),
            fields: fields.clone(),
            refuted: false,
        });
        self.monotypes.define_constructors_for_tests(data, constructors.collect());
        monotype
    }

    /// `Leaf | Node Tree Tree`.
    fn recursive(&mut self, name: &str) -> MonotypeId {
        let data = self.data_type();
        let monotype = self.monotypes.intern(Monotype::Data(data.clone()));
        let constructor = |fields: Vec<MonotypeId>| DataConstructor {
            term: None,
            name: name.into(),
            fields,
            refuted: false,
        };
        let constructors = vec![constructor(vec![]), constructor(vec![monotype, monotype])];
        self.monotypes.define_constructors_for_tests(data, constructors);
        monotype
    }

    fn local(&mut self, name: &str, monotype: MonotypeId) -> Local {
        Local::fresh(&mut self.next_local, SmolStr::new(name), monotype)
    }

    fn key(&self) -> Expression {
        expression(ExpressionKind::Literal(crate::monomorphic::Literal::Int(1)), self.int)
    }

    fn function(
        &mut self,
        name: &str,
        parameters: Vec<Local>,
        result: MonotypeId,
        body: Expression,
    ) -> FunctionId {
        let id = self.declare(name, parameters, result);
        self.define(id, body);
        id
    }

    fn declare(&mut self, name: &str, parameters: Vec<Local>, result: MonotypeId) -> FunctionId {
        let body = expression(ExpressionKind::Unit, self.int);
        let name = SmolStr::new(name);
        let function = Function { name, origin: None, parameters, result, body, position: None };
        self.functions.push(function);
        FunctionId(self.functions.len() as u32 - 1)
    }

    fn define(&mut self, id: FunctionId, body: Expression) {
        self.functions[id.0 as usize].body = body;
    }

    /// `lookup :: Int -> Map -> Int`, a map operation kept as a call.
    fn lookup(&mut self) -> FunctionId {
        let map = self.map();
        let parameters = vec![self.local("key", self.int), self.local("map", map)];
        let id = self.declare("lookup", parameters, self.int);
        self.operations.insert(id, MapOperation::Lookup);
        id
    }

    /// `insert :: Int -> Int -> Map -> Map`.
    fn insert(&mut self) -> FunctionId {
        let map = self.map();
        let parameters = vec![
            self.local("key", self.int),
            self.local("value", self.int),
            self.local("map", map),
        ];
        let id = self.declare("insert", parameters, map);
        self.operations.insert(id, MapOperation::Insert);
        id
    }

    fn call(&self, id: FunctionId, arguments: Vec<Expression>) -> Expression {
        let result = self.functions[id.0 as usize].result;
        let function = Box::new(expression(ExpressionKind::Function(id), MonotypeId::for_tests()));
        expression(ExpressionKind::Apply { function, arguments }, result)
    }

    fn foreign(&self, foreign: &'static Foreign, arguments: Vec<Expression>) -> Expression {
        expression(ExpressionKind::Foreign { foreign, arguments }, MonotypeId::for_tests())
    }

    fn conditional(&self, then: Expression, otherwise: Expression) -> Expression {
        let monotype = then.monotype;
        let condition = Box::new(self.key());
        let (then, otherwise) = (Box::new(then), Box::new(otherwise));
        expression(ExpressionKind::If { condition, then, otherwise }, monotype)
    }

    fn case(
        &self,
        scrutinee: Expression,
        pattern: Pattern,
        body: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let alternative = Alternative {
            patterns: vec![pattern],
            body: Guarded::Unconditional(body),
            position: None,
        };
        let kind =
            ExpressionKind::Case { scrutinees: vec![scrutinee], alternatives: vec![alternative] };
        expression(kind, monotype)
    }

    fn program(&self) -> Program {
        Program { functions: self.functions.clone(), entry: FunctionId(0) }
    }

    fn summaries(&self) -> Summaries {
        Summaries::analyse(&self.program(), &self.monotypes, &self.operations)
    }

    fn uses(&self, function: FunctionId, position: usize) -> Use {
        self.place_use(function, position, &Place::whole())
    }

    fn place_use(&self, function: FunctionId, position: usize, place: &Place) -> Use {
        self.summaries().parameter_use(&self.program(), function, position, place)
    }
}

fn expression(kind: ExpressionKind, monotype: MonotypeId) -> Expression {
    Expression::new(kind, monotype)
}

fn access(record: Expression, label: &str, monotype: MonotypeId) -> Expression {
    let kind = ExpressionKind::Access { record: Box::new(record), label: label.into() };
    expression(kind, monotype)
}

fn binding(local: Local, value: Expression, body: Expression) -> Expression {
    let monotype = body.monotype;
    let bindings = vec![Binding { local, value }];
    expression(ExpressionKind::Let { bindings, body: Box::new(body) }, monotype)
}

fn variable(local: &Local) -> Pattern {
    Pattern { kind: PatternKind::Variable(local.clone()), monotype: local.monotype }
}

fn wildcard(monotype: MonotypeId) -> Pattern {
    Pattern { kind: PatternKind::Wildcard, monotype }
}

fn record_pattern(alias: &Local, record: MonotypeId) -> Pattern {
    let fields = vec![(SmolStr::new("held"), variable(alias))];
    Pattern { kind: PatternKind::Record(fields), monotype: record }
}

fn constructor_pattern(
    world: &World,
    monotype: MonotypeId,
    constructor: usize,
    arguments: Vec<Pattern>,
) -> Pattern {
    let Monotype::Data(data) = world.monotypes.get(monotype) else {
        unreachable!("invariant violated: a constructor pattern on a type that is no data")
    };
    let kind = PatternKind::Constructor { data: data.clone(), constructor, arguments };
    Pattern { kind, monotype }
}
