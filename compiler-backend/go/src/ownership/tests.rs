//! What functions built by hand do with what they are passed.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use super::owned::Ownership;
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

/// task-scheduler's `dependentsOf task = fromMaybe [] (Map.lookup task project.dependents)`, as the
/// let that names the field the simplifier leaves.
#[test]
fn a_field_looked_up_through_a_let_that_names_it_is_borrowed() {
    let mut world = World::new();
    let map = world.map();
    let project = world.record(&[("dependents", map), ("durations", world.int)]);
    let lookup = world.lookup();
    let read = world.local("project", project);
    let named = world.local("dependents", map);
    let looked_up = world.call(lookup, vec![world.key(), named.expression()]);
    let body = binding(named, access(read.expression(), "dependents", map), looked_up);
    let dependents_of = world.function("dependentsOf", vec![read], world.int, body);
    assert_eq!(world.uses(dependents_of, 0), Use::Borrowed);
    assert!(world.summaries().borrows(&world.program(), dependents_of, 0));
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

/// A cell hands on what is put into it: it is no longer the writer's, and what reads it shares
/// it unless the cell is a loop's state.
#[test]
fn a_map_written_into_a_cell_is_handed_on() {
    let mut world = World::new();
    let map = world.map();
    let cell = world.monotypes.intern(Monotype::Reference(map));
    let m = world.local("m", map);
    let r = world.local("r", cell);
    let write = world.foreign(&Foreign::ReferenceWrite, vec![m.expression(), r.expression()]);
    let f = world.function("f", vec![m.clone(), r], MonotypeId::for_tests(), write);
    assert_eq!(world.uses(f, 0), Use::Linear);
    let n = world.local("n", map);
    let new = world.foreign(&Foreign::ReferenceNew, vec![n.expression()]);
    let g = world.function("g", vec![n], cell, new);
    assert_eq!(world.uses(g, 0), Use::Linear);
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

/// Lifted helpers of different functions may share a name, `go` of two folds: each is known by
/// its own parameters.
#[test]
fn functions_that_share_a_name_are_each_known_by_their_parameters() {
    let mut world = World::new();
    let map = world.map();
    let lookup = world.lookup();
    let read = world.local("m", map);
    let looked_up = world.call(lookup, vec![world.key(), read.expression()]);
    let reads = world.function("go", vec![read.clone()], world.int, looked_up.clone());
    let kept = world.local("m", map);
    let keeps = world.function("go", vec![kept.clone()], map, kept.expression());
    let summaries = world.summaries();
    world.function(&format!("go{HASHED}"), vec![read], world.int, looked_up);
    let variant = FunctionId(world.functions.len() as u32 - 1);
    let program = world.program();
    assert!(summaries.borrows(&program, reads, 0));
    assert_eq!(summaries.parameter_use(&program, keeps, 0, &Place::whole()), Use::Linear);
    assert!(summaries.borrows(&program, variant, 0));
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

/// `check m = if … then Fails else Holds (insert 1 1 m)` reads `m` where it fails, and
/// `step m = case check m of Fails -> insert 2 2 m; Holds n -> n` still has `m` to write there.
#[test]
fn a_check_that_only_reads_where_it_fails_leaves_the_map_to_its_caller_there() {
    let mut world = World::new();
    let map = world.map();
    let outcome = world.data("Outcome", &[vec![], vec![map]]);
    let insert = world.insert();
    let checked = world.local("m", map);
    let written = world.call(insert, vec![world.key(), world.key(), checked.expression()]);
    let holds = construct(&world, outcome, 1, vec![written]);
    let body = world.conditional(construct(&world, outcome, 0, vec![]), holds);
    let check = world.function("check", vec![checked], outcome, body);
    let m = world.local("m", map);
    let n = world.local("n", map);
    let failed = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let alternatives = vec![
        alternative(constructor_pattern(&world, outcome, 0, vec![]), failed),
        alternative(constructor_pattern(&world, outcome, 1, vec![variable(&n)]), n.expression()),
    ];
    let scrutinee = world.call(check, vec![m.expression()]);
    let body = expression(ExpressionKind::Case { scrutinees: vec![scrutinee], alternatives }, map);
    let step = world.function("step", vec![m], map, body);
    assert_eq!(world.summaries().answering(&world.program(), check, 0), [0]);
    assert_eq!(world.uses(step, 0), Use::Linear);
}

/// `check m = let n = insert 1 1 m in if … then Fails else Holds n` has written `m` before it
/// fails, and its caller may not write it again there.
#[test]
fn a_check_that_writes_before_it_fails_shares_the_map_with_its_caller() {
    let mut world = World::new();
    let map = world.map();
    let outcome = world.data("Outcome", &[vec![], vec![map]]);
    let insert = world.insert();
    let checked = world.local("m", map);
    let written = world.local("n", map);
    let inserted = world.call(insert, vec![world.key(), world.key(), checked.expression()]);
    let holds = construct(&world, outcome, 1, vec![written.expression()]);
    let decided = world.conditional(construct(&world, outcome, 0, vec![]), holds);
    let body = binding(written, inserted, decided);
    let check = world.function("check", vec![checked], outcome, body);
    let m = world.local("m", map);
    let n = world.local("n", map);
    let failed = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let alternatives = vec![
        alternative(constructor_pattern(&world, outcome, 0, vec![]), failed),
        alternative(constructor_pattern(&world, outcome, 1, vec![variable(&n)]), n.expression()),
    ];
    let scrutinee = world.call(check, vec![m.expression()]);
    let body = expression(ExpressionKind::Case { scrutinees: vec![scrutinee], alternatives }, map);
    let step = world.function("step", vec![m], map, body);
    assert!(world.summaries().answering(&world.program(), check, 0).is_empty());
    assert_eq!(world.uses(step, 0), Use::Shared);
}

/// `retry m = if … then retry (insert 1 1 m) else Fails` fails after a call that wrote `m`: a
/// recursive function starts from reading its parameter everywhere, and loses that.
#[test]
fn a_recursive_check_that_fails_after_writing_does_not_only_read() {
    let mut world = World::new();
    let map = world.map();
    let outcome = world.data("Outcome", &[vec![], vec![map]]);
    let insert = world.insert();
    let m = world.local("m", map);
    let retry = world.declare("retry", vec![m.clone()], outcome);
    let written = world.call(insert, vec![world.key(), world.key(), m.expression()]);
    let again = world.call(retry, vec![written]);
    let body = world.conditional(again, construct(&world, outcome, 0, vec![]));
    world.define(retry, body);
    assert!(world.summaries().answering(&world.program(), retry, 0).is_empty());
}

fn construct(
    world: &World,
    monotype: MonotypeId,
    constructor: usize,
    arguments: Vec<Expression>,
) -> Expression {
    let Monotype::Data(data) = world.monotypes.get(monotype) else {
        unreachable!("invariant violated: a construction of a type that is no data")
    };
    let kind = ExpressionKind::Construct { data: data.clone(), constructor, arguments };
    expression(kind, monotype)
}

fn alternative(pattern: Pattern, body: Expression) -> Alternative {
    Alternative { patterns: vec![pattern], body: Guarded::Unconditional(body), position: None }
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
        let function = Function {
            name,
            origin: None,
            parameters,
            result,
            body,
            position: None,
            on_first_use: false,
        };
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

// Phase B: which places every caller hands unique, and which writes change them in place.

/// `append xs = snoc xs 1`, every caller passing an array it builds there.
#[test]
fn a_function_every_caller_hands_a_fresh_array_writes_it_in_place() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let append = world.appender(array);
    let body = world.call(append, vec![world.literal(array)]);
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, append)));
}

/// One caller keeps the array it passes, so no caller's array is written: there is one copy of
/// the function, which copies.
#[test]
fn a_function_one_caller_shares_its_array_with_writes_no_callers_array() {
    let mut world = World::new();
    let array = world.array();
    let pair = world.record(&[("appended", array), ("kept", array)]);
    let main = world.declare("main", vec![], pair);
    let append = world.appender(array);
    let fresh = world.call(append, vec![world.literal(array)]);
    let kept = world.local("kept", array);
    let shared = world.call(append, vec![kept.expression()]);
    let fields = vec![("appended".into(), shared), ("kept".into(), kept.expression())];
    let both = expression(ExpressionKind::Record(fields), pair);
    let others = world.function("others", vec![kept], pair, both);
    let calls = world.call(others, vec![world.literal(array)]);
    let body = world.conditional(
        calls,
        expression(
            ExpressionKind::Record(vec![
                ("appended".into(), fresh),
                ("kept".into(), world.literal(array)),
            ]),
            pair,
        ),
    );
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, append)));
}

/// `through ys = ys` answers what it is passed, so its result is fresh where that is.
#[test]
fn a_result_that_hands_its_parameter_on_is_as_fresh_as_the_parameter() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let append = world.appender(array);
    let ys = world.local("ys", array);
    let through = world.function("through", vec![ys.clone()], array, ys.expression());
    let handed = world.call(through, vec![world.literal(array)]);
    let body = world.call(append, vec![handed]);
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, append)));
}

#[test]
fn a_result_that_hands_on_a_kept_parameter_is_shared() {
    let mut world = World::new();
    let array = world.array();
    let pair = world.record(&[("appended", array), ("kept", array)]);
    let main = world.declare("main", vec![], pair);
    let append = world.appender(array);
    let ys = world.local("ys", array);
    let through = world.function("through", vec![ys.clone()], array, ys.expression());
    let kept = world.local("kept", array);
    let handed = world.call(through, vec![kept.expression()]);
    let fields = vec![
        ("appended".into(), world.call(append, vec![handed])),
        ("kept".into(), kept.expression()),
    ];
    let body =
        binding(kept, world.literal(array), expression(ExpressionKind::Record(fields), pair));
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, append)));
}

/// `f xs ys = { appended: snoc xs 1, length: length ys }` called `f a a`: `f` may read `ys`
/// after it appended to `xs`, so the one array it is passed twice is not its alone.
#[test]
fn an_array_passed_to_a_writing_and_a_reading_parameter_of_one_call_is_not_written() {
    let mut world = World::new();
    let array = world.array();
    let result = world.record(&[("appended", array), ("length", world.int)]);
    let main = world.declare("main", vec![], result);
    let xs = world.local("xs", array);
    let ys = world.local("ys", array);
    let appended = world.typed_foreign(&Foreign::Snoc, vec![xs.expression(), world.key()], array);
    let length = world.typed_foreign(
        &Foreign::Operator(foreign::Operator::ArrayLength),
        vec![ys.expression()],
        world.int,
    );
    let fields = vec![("appended".into(), appended), ("length".into(), length)];
    let body = expression(ExpressionKind::Record(fields), result);
    let f = world.function("f", vec![xs, ys], result, body);
    let a = world.local("a", array);
    let call = world.call(f, vec![a.expression(), a.expression()]);
    world.define(main, binding(a, world.literal(array), call));
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, f)));
}

/// `foldl step [] xs` with `step acc x = snoc acc x`: each step gets the only accumulator.
#[test]
fn a_fold_whose_seed_is_fresh_hands_its_step_the_accumulator_unique() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let step = world.step(array);
    let fold = world.fold(step, world.literal(array), array);
    world.define(main, fold);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, step)));
    assert!(ownership.bought_seed(seed(&program, main)).is_empty());
}

/// The seed is read again after the fold, so the fold copies it once before it loops.
#[test]
fn a_fold_whose_seed_is_kept_copies_it_once_before_the_loop() {
    let mut world = World::new();
    let array = world.array();
    let pair = world.record(&[("folded", array), ("kept", array)]);
    let main = world.declare("main", vec![], pair);
    let step = world.step(array);
    let kept = world.local("kept", array);
    let fold = world.fold(step, kept.expression(), array);
    let fields = vec![("folded".into(), fold), ("kept".into(), kept.expression())];
    let body =
        binding(kept, world.literal(array), expression(ExpressionKind::Record(fields), pair));
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, step)));
    let bought = ownership.bought_seed(seed(&program, main));
    assert_eq!(bought.len(), 1);
    assert!(!bought[0].overwritten);
}

/// A step that does not answer a version of its accumulator owns nothing of it.
#[test]
fn a_fold_step_that_answers_something_else_owns_nothing() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let acc = world.local("acc", array);
    let x = world.local("x", world.int);
    let appended =
        world.typed_foreign(&Foreign::Snoc, vec![acc.expression(), x.expression()], array);
    let constant = world.function("constant", vec![], array, world.literal(array));
    let other = world.reference(constant, array);
    let answered = world.conditional(appended, other);
    let step = world.function("step", vec![acc, x], array, answered);
    let fold = world.fold(step, world.literal(array), array);
    world.define(main, fold);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, step)));
}

/// `go xs n = if … then xs else go (snoc xs n) n`, entered with a fresh array: every iteration
/// hands on the only version.
#[test]
fn a_loop_keeps_what_its_first_call_hands_it_through_every_iteration() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let xs = world.local("xs", array);
    let go = world.declare("go", vec![xs.clone()], array);
    let appended = world.typed_foreign(&Foreign::Snoc, vec![xs.expression(), world.key()], array);
    let again = world.call(go, vec![appended]);
    let body = world.conditional(xs.expression(), again);
    world.define(go, body);
    let entered = world.call(go, vec![world.literal(array)]);
    world.define(main, entered);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, go)));
}

/// Two functions that call each other in tail position own a place only together: one that
/// hands the other a shared version leaves both writing copies.
#[test]
fn functions_that_tail_call_each_other_own_a_place_only_together() {
    for shares in [false, true] {
        let mut world = World::new();
        let array = world.array();
        let main = world.declare("main", vec![], array);
        let (xs, ys) = (world.local("xs", array), world.local("ys", array));
        let even = world.declare("even", vec![xs.clone()], array);
        let odd = world.declare("odd", vec![ys.clone()], array);
        let appended =
            world.typed_foreign(&Foreign::Snoc, vec![xs.expression(), world.key()], array);
        let even_body = world.conditional(appended, world.call(odd, vec![xs.expression()]));
        world.define(even, even_body);
        let constant = world.function("constant", vec![], array, world.literal(array));
        let handed = match shares {
            true => world.reference(constant, array),
            false => ys.expression(),
        };
        let odd_body = world.conditional(ys.expression(), world.call(even, vec![handed]));
        world.define(odd, odd_body);
        let entered = world.call(even, vec![world.literal(array)]);
        world.define(main, entered);
        let program = world.program();
        let ownership = Ownership::analyse(&program, &world.monotypes);
        assert_eq!(ownership.writes_in_place(snoc_operand(&program, even)), !shares);
    }
}

#[test]
fn a_record_of_more_places_than_a_mask_holds_owns_none_of_them() {
    let mut world = World::new();
    let array = world.array();
    let labels: Vec<String> = (0..=PLACE_LIMIT).map(|index| format!("field{index}")).collect();
    let fields: Vec<(&str, MonotypeId)> =
        labels.iter().map(|label| (label.as_str(), array)).collect();
    let wide = world.record(&fields);
    let main = world.declare("main", vec![], array);
    let r = world.local("r", wide);
    let field = access(r.expression(), "field0", array);
    let appended = world.typed_foreign(&Foreign::Snoc, vec![field, world.key()], array);
    let f = world.function("f", vec![r], array, appended);
    let built = labels.iter().map(|label| (SmolStr::new(label), world.literal(array))).collect();
    let body = world.call(f, vec![expression(ExpressionKind::Record(built), wide)]);
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, f)));
}

/// `r <- new [1]; for_ [1] \x -> do s <- read r; write (snoc s x) r`: each read is written
/// over before the next, so the cell is a loop's state and every step's read the only version.
#[test]
fn a_cell_read_then_written_each_time_round_hands_its_reads_the_only_state() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], world.int);
    let body = world.cell_loop(array, |world, cell, s, x| {
        let appended = world.typed_foreign(&Foreign::Snoc, vec![s.expression(), x], array);
        let write = world.foreign(&Foreign::ReferenceWrite, vec![appended, cell]);
        world.read_into(s, write)
    });
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(snoc_operand(&program, main)));
}

/// A second read before the write sees the version the first one changes.
#[test]
fn a_cell_read_twice_before_it_is_written_shares_what_it_holds() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], world.int);
    let body = world.cell_loop(array, |world, cell, s, x| {
        let t = world.local("t", array);
        let appended = world.typed_foreign(&Foreign::Snoc, vec![s.expression(), x], array);
        let write = world.foreign(&Foreign::ReferenceWrite, vec![appended, cell.clone()]);
        let kept = world.read_into(t, write);
        world.read_into(s, kept)
    });
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, main)));
}

/// A step that writes the cell only on one branch leaves what it changed there on the other,
/// where the next step reads it again.
#[test]
fn a_cell_written_on_one_branch_only_shares_what_it_holds() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], world.int);
    let body = world.cell_loop(array, |world, cell, s, x| {
        let appended = world.typed_foreign(&Foreign::Snoc, vec![s.expression(), x], array);
        let write = world.foreign(&Foreign::ReferenceWrite, vec![appended, cell]);
        let nothing = expression(ExpressionKind::EffectPure(Box::new(world.key())), world.int);
        let sometimes = world.conditional(write, nothing);
        world.read_into(s, sometimes)
    });
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, main)));
}

/// `modify (\s -> { state: snoc s x, value: unit }) r` reads and writes at once.
#[test]
fn a_cell_modified_hands_its_lambda_the_only_state() {
    for answered in [false, true] {
        let mut world = World::new();
        let array = world.array();
        let main = world.declare("main", vec![], world.int);
        let body = world.cell_loop(array, |world, cell, s, x| {
            let appended = world.typed_foreign(&Foreign::Snoc, vec![s.expression(), x], array);
            let value = match answered {
                true => s.expression(),
                false => world.key(),
            };
            let result = world.record(&[("state", array), ("value", value.monotype)]);
            let fields = vec![("state".into(), appended), ("value".into(), value)];
            let answer = expression(ExpressionKind::Record(fields), result);
            let lambda = ExpressionKind::Lambda { parameters: vec![s], body: Box::new(answer) };
            let lambda = expression(lambda, MonotypeId::for_tests());
            world.foreign(&Foreign::ReferenceModify, vec![lambda, cell])
        });
        world.define(main, body);
        let program = world.program();
        let ownership = Ownership::analyse(&program, &world.monotypes);
        assert_eq!(ownership.writes_in_place(snoc_operand(&program, main)), !answered);
    }
}

/// A cell the body hands on may be read anywhere.
#[test]
fn a_cell_handed_on_is_no_loop_state() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], world.int);
    let body = world.cell_loop(array, |world, cell, s, x| {
        let appended = world.typed_foreign(&Foreign::Snoc, vec![s.expression(), x], array);
        let write = world.foreign(&Foreign::ReferenceWrite, vec![appended, cell.clone()]);
        let handed = world.foreign(&Foreign::ReferenceWrite, vec![cell.clone(), cell]);
        let unit = world.local("unit", world.int);
        let both = world.bind(unit, write, handed);
        world.read_into(s, both)
    });
    world.define(main, body);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, main)));
}

impl World {
    /// `r <- new [1]; for_ [1] \x -> step`, with `step` built from the cell, a local `s` for
    /// what the cell holds and the element.
    fn cell_loop(
        &mut self,
        array: MonotypeId,
        step: impl FnOnce(&mut World, Expression, Local, Expression) -> Expression,
    ) -> Expression {
        let reference = self.monotypes.intern(Monotype::Reference(array));
        let cell = self.local("r", reference);
        let s = self.local("s", array);
        let x = self.local("x", self.int);
        let body = step(self, cell.expression(), s, x.expression());
        let each = ExpressionKind::EffectEach {
            array: Box::new(self.literal(array)),
            element: x,
            body: Box::new(body),
            results: crate::monomorphic::Results::Discarded,
        };
        let each = expression(each, self.int);
        let new = self.foreign(&Foreign::ReferenceNew, vec![self.literal(array)]);
        self.bind(cell, new, each)
    }

    /// `s <- read r; body`, reading the cell the body's first write writes.
    fn read_into(&self, s: Local, body: Expression) -> Expression {
        let cell = find_cell(&body).expect("invariant violated: the body uses the cell");
        let read = self.foreign(&Foreign::ReferenceRead, vec![cell]);
        self.bind(s, read, body)
    }

    fn bind(&self, local: Local, action: Expression, body: Expression) -> Expression {
        let monotype = body.monotype;
        let bound =
            ExpressionKind::EffectBind { action: Box::new(action), local, body: Box::new(body) };
        expression(bound, monotype)
    }
}

/// The cell a write or a modification writes.
fn find_cell(expression: &Expression) -> Option<Expression> {
    if let ExpressionKind::Foreign { foreign, arguments } = &expression.kind
        && matches!(foreign, Foreign::ReferenceWrite | Foreign::ReferenceModify)
    {
        return arguments.get(1).cloned();
    }
    let mut found = None;
    crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
        if found.is_none() {
            found = find_cell(child);
        }
    });
    found
}

impl World {
    /// `append xs = snoc xs 1`.
    fn appender(&mut self, array: MonotypeId) -> FunctionId {
        let xs = self.local("xs", array);
        let appended = self.typed_foreign(&Foreign::Snoc, vec![xs.expression(), self.key()], array);
        self.function("append", vec![xs], array, appended)
    }

    /// `step acc x = snoc acc x`.
    fn step(&mut self, array: MonotypeId) -> FunctionId {
        let acc = self.local("acc", array);
        let x = self.local("x", self.int);
        let appended =
            self.typed_foreign(&Foreign::Snoc, vec![acc.expression(), x.expression()], array);
        self.function("step", vec![acc, x], array, appended)
    }

    /// `foldl step seed [1]`.
    fn fold(&self, step: FunctionId, seed: Expression, array: MonotypeId) -> Expression {
        let step = self.reference(step, MonotypeId::for_tests());
        let elements = expression(ExpressionKind::Array(vec![self.key()]), array);
        self.typed_foreign(&foreign::ARRAY_FOLD, vec![step, seed, elements], array)
    }

    fn literal(&self, array: MonotypeId) -> Expression {
        expression(ExpressionKind::Array(vec![self.key()]), array)
    }

    fn reference(&self, function: FunctionId, monotype: MonotypeId) -> Expression {
        expression(ExpressionKind::Function(function), monotype)
    }

    fn typed_foreign(
        &self,
        foreign: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        expression(ExpressionKind::Foreign { foreign, arguments }, monotype)
    }
}

/// The array the first `snoc` in a function's body appends to.
fn snoc_operand(program: &Program, function: FunctionId) -> &Expression {
    let mut found = None;
    find(
        &program.function(function).body,
        &mut |expression| match &expression.kind {
            ExpressionKind::Foreign { foreign: Foreign::Snoc, arguments } => Some(&arguments[0]),
            _ => None,
        },
        &mut found,
    );
    found.expect("invariant violated: the function appends")
}

/// The seed of the first fold in a function's body.
fn seed(program: &Program, function: FunctionId) -> &Expression {
    let mut found = None;
    find(
        &program.function(function).body,
        &mut |expression| match &expression.kind {
            ExpressionKind::Foreign { foreign, arguments }
                if foreign.calls(foreign::ARRAY_FOLD) =>
            {
                Some(&arguments[1])
            }
            _ => None,
        },
        &mut found,
    );
    found.expect("invariant violated: the function folds")
}

fn find<'e>(
    expression: &'e Expression,
    wanted: &mut impl FnMut(&'e Expression) -> Option<&'e Expression>,
    found: &mut Option<&'e Expression>,
) {
    if found.is_some() {
        return;
    }
    if let Some(hit) = wanted(expression) {
        *found = Some(hit);
        return;
    }
    crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
        find(child, wanted, found)
    });
}

/// `foldl (step table) seed xs` hands `table` to every step: it is no version of its own.
#[test]
fn a_fold_step_owns_none_of_the_first_arguments_it_is_applied_to() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let table = world.local("table", array);
    let acc = world.local("acc", array);
    let x = world.local("x", world.int);
    let written =
        world.typed_foreign(&Foreign::Snoc, vec![table.expression(), x.expression()], array);
    let step = world.function("step", vec![table, acc, x], array, written);
    let function = Box::new(world.reference(step, MonotypeId::for_tests()));
    let applied = vec![world.literal(array)];
    let partial =
        expression(ExpressionKind::Apply { function, arguments: applied }, MonotypeId::for_tests());
    let elements = expression(ExpressionKind::Array(vec![world.key(), world.key()]), array);
    let fold = world.typed_foreign(
        &foreign::ARRAY_FOLD,
        vec![partial, world.literal(array), elements],
        array,
    );
    world.define(main, fold);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(snoc_operand(&program, step)));
}

// Stacks kept newest last (emit/stacks.rs): a pop keeps the stack it pops.

/// `push stack = [1] <> pop stack`, as stacks write it, every caller passing a fresh array.
#[test]
fn a_push_onto_the_pop_of_an_owned_stack_writes_in_place() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let stack = world.local("stack", array);
    let popped = world.typed_foreign(&Foreign::PopStack, vec![stack.expression()], array);
    let pushed =
        world.typed_foreign(&foreign::ARRAY_APPEND, vec![popped, world.literal(array)], array);
    let push = world.function("push", vec![stack], array, pushed);
    world.define(main, world.call(push, vec![world.literal(array)]));
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(ownership.writes_in_place(pushed_operand(&program, push)));
}

/// `push stack = { pushed: [1] <> pop stack, kept: stack }`: the push would write over the
/// element of the stack it keeps.
#[test]
fn a_push_onto_the_pop_of_a_stack_kept_whole_copies() {
    let mut world = World::new();
    let array = world.array();
    let both = world.record(&[("pushed", array), ("kept", array)]);
    let main = world.declare("main", vec![], both);
    let stack = world.local("stack", array);
    let popped = world.typed_foreign(&Foreign::PopStack, vec![stack.expression()], array);
    let pushed =
        world.typed_foreign(&foreign::ARRAY_APPEND, vec![popped, world.literal(array)], array);
    let fields = vec![("pushed".into(), pushed), ("kept".into(), stack.expression())];
    let body = expression(ExpressionKind::Record(fields), both);
    let push = world.function("push", vec![stack], both, body);
    world.define(main, world.call(push, vec![world.literal(array)]));
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    assert!(!ownership.writes_in_place(pushed_operand(&program, push)));
}

/// A stack turned round where it leaves its web is turned in place when nothing else holds it.
#[test]
fn a_fresh_stack_is_turned_round_in_place() {
    let mut world = World::new();
    let array = world.array();
    let main = world.declare("main", vec![], array);
    let turned = world.typed_foreign(&Foreign::TurnRound, vec![world.literal(array)], array);
    world.define(main, turned);
    let program = world.program();
    let ownership = Ownership::analyse(&program, &world.monotypes);
    let ExpressionKind::Foreign { arguments, .. } = &program.function(main).body.kind else {
        unreachable!("invariant violated: main turns the stack round")
    };
    assert!(ownership.writes_in_place(&arguments[0]));
}

/// The stack the first append in a function's body appends to.
fn pushed_operand(program: &Program, function: FunctionId) -> &Expression {
    let mut found = None;
    find(
        &program.function(function).body,
        &mut |expression| match &expression.kind {
            ExpressionKind::Foreign { foreign, arguments }
                if foreign.calls(foreign::ARRAY_APPEND) =>
            {
                Some(&arguments[0])
            }
            _ => None,
        },
        &mut found,
    );
    found.expect("invariant violated: the function appends")
}
