//! Inlining and local rewrites over the monomorphic tree. Specialization leaves
//! long chains of tiny functions behind (class members delegating to other
//! members and foreign imports); inlining them exposes the effect primitives and
//! operators that code generation turns into plain Go.

use std::sync::OnceLock;
use std::sync::atomic::{AtomicUsize, Ordering};

use rayon::prelude::*;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::foreign::{Boundary, CODE_UNIT_CONTAINS, Foreign, LineCoverage, STRING_REPLACE_ALL};
use crate::graph::strongly_connected;
use crate::monomorphic::traversal::{
    for_each_binder_mut, for_each_child, for_each_child_mut, free_locals, prune_unreachable,
    reference_graph, visit,
};
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Function, FunctionId, FunctionSpelling,
    Guard, Guarded, GuardedBranch, Literal, Local, LocalId, PATTERN_MATCH_FAILURE, Pattern,
    PatternKind, Program, RecordUpdate, Results, SourcePosition,
};
use crate::monotype::{AskingAs, Monotype, MonotypeId, Monotypes};
use crate::naming::{is_vague, is_vaguely_spelled};
use crate::purity::{
    KnownFunctions, can_fail, captures_free, captures_reference, does_no_work, is_cheap,
    is_deferrable, is_discardable, is_foreign_wrapper, is_recursive_group, is_trivial,
    is_within_size, mentions_any, occurrences_up_to, only_called, runs_any_effect, runs_effect,
    size,
};
use crate::suspension::Suspension;
use smol_str::SmolStr;

use self::coverage::{binds_only, decided_guards, reachable};
use self::fold::shares_branch_with_next;
use self::lengths::count_lengths_at_source;
use self::program::{
    Copy, Evaluated, Finished, HandedOn, LocalFacts, LocalIds, Made, Remembered, Whole,
};
use self::record::updated_record;
use self::renumber::{LocalNumbering, Renumbering};
use self::settling::SideBySide;

pub(crate) mod accumulators;
mod argonaut;
mod arguments;
mod arity_raising;
mod branch_consumers;
mod call_patterns;
mod choice;
mod closed_values;
mod coerced;
mod constants;
mod continuations;
mod continued_folds;
mod coverage;
mod debug;
mod direct_style;
mod effects;
mod evaluation;
mod find;
mod fold;
mod iterated;
mod lazy_fusion;
mod lengths;
mod list_pipelines;
mod object;
mod population_count;
mod program;
mod record;
mod record_views;
mod reductions;
mod rename;
mod renumber;
mod schedule;
mod settling;
mod shared_calls;
mod short_circuit;
mod sink;
pub(crate) mod spread;
mod tail_choices;
mod thaw;
mod three_way;
mod trampolines;
mod traversals;
mod uncons;
mod unpack;
mod views;
mod workers;
mod writers;

const INLINE_SIZE: usize = 40;

const OWN_FUNCTION_SIZE: usize = 120;

const FEW_CALLS: usize = 4;

const FEW_CALLS_INLINE_SIZE: usize = 64;

/// The size of a function that returns a closure copied to each of its calls.
const CLOSURE_RESULT_SIZE: usize = 160;

/// The size of a local helper that is copied to each of its calls whatever it works on.
const TINY_HELPER: usize = 12;

/// The size of a loop body a function is still inlined with at more than one call.
const COPIED_LOOP_BODY: usize = 8;

/// The names simplification and specialization give the values they introduce.
const MADE_UP_NAMES: &[&str] = &["argument", "binding", "element", "field", "scrutinee", "value"];
const INLINE_FUEL: usize = 2_000;

/// What a simplification is asked to do besides simplifying: the lines to attribute code to, and
/// whether it may thaw fresh arrays in place.
pub struct Settings {
    pub coverage: Option<LineCoverage>,
    pub writes: crate::ownership::Writes,
    /// Whether closed Int and Boolean expressions are worked out at compile time.
    pub evaluate_closed_scalars: bool,
    pub fold_list_pipelines: bool,
    pub lift_closed_values: bool,
    /// Whether functions are copied for the known arguments their calls pass.
    pub specialize_calls: bool,
    /// With a directive before every statement, the functions whose inlined code names its own
    /// lines; the code inlined from any other names the line of its call.
    pub keeping_lines: Option<FxHashSet<FunctionId>>,
}

pub fn simplify(
    program: Program,
    monotypes: &mut Monotypes,
    next_local: u32,
    thunk_parameters: FxHashSet<LocalId>,
    settings: Settings,
    calls_kept: &FxHashSet<FunctionId>,
    tree_operations: &FxHashSet<FunctionId>,
) -> Program {
    let suspension = Suspension::analyse(&program, monotypes);
    let trampolines = trampolines::Trampolines::find(&program.functions, monotypes);
    let Settings {
        coverage,
        writes,
        evaluate_closed_scalars,
        fold_list_pipelines,
        lift_closed_values,
        specialize_calls,
        keeping_lines,
    } = settings;
    let Program { functions, entry } = program;
    let entry_file = functions[entry.0 as usize].origin;
    let entry_file = entry_file.filter(|_| coverage == Some(LineCoverage::Every));
    let references = reference_graph(&functions);
    let components = strongly_connected(&references);
    let terminating_locals = terminating_locals(&functions, tree_operations);
    monotypes.share_interning();
    let threads = rayon::current_num_threads();
    let described = program::Described {
        entry,
        monotypes,
        calls_kept,
        tree_operations,
        writes,
        specialize_calls,
        keeping_lines,
        entry_file,
        suspension,
        trampolines: &trampolines,
        thunk_parameters,
        terminating_locals,
        next_local,
        threads,
    };
    // Settling the program, after the last component, ranks positions as that component's last
    // function did.
    let last_home = components.last().and_then(|component| component.last());
    let last_home =
        last_home.and_then(|&last| functions[last].origin).filter(|_| entry_file.is_some());
    let mut whole = Whole::new(described, &functions, &components, &references);
    whole.schedule.give(&components, functions);
    schedule::run_all(&whole, threads, &simplify_component);
    let settled = settle_program(whole, last_home);
    let Settled { mut functions, locals, copies, spellings } = settled;
    let types = monotypes.settle_shared();
    for (name, spelling) in spellings {
        monotypes.function_spellings.entry(name).or_insert(spelling);
    }
    let originals = (functions.len() - copies.len()) as u32;
    let renumbering = Renumbering { locals, types, originals, copies };
    let mut next_local = renumbering.locals.next;
    if !renumbering.changes_nothing() {
        functions.par_iter_mut().for_each(|function| renumbering.function(function));
        functions = in_settled_order(functions, &renumbering);
    }
    if evaluate_closed_scalars {
        evaluation::evaluate_closed_scalars(&mut functions, monotypes);
    }
    if fold_list_pipelines {
        list_pipelines::fold_list_pipelines_over_arrays(&mut functions, monotypes, &mut next_local);
    }
    workers::call_instantiation_workers(&mut functions, monotypes, &mut next_local);
    writers::accumulate_written_values(&mut functions, monotypes, &mut next_local, &trampolines);
    direct_style::answer_continuations_directly(
        &mut functions,
        monotypes,
        &mut next_local,
        &trampolines,
    );
    if lift_closed_values {
        closed_values::lift_closed_values(&mut functions, entry, monotypes);
    }
    lazy_fusion::force_deferred_values_where_forced(&mut functions);
    arity_raising::take_answered_lambdas_parameter(&mut functions, monotypes, &mut next_local, 0);
    let mut program = Program { functions, entry };
    if coverage == Some(LineCoverage::Every) {
        crate::call_sites::attribute_inlined_code_to_call_sites(&mut program);
    }
    let given = program.functions.len();
    let (mut program, mut next_local) =
        crate::lift::lift_local_functions(program, monotypes, next_local);
    // A lifted local function, such as a `MonadRec` step's `go`, can answer lambdas too.
    let lifted = &mut program.functions;
    arity_raising::take_answered_lambdas_parameter(lifted, monotypes, &mut next_local, given);
    trampolines.bounce_recursions(&mut program.functions, monotypes, &mut next_local);
    let program = prune(program.functions, entry);
    tail_choices::branch_tail_calls(program)
}

/// Simplifies the functions of one component, its callees' already simplified: each is
/// expanded to take the arguments its definition implies, simplified, and made to take the
/// parameters of the lambdas it answers with.
fn simplify_component(whole: &Whole, work: u32) {
    let _asking = AskingAs::work(work);
    let members = whole.schedule.take(work);
    let singleton = members.len() == 1;
    let members = members.into_iter().map(|(index, function)| Member {
        id: FunctionId(index as u32),
        size: size(&function.body),
        recursive: whole.recursive[index],
        parameter_count: function.parameters.len(),
        function: Some(function),
    });
    let mut simplifier = Simplifier::new(whole, work, View::Component(members.collect()));
    let count = simplifier.functions.members().len();
    for position in 0..count {
        let member = &mut simplifier.functions.members()[position];
        let id = member.id;
        let mut current =
            member.function.take().expect("invariant violated: function simplified twice");
        simplifier.source_ranks.home = current.origin.filter(|_| whole.entry_file.is_some());
        simplifier.fuel = INLINE_FUEL;
        current = simplifier.eta_expand(current);
        simplifier.functions.members()[position].parameter_count = current.parameters.len();
        current.body = simplifier.expression(current.body);
        if singleton
            && simplifier.functions.members()[position].recursive
            && let Some(counted) =
                population_count::population_count(&current, id, simplifier.monotypes)
        {
            current.body = counted;
            simplifier.functions.members()[position].recursive = false;
        }
        current = simplifier.absorb_lambdas(current);
        simplifier.functions.members()[position].parameter_count = current.parameters.len();
        simplifier.adopt_names(&mut current);
        let member = &mut simplifier.functions.members()[position];
        member.size = size(&current.body);
        member.function = Some(current);
    }
    simplifier.publish();
}

/// The program once every component is simplified: its functions, the program's before the copies
/// made of them, with how their ids settle.
struct Settled {
    functions: Vec<Function>,
    locals: LocalNumbering,
    /// The id each copy settles at, by the id it was made with less the number of the program's
    /// functions.
    copies: Vec<FunctionId>,
    spellings: Vec<(SmolStr, FunctionSpelling)>,
}

/// Settles what the simplification of one function left for the whole program to decide, one
/// function after another in the order one thread simplified them: records take their final
/// field order, lets sink to their uses, and repeated calls are shared.
fn settle_program(mut whole: Whole, last_home: Option<files::FileId>) -> Settled {
    let originals = whole.originals as usize;
    let mut facts = LocalFacts::default();
    for noted in &mut whole.facts {
        facts.absorb(noted.take().unwrap_or_default());
    }
    let finished = std::mem::take(&mut whole.finished).into_iter().map(|finished| {
        finished.into_inner().expect("invariant violated: every component is simplified")
    });
    let mut settling = Settling::default();
    for Finished { function, size, recursive } in finished {
        settling.push(function, size, recursive);
    }
    let mut made = vec![];
    for index in 0..whole.copies.count() {
        let copy =
            whole.copies.get_mut(index).expect("invariant violated: copies are made in order");
        let function = copy.function.take();
        let function = function.expect("invariant violated: a copy is simplified once made");
        made.push(copy.made);
        settling.uses.push(copy.uses);
        settling.push(function, *copy.size.get_mut(), copy.recursive);
    }
    let mut copies_in_order: Vec<usize> = (0..made.len()).collect();
    copies_in_order.sort_by_key(|&copy| made[copy]);
    let mut copies = vec![FunctionId(0); made.len()];
    for (rank, &copy) in copies_in_order.iter().enumerate() {
        copies[copy] = FunctionId((originals + rank) as u32);
    }
    settling.uses.splice(0..0, whole.uses.iter().copied());
    let work = whole.facts.len() as u32 - 1;
    let order = (0..originals).chain(copies_in_order.iter().map(|&copy| originals + copy));
    let (functions, locals_taken) = match whole.alone {
        true => settle_in_order(&whole, settling, facts, order, last_home),
        false => {
            let side = SideBySide::new(settling, order.collect(), facts);
            let settle = |simplifier: &mut Simplifier, function: &mut Function| {
                simplifier.source_ranks.home = last_home;
                simplifier.settle_function(function);
            };
            let settled = side.settle_all(&whole, rayon::current_num_threads(), &settle);
            let (start, _) = whole.locals.range(work);
            let taken = [(start, 0)].into_iter().chain(settled.taken);
            (settled.functions, taken.collect())
        }
    };
    let mut taken: Vec<Vec<(u32, u32)>> = whole.taken.iter_mut().map(take_ranges).collect();
    *taken.last_mut().expect("invariant violated: settling is a piece of work") = locals_taken;
    let (first, stride) = whole.locals.layout();
    let locals = LocalNumbering::new(first, stride, &taken, whole.locals.in_order());
    Settled { functions, locals, copies, spellings: whole.take_spellings() }
}

/// Settles the functions one after another in `order`: the settled functions, by index, with the
/// ids taken for their locals.
fn settle_in_order(
    whole: &Whole,
    settling: Settling,
    facts: LocalFacts,
    order: impl Iterator<Item = usize>,
    last_home: Option<files::FileId>,
) -> (Vec<Function>, Vec<(u32, u32)>) {
    let work = whole.facts.len() as u32 - 1;
    let _asking = AskingAs::work(work);
    let mut simplifier = Simplifier::new(whole, work, View::Settling(settling));
    if !whole.alone {
        simplifier.absorb(facts);
    }
    simplifier.source_ranks.home = last_home;
    for index in order {
        simplifier.settle(index);
    }
    let locals_taken = std::mem::take(&mut simplifier.locals.taken);
    let View::Settling(settling) = simplifier.functions.view else {
        unreachable!("invariant violated: the program settles as a whole")
    };
    let functions = settling
        .functions
        .into_iter()
        .map(|function| function.expect("invariant violated: function lost during simplification"));
    (functions.collect(), locals_taken)
}

fn take_ranges(taken: &mut OnceLock<Vec<(u32, u32)>>) -> Vec<(u32, u32)> {
    taken.take().unwrap_or_default()
}

/// The functions in the order of their settled ids: the program's, then the copies.
fn in_settled_order(functions: Vec<Function>, renumbering: &Renumbering) -> Vec<Function> {
    let originals = renumbering.originals as usize;
    let mut settled: Vec<Option<Function>> = (0..functions.len()).map(|_| None).collect();
    for (index, function) in functions.into_iter().enumerate() {
        let id = match index.checked_sub(originals) {
            Some(copy) => renumbering.copies[copy].0 as usize,
            None => index,
        };
        settled[id] = Some(function);
    }
    let settled = settled.into_iter().map(|function| {
        function.expect("invariant violated: every function settles at an id of its own")
    });
    settled.collect()
}

struct Simplifier<'m> {
    whole: &'m Whole<'m>,
    /// The piece of work this simplifier does: the component it simplifies, or the settling of
    /// the whole program after the last.
    work: u32,
    functions: Functions<'m>,
    entry: FunctionId,
    locals: LocalIds,
    /// How many copies and names of copies the work made.
    made: u32,
    /// The copies the work made, in the order it made them.
    made_copies: Vec<FunctionId>,
    /// The functions whose remembered calls the work may read: every earlier piece of work that
    /// could ask about them finished.
    turns: Turns<'m>,
    fuel: usize,
    monotypes: &'m Monotypes,
    record_orders: FxHashMap<LocalId, Vec<SmolStr>>,
    /// Records bound by an update or a coercion, which a coercion that widens them again
    /// reads through.
    narrowed_records: FxHashMap<LocalId, Expression>,
    record_views: FxHashMap<LocalId, Expression>,
    view_fields: FxHashSet<LocalId>,
    records_settled: bool,
    unsafely_effectful_locals: FxHashSet<LocalId>,
    /// The parameters of the lambdas the source writes as thunks, `\_ -> later`: what their
    /// bodies build waits for the thunk to be called, so it stays inside them unless it is free.
    /// These are the ones this work found; the program's are in [`Whole::thunk_parameters`].
    thunk_parameters: FxHashSet<LocalId>,
    /// The local functions of the operations of [`Whole::tree_operations`] that this work copied,
    /// whose recursion ends for the same reason the operations' does.
    terminating_locals: FxHashSet<LocalId>,
    /// The names that locals take over from the aliases substituted for them: `argv <- args`
    /// binds `argv` to what `args` names after its type, `array`, and the Go variable is `argv`.
    names: FxHashMap<LocalId, AdoptedName>,
    /// Whether the names other work noted are out of sight, as they are while a copy is
    /// simplified.
    names_apart: bool,
    copies: FxHashSet<LocalId>,
    forwarded: FxHashMap<LocalId, LocalId>,
    /// The locals bound to a constructor applied to trivial arguments, which a call pattern or a
    /// match sees through.
    constructions: FxHashMap<LocalId, Expression>,
    /// The locals bound to the appender a traversal threads: `append values x` is `snoc values x`,
    /// which a loop that owns the values extends in place.
    appenders: FxHashSet<LocalId>,
    /// Whether the call being simplified is an element of an array literal, whose value is
    /// stored rather than taken apart.
    stores_built: bool,
    recursive_scopes: Vec<LocalId>,
    source_ranks: SourceRanks,
    inlined_lines: Option<InlinedLines<'m>>,
}

/// The functions a simplifier sees as they stand.
enum View<'m> {
    /// The members of the component being simplified; every other function it sees finished.
    Component(Vec<Member>),
    /// Every function of the program, settled one after another.
    Settling(Settling),
    /// Every function of the program, this one settling beside the others.
    Beside(settling::Beside<'m>),
}

struct Member {
    id: FunctionId,
    /// The function, unless it is being simplified.
    function: Option<Function>,
    size: usize,
    recursive: bool,
    parameter_count: usize,
}

#[derive(Default)]
struct Settling {
    functions: Vec<Option<Function>>,
    sizes: Vec<usize>,
    recursive: Vec<bool>,
    uses: Vec<usize>,
    parameter_counts: Vec<usize>,
}

impl Settling {
    fn push(&mut self, function: Function, size: usize, recursive: bool) {
        self.parameter_counts.push(function.parameters.len());
        self.functions.push(Some(function));
        self.sizes.push(size);
        self.recursive.push(recursive);
    }
}

/// Which lines inlined code names, with a directive before every statement: see
/// [`crate::helper_lines`].
struct InlinedLines<'m> {
    /// The functions whose inlined code names its own lines.
    keeping: &'m FxHashSet<FunctionId>,
    /// Where the choices are written that stay where they are written in place of the
    /// expression they were simplified from: the one an inlined function that keeps its lines
    /// starts with, and the alternative a test of a dependency's chooses. These are the ones this
    /// work found; earlier work's are in [`Whole`].
    choices: FxHashSet<SourcePosition>,
}

struct SourceRanks {
    entry: Option<files::FileId>,
    home: Option<files::FileId>,
}

impl SourceRanks {
    fn rank(&self, position: Option<SourcePosition>) -> u8 {
        let Some(position) = position else { return 0 };
        if Some(position.file) == self.entry {
            2
        } else if Some(position.file) == self.home {
            1
        } else {
            0
        }
    }

    fn outranks(&self, position: Option<SourcePosition>, other: Option<SourcePosition>) -> bool {
        self.rank(position) > self.rank(other)
    }

    fn ranks_any(&self) -> bool {
        self.entry.is_some()
    }
}

#[derive(Debug, Clone)]
struct AdoptedName {
    name: SmolStr,
    written_here: bool,
}

impl<'m> Simplifier<'m> {
    fn new(whole: &'m Whole<'m>, work: u32, view: View<'m>) -> Simplifier<'m> {
        let inlined_lines = whole
            .keeping_lines
            .as_ref()
            .map(|keeping| InlinedLines { keeping, choices: FxHashSet::default() });
        let mut simplifier = Simplifier {
            whole,
            work,
            functions: Functions { whole, work, view },
            entry: whole.entry,
            locals: LocalIds::new(&whole.locals, work),
            made: 0,
            made_copies: vec![],
            turns: Turns { whole, work, awaited: FxHashSet::default() },
            fuel: 0,
            monotypes: whole.monotypes,
            record_orders: FxHashMap::default(),
            narrowed_records: FxHashMap::default(),
            record_views: FxHashMap::default(),
            view_fields: FxHashSet::default(),
            records_settled: false,
            unsafely_effectful_locals: FxHashSet::default(),
            thunk_parameters: FxHashSet::default(),
            terminating_locals: FxHashSet::default(),
            names: FxHashMap::default(),
            names_apart: false,
            copies: FxHashSet::default(),
            forwarded: FxHashMap::default(),
            constructions: FxHashMap::default(),
            appenders: FxHashSet::default(),
            stores_built: false,
            recursive_scopes: vec![],
            source_ranks: SourceRanks { entry: whole.entry_file, home: None },
            inlined_lines,
        };
        if whole.alone {
            let mut handed_on = whole.handed_on.lock().expect("invariant violated: poisoned");
            let HandedOn { facts, choices } =
                handed_on.take().expect("invariant violated: one piece of work at a time");
            simplifier.absorb(facts);
            if let Some(lines) = &mut simplifier.inlined_lines {
                lines.choices = choices;
            }
        }
        simplifier
    }
}

/// The functions whose remembered calls a piece of work may read: every earlier piece of work
/// that could ask about them finished.
struct Turns<'m> {
    whole: &'m Whole<'m>,
    work: u32,
    awaited: FxHashSet<FunctionId>,
}

impl Turns<'_> {
    /// What a call with constant arguments is remembered to evaluate to, as one thread would find
    /// it; `None` when this work is to evaluate it, which every earlier piece of work that could
    /// evaluate it first has then had its turn to.
    fn remembered_evaluation(
        &mut self,
        key: &(FunctionId, Vec<Expression>, Option<SmolStr>),
    ) -> Option<Option<Expression>> {
        let mut waited = false;
        loop {
            {
                let mut remembered = self
                    .whole
                    .remembered
                    .lock()
                    .expect("invariant violated: a piece of work panicked");
                match remembered.evaluated_constants.get(key) {
                    Some(Evaluated::Done(value)) => return Some(value.clone()),
                    Some(&Evaluated::Pending(work))
                        if waited || work == self.work || self.whole.work_finished(work) =>
                    {
                        return Some(None);
                    }
                    None if waited => {
                        let pending = Evaluated::Pending(self.work);
                        remembered.evaluated_constants.insert(key.clone(), pending);
                        return None;
                    }
                    _ => {}
                }
            }
            self.await_turn(key.0);
            waited = true;
        }
    }

    /// Waits, if other work runs beside this, until every earlier piece of work that could ask
    /// what is remembered for calls of `function` has finished.
    fn await_turn(&mut self, function: FunctionId) {
        let original = self.whole.original(function);
        if self.awaited.insert(original) {
            schedule::await_turn(self.whole, self.work, original, &simplify_component);
        }
    }
}

/// The functions a piece of work sees, as they stand.
struct Functions<'m> {
    whole: &'m Whole<'m>,
    work: u32,
    view: View<'m>,
}

impl<'m> Functions<'m> {
    fn members(&mut self) -> &mut Vec<Member> {
        match &mut self.view {
            View::Component(members) => members,
            View::Settling(_) | View::Beside(_) => {
                unreachable!("invariant violated: settling has no component")
            }
        }
    }

    fn member(&self, id: FunctionId) -> Option<&Member> {
        let View::Component(members) = &self.view else { return None };
        if id.0 >= self.whole.originals || self.whole.component_of[id.0 as usize] != self.work {
            return None;
        }
        members.iter().find(|member| member.id == id)
    }

    /// The function as it stands, unless it is being simplified.
    fn get(&self, id: FunctionId) -> Option<&Function> {
        match &self.view {
            View::Settling(settling) => settling.functions.get(id.0 as usize)?.as_ref(),
            View::Beside(beside) => beside.get(id),
            View::Component(_) => match self.member(id) {
                Some(member) => member.function.as_ref(),
                None => self.finished(id),
            },
        }
    }

    /// A function of an earlier component, or a copy.
    fn finished(&self, id: FunctionId) -> Option<&'m Function> {
        let whole = self.whole;
        match id.0.checked_sub(whole.originals) {
            Some(copy) => whole.copy(copy).function.get(),
            None => {
                let finished = whole.finished[id.0 as usize].get();
                debug_assert!(
                    finished.is_some(),
                    "invariant violated: a callee is simplified first"
                );
                finished.map(|finished| &finished.function)
            }
        }
    }

    /// The size of a function's body as it stands.
    fn size(&self, id: FunctionId) -> usize {
        let whole = self.whole;
        match &self.view {
            View::Settling(settling) => settling.sizes[id.0 as usize],
            View::Beside(beside) => beside.size(id),
            View::Component(_) => match (self.member(id), id.0.checked_sub(whole.originals)) {
                (Some(member), _) => member.size,
                (None, Some(copy)) => whole.copy(copy).size.load(Ordering::Relaxed),
                (None, None) => whole.finished[id.0 as usize].get().map_or(0, |found| found.size),
            },
        }
    }

    /// Whether the function lies on a cycle of calls.
    fn recursive(&self, id: FunctionId) -> bool {
        let whole = self.whole;
        match &self.view {
            View::Settling(settling) => settling.recursive[id.0 as usize],
            View::Beside(beside) => beside.unsettled().recursive[id.0 as usize],
            View::Component(_) => match (self.member(id), id.0.checked_sub(whole.originals)) {
                (Some(member), _) => member.recursive,
                (None, Some(copy)) => whole.copy(copy).recursive,
                (None, None) => match whole.finished[id.0 as usize].get() {
                    Some(finished) => finished.recursive,
                    None => whole.recursive[id.0 as usize],
                },
            },
        }
    }

    /// How often the program refers to the function, before simplification.
    fn uses(&self, id: FunctionId) -> usize {
        match (&self.view, id.0.checked_sub(self.whole.originals)) {
            (View::Settling(settling), _) => settling.uses[id.0 as usize],
            (View::Beside(beside), _) => beside.unsettled().uses[id.0 as usize],
            (View::Component(_), Some(copy)) => self.whole.copy(copy).uses,
            (View::Component(_), None) => self.whole.uses[id.0 as usize],
        }
    }

    /// The number of parameters the function takes, also while it is simplified.
    fn parameter_count(&self, id: FunctionId) -> Option<usize> {
        if let Some(function) = self.get(id) {
            return Some(function.parameters.len());
        }
        match &self.view {
            View::Settling(settling) => settling.parameter_counts.get(id.0 as usize).copied(),
            View::Beside(beside) => beside.unsettled().parameter_counts.get(id.0 as usize).copied(),
            View::Component(_) => self.member(id).map(|member| member.parameter_count),
        }
    }
}

impl<'m> Simplifier<'m> {
    /// A copy of `original`'s function, of `size`, that the work is about to simplify.
    fn make_copy(&mut self, original: FunctionId, size: usize, recursive: bool) -> FunctionId {
        self.await_earlier_settling();
        let uses = self.functions.uses(original);
        let made = self.made();
        let copy = Copy {
            function: OnceLock::new(),
            size: AtomicUsize::new(size),
            recursive,
            uses,
            original: self.whole.original(original),
            made,
        };
        let copy = self.whole.copies.push(copy);
        let id = FunctionId(self.whole.originals + copy as u32);
        self.made_copies.push(id);
        id
    }

    /// The copy `id`, simplified.
    fn finish_copy(&mut self, id: FunctionId, function: Function) {
        let copy = self.whole.copy(id.0 - self.whole.originals);
        copy.size.store(size(&function.body), Ordering::Relaxed);
        if copy.function.set(function).is_err() {
            unreachable!("invariant violated: a copy is simplified once");
        }
    }

    /// The place of the next copy or copy's name the work makes, among all work's.
    fn made(&mut self) -> Made {
        self.made += 1;
        Made { work: self.work, order: self.made }
    }

    /// Waits, while the function settles beside others, until every function before it settled:
    /// what the program remembers and the copies it made are then as one thread would see them.
    fn await_earlier_settling(&self) {
        if let View::Beside(beside) = &self.functions.view {
            beside.await_earlier();
        }
    }

    /// What the program remembers for calls with known arguments.
    fn remembered(&self) -> std::sync::MutexGuard<'m, Remembered> {
        self.await_earlier_settling();
        self.whole.remembered.lock().expect("invariant violated: a piece of work panicked")
    }

    fn is_thunk_parameter(&self, local: LocalId) -> bool {
        self.thunk_parameters.contains(&local)
            || self.whole.thunk_parameters.contains(&local)
            || self.noted_beside_that(|facts| facts.thunk_parameters.contains(&local))
            || self.noted_elsewhere(local, |facts| facts.thunk_parameters.contains(&local))
    }

    /// Whether applying the local runs an action in pure code, as the work that bound it found.
    fn is_unsafely_effectful(&self, local: LocalId) -> bool {
        self.unsafely_effectful_locals.contains(&local)
            || self.noted_beside_that(|facts| facts.unsafely_effectful_locals.contains(&local))
            || self.noted_elsewhere(local, |facts| facts.unsafely_effectful_locals.contains(&local))
    }

    fn is_terminating(&self, local: LocalId) -> bool {
        self.terminating_locals.contains(&local)
            || self.whole.terminating_locals.contains(&local)
            || self.noted_beside_that(|facts| facts.terminating_locals.contains(&local))
            || self.noted_elsewhere(local, |facts| facts.terminating_locals.contains(&local))
    }

    /// The name a local of this work or an earlier one adopted.
    fn adopted_name(&self, local: LocalId) -> Option<&AdoptedName> {
        if let Some(adopted) = self.names.get(&local) {
            return Some(adopted);
        }
        if let Some(adopted) = self.noted_beside(|facts| facts.names.get(&local)) {
            return Some(adopted);
        }
        if self.names_apart || self.whole.alone {
            return None;
        }
        let work = self.whole.work_of_local(local).filter(|&work| work != self.work)?;
        self.whole.facts[work as usize].get()?.names.get(&local)
    }

    /// The fact `lookup` finds among the facts noted by the settling of the functions read and
    /// by the components, while the function settles beside the others.
    fn noted_beside<T>(&self, lookup: impl Fn(&'m LocalFacts) -> Option<T>) -> Option<T> {
        match &self.functions.view {
            View::Beside(beside) => beside.noted(lookup),
            _ => None,
        }
    }

    fn noted_beside_that(&self, holds: impl Fn(&LocalFacts) -> bool) -> bool {
        self.noted_beside(|facts| holds(facts).then_some(())).is_some()
    }

    /// Whether the work that bound the local, another than this, noted a fact about it.
    fn noted_elsewhere(&self, local: LocalId, noted: impl Fn(&LocalFacts) -> bool) -> bool {
        if self.whole.alone {
            return false;
        }
        match self.whole.work_of_local(local) {
            Some(work) if work != self.work => {
                self.whole.facts[work as usize].get().is_some_and(noted)
            }
            _ => false,
        }
    }

    /// Hands what the work did to the work after it: the component's functions, the facts noted
    /// about their locals, the choices found to stay, and the ids taken.
    fn publish(mut self) {
        let whole = self.whole;
        let facts = self.noted_facts();
        let View::Component(members) = self.functions.view else {
            unreachable!("invariant violated: only a component publishes")
        };
        for member in members {
            let function = member.function.expect("invariant violated: a member is simplified");
            let finished = Finished { function, size: member.size, recursive: member.recursive };
            if whole.finished[member.id.0 as usize].set(finished).is_err() {
                unreachable!("invariant violated: a function is simplified once");
            }
        }
        let choices = self.inlined_lines.map(|lines| lines.choices).unwrap_or_default();
        let published = match whole.alone {
            true => {
                whole.locals.stop(self.locals.next());
                let mut handed_on = whole.handed_on.lock().expect("invariant violated: poisoned");
                handed_on.replace(HandedOn { facts, choices }).is_none()
            }
            false => {
                whole.publish_choices(&choices, self.work);
                whole.facts[self.work as usize].set(facts).is_ok()
            }
        };
        let published = published && whole.taken[self.work as usize].set(self.locals.taken).is_ok();
        assert!(published, "invariant violated: a piece of work publishes once");
    }

    /// The facts the work noted about its locals.
    fn noted_facts(&mut self) -> LocalFacts {
        LocalFacts {
            record_orders: std::mem::take(&mut self.record_orders),
            narrowed_records: std::mem::take(&mut self.narrowed_records),
            record_views: std::mem::take(&mut self.record_views),
            view_fields: std::mem::take(&mut self.view_fields),
            unsafely_effectful_locals: std::mem::take(&mut self.unsafely_effectful_locals),
            thunk_parameters: std::mem::take(&mut self.thunk_parameters),
            terminating_locals: std::mem::take(&mut self.terminating_locals),
            names: std::mem::take(&mut self.names),
            copies: std::mem::take(&mut self.copies),
            forwarded: std::mem::take(&mut self.forwarded),
            appenders: std::mem::take(&mut self.appenders),
        }
    }

    /// Takes over the facts every piece of work noted, to settle the whole program.
    fn absorb(&mut self, facts: LocalFacts) {
        self.record_orders = facts.record_orders;
        self.narrowed_records = facts.narrowed_records;
        self.record_views = facts.record_views;
        self.view_fields = facts.view_fields;
        self.unsafely_effectful_locals = facts.unsafely_effectful_locals;
        self.thunk_parameters = facts.thunk_parameters;
        self.terminating_locals = facts.terminating_locals;
        self.names = facts.names;
        self.copies = facts.copies;
        self.forwarded = facts.forwarded;
        self.appenders = facts.appenders;
    }

    /// Settles the function `index`: the program's functions before it settled, the ones after
    /// it not yet.
    fn settle(&mut self, index: usize) {
        let View::Settling(settling) = &mut self.functions.view else {
            unreachable!("invariant violated: only the whole program settles")
        };
        let mut current = settling.functions[index]
            .take()
            .expect("invariant violated: function lost during simplification");
        self.settle_function(&mut current);
        let View::Settling(settling) = &mut self.functions.view else { unreachable!() };
        settling.sizes[index] = size(&current.body);
        settling.functions[index] = Some(current);
    }

    /// Settles a function: its records take their final field order, its lets sink to their
    /// uses, and its repeated calls are shared.
    fn settle_function(&mut self, function: &mut Function) {
        self.records_settled = true;
        self.fuel = 0;
        self.erase_copies_of_unshared_arrays(&mut function.body);
        self.sequence_folds(&mut function.body);
        self.settle_records(&mut function.body);
        self.sink_lets(&mut function.body);
        self.write_boolean_choices_as_conditions(&mut function.body);
        self.share_repeated_calls(&mut function.body);
        if self.whole.writes.in_place() {
            thaw::thaw_fresh_arrays_in_place(&mut function.body, self.monotypes);
        }
    }
}

impl<'m> Simplifier<'m> {
    /// Notes that `alias` is replaced by `value`: a local `value` whose name the compiler made
    /// up takes the alias's name where that says what the value is. `argv <- args` binds `argv`
    /// to what `args` names after its type, `array`, and the Go variable is `argv`.
    fn substituting_alias(&mut self, alias: &Local, value: &Expression) {
        let ExpressionKind::Local(mut target) = value.kind else { return };
        while let Some(next) = self.forwarded_to(target) {
            target = next;
        }
        self.forwarded.insert(alias.id, target);
        let own = AdoptedName { name: alias.name.clone(), written_here: !self.is_copied(alias.id) };
        let noted = self.names.get(&alias.id);
        let adopted = match noted.or_else(|| self.noted_beside(|facts| facts.names.get(&alias.id)))
        {
            Some(_) if own.written_here && self.says_what_it_is(&own, alias.monotype) => own,
            Some(adopted) => adopted.clone(),
            None => own,
        };
        if !self.says_what_it_is(&adopted, alias.monotype) {
            return;
        }
        let noted = self.names.get(&target);
        let noted = noted.or_else(|| self.noted_beside(|facts| facts.names.get(&target)));
        if noted.is_none_or(|noted| adopted.written_here && !noted.written_here) {
            self.names.insert(target, adopted);
        }
    }

    fn is_view_field(&self, local: LocalId) -> bool {
        self.view_fields.contains(&local)
            || self.noted_beside_that(|facts| facts.view_fields.contains(&local))
    }

    /// The local an alias was replaced by.
    fn forwarded_to(&self, alias: LocalId) -> Option<LocalId> {
        let forwarded = self.forwarded.get(&alias).copied();
        forwarded.or_else(|| self.noted_beside(|facts| facts.forwarded.get(&alias).copied()))
    }

    /// Whether the local binds a copy of code written elsewhere.
    fn is_copied(&self, local: LocalId) -> bool {
        self.copies.contains(&local)
            || self.noted_beside_that(|facts| facts.copies.contains(&local))
    }

    /// Whether a local's name is one the compiler gives a value nothing else names: after its
    /// type, or after the part it plays.
    fn is_made_up(&self, name: &str, monotype: MonotypeId) -> bool {
        name == self.monotypes.value_name(monotype) || MADE_UP_NAMES.contains(&name)
    }

    fn says_what_it_is(&self, adopted: &AdoptedName, monotype: MonotypeId) -> bool {
        let vague = match adopted.written_here {
            true => is_vaguely_spelled(&adopted.name),
            false => is_vague(&adopted.name),
        };
        !vague && !self.is_made_up(&adopted.name, monotype)
    }

    /// Renames the function's locals whose names say little after the aliases that were
    /// substituted for them.
    fn adopt_names(&mut self, function: &mut Function) {
        if self.names.is_empty() {
            return;
        }
        let names = std::mem::take(&mut self.names);
        let mut rename = |local: &mut Local| {
            let Some(adopted) = names.get(&local.id) else { return };
            let copied = self.copies.contains(&local.id);
            if self.is_made_up(&local.name, local.monotype) || (adopted.written_here && copied) {
                local.name = adopted.name.clone();
            }
        };
        function.parameters.iter_mut().for_each(&mut rename);
        for_each_binder_mut(&mut function.body, &mut rename);
        self.names = names;
    }

    fn fresh(&mut self, local: &Local) -> Local {
        let id = self.locals.fresh(&self.whole.locals, self.work);
        Local { id, name: local.name.clone(), monotype: local.monotype }
    }

    fn inlinable(&self, id: FunctionId) -> Option<&Function> {
        if id == self.entry || self.functions.recursive(id) || self.keeps_calls(id) {
            return None;
        }
        let function = self.functions.get(id)?;
        // A JSON reader carries Yoga.JSON's whole reader as its slow path: it is called, the
        // way a Go program calls `json.Unmarshal`, wherever it is used.
        if matches!(
            function.body.kind,
            ExpressionKind::Foreign { foreign: Foreign::Json(crate::foreign::JsonCodec::Read), .. }
        ) {
            return None;
        }
        let once = self.functions.uses(id) == 1 && !self.stands_on_its_own(id, function);
        // A copy of a failure saves no work, only adds another place to fail; a copy of a loop
        // saves only a call, and repeats the whole loop at every call.
        // A function that answers with a constructor holding a closure, such as `Right` of the
        // record builder a decoder composes field by field, is copied up to a larger size: at its
        // call the closure is applied and resolves. One that returns a function is not: an `Event`
        // is one, and most of the code that uses it builds more of them.
        let holds_closure = matches!(self.monotypes.get(function.result), Monotype::Data(_))
            && self.monotypes.holds_function(function.result);
        let limit = match holds_closure {
            true => CLOSURE_RESULT_SIZE,
            false => INLINE_SIZE,
        };
        let few_calls = self.functions.uses(id) <= FEW_CALLS
            && matches!(self.monotypes.get(function.result), Monotype::Effect(_))
            && !runs_effect_loop(&function.body);
        let limit = match few_calls {
            true => limit.max(FEW_CALLS_INLINE_SIZE),
            false => limit,
        };
        let small = self.functions.size(id) <= limit
            && !can_fail(&function.body)
            && !runs_own_loop(&function.body);
        ((small || once) && !function.parameters.is_empty() || is_trivial(&function.body))
            .then_some(function)
    }

    /// Whether a function called once stays a function of its own, as the programmer named it:
    /// one that is more than a few lines and works on plain values, such as `validRows` or a
    /// message's decoder. Copied into its caller it saves only a call, and the caller grows by
    /// the whole of it. A function that takes or returns a function, or a record or array of
    /// them such as a codec, is still copied, since its caller's lambdas then become plain code.
    fn stands_on_its_own(&self, id: FunctionId, function: &Function) -> bool {
        let size = self.functions.size(id);
        let plain = |monotype: MonotypeId| !self.builds_functions(monotype, 2);
        // A large function that takes records of functions, such as a test runner's reporters,
        // stays one: only its result decides.
        let plain_parameter = |monotype: MonotypeId| match size > 2 * OWN_FUNCTION_SIZE {
            true => !self.monotypes.holds_function(monotype),
            false => plain(monotype),
        };
        size > OWN_FUNCTION_SIZE
            && function.parameters.iter().all(|parameter| plain_parameter(parameter.monotype))
            && plain(function.result)
    }

    fn carries_code(&self, monotype: MonotypeId, depth: usize) -> bool {
        match self.monotypes.get(monotype) {
            Monotype::Effect(_) => true,
            Monotype::Record(fields) if depth > 0 => {
                let fields = fields.clone();
                fields.iter().any(|field| self.carries_code(field.monotype, depth - 1))
            }
            Monotype::Array(element) if depth > 0 => {
                let element = *element;
                self.carries_code(element, depth - 1)
            }
            _ => self.builds_functions(monotype, depth),
        }
    }

    fn keeps_loop_apart(
        &self,
        id: FunctionId,
        function: &Function,
        arguments: &[Expression],
    ) -> bool {
        let plain = |monotype: MonotypeId| !self.carries_code(monotype, 2);
        let produced = self.monotypes.effect_result(function.result).unwrap_or(function.result);
        self.functions.uses(id) == 1
            && runs_effect_loop(&function.body)
            && function.parameters.iter().all(|parameter| plain(parameter.monotype))
            && plain(produced)
            && !arguments.iter().any(constants::is_constant)
    }

    /// A function that only looks a data type's constructor up in a table of text, as `show`
    /// of an enumeration does, called more than once with an argument whose constructor
    /// the call cannot tell, not even by choosing it: one function reads better than a copy of
    /// the table at every call, and Go inlines it itself.
    fn keeps_table_call(
        &self,
        id: FunctionId,
        function: &Function,
        arguments: &[Expression],
    ) -> bool {
        if self.functions.uses(id) < 2 {
            return false;
        }
        let ExpressionKind::Case { scrutinees, alternatives } = &function.body.kind else {
            return false;
        };
        let [scrutinee] = scrutinees.as_slice() else { return false };
        let ExpressionKind::Local(looked_up) = scrutinee.kind else { return false };
        let position = function.parameters.iter().position(|parameter| parameter.id == looked_up);
        let Some(position) = position else { return false };
        let text = |expression: &Expression| {
            matches!(expression.kind, ExpressionKind::Literal(Literal::String(_)))
        };
        let enumeration = match self.monotypes.get(scrutinee.monotype) {
            Monotype::Data(data) => self.monotypes.enumeration_size(data).is_some(),
            _ => false,
        };
        // Only text: a table of numbers or constructors, as `fromEnum`, is often looked up by
        // code that inlining goes on to decide.
        let table = alternatives.len() > 1
            && enumeration
            && alternatives.iter().all(|alternative| {
                matches!(&alternative.body, Guarded::Unconditional(body) if text(body))
            });
        let unknown = |argument: &Expression| {
            !matches!(
                argument.kind,
                ExpressionKind::Literal(_)
                    | ExpressionKind::Construct { .. }
                    | ExpressionKind::If { .. }
                    | ExpressionKind::Case { .. }
                    | ExpressionKind::Let { .. }
            )
        };
        table && arguments.get(position).is_some_and(unknown)
    }

    fn saturated_callback(&mut self, argument: Expression, binds: bool) -> Expression {
        let ExpressionKind::Function(id) = argument.kind else { return argument };
        let Some(function) = self.inlinable(id) else { return argument };
        let count = function.parameters.len();
        let wraps_foreign = is_foreign_wrapper(&function.parameters, &function.body);
        let bound_once = binds && count > 0 && self.functions.uses(id) == 1;
        let templates: Vec<Local> = function.parameters.clone();
        if !(wraps_foreign || bound_once)
            || crate::arity::arrows(self.monotypes, argument.monotype) < count
        {
            return argument;
        }
        let mut parameters = vec![];
        let mut result = argument.monotype;
        for template in &templates {
            let Some((parameter, inner)) = self.monotypes.function_parts(result) else {
                return argument;
            };
            let vague = is_vague(&template.name);
            let name = if vague { "value".into() } else { template.name.clone() };
            let template = Local { id: LocalId(0), name, monotype: parameter };
            parameters.push(self.fresh(&template));
            result = inner;
        }
        let function = Expression::new(ExpressionKind::Function(id), argument.monotype);
        let arguments = parameters.iter().map(Local::expression).collect();
        let body = self.apply(function, arguments, result);
        Expression::new(
            ExpressionKind::Lambda { parameters, body: Box::new(body) },
            argument.monotype,
        )
    }

    /// A point-free definition such as `void = map (const unit)` becomes a function
    /// of its arguments; partially applying a known function does no work to share.
    fn eta_expand(&mut self, mut function: Function) -> Function {
        if !function.parameters.is_empty()
            || self.monotypes.function_parts(function.result).is_none()
        {
            return function;
        }
        let partial = match &function.body.kind {
            ExpressionKind::Function(_) => true,
            ExpressionKind::Apply { function: callee, arguments } => match callee.kind {
                ExpressionKind::Function(id) => {
                    arguments.iter().all(|argument| self.does_no_work(argument))
                        && self
                            .functions
                            .get(id)
                            .is_some_and(|callee| self.arity(id, callee) > arguments.len())
                }
                _ => false,
            },
            _ => false,
        };
        if !partial {
            return function;
        }
        let names = self.remaining_parameter_names(&function.body);
        let mut parameters = vec![];
        let mut result = function.result;
        while let Some((argument, inner)) = self.monotypes.function_parts(result) {
            let name = names
                .get(parameters.len())
                .cloned()
                .unwrap_or_else(|| self.monotypes.value_name(argument));
            let template = Local { id: LocalId(0), name, monotype: argument };
            parameters.push(self.fresh(&template));
            result = inner;
        }
        let arguments = parameters.iter().map(Local::expression).collect();
        function.body = Expression::new(
            ExpressionKind::Apply { function: Box::new(function.body), arguments },
            result,
        );
        function.parameters = parameters;
        function.result = result;
        function
    }

    /// The number of arguments a call of the function takes: its parameters, and for a map
    /// operation kept as a call, which takes all its arguments at once once simplified, every
    /// argument its type takes.
    fn arity(&self, id: FunctionId, callee: &Function) -> usize {
        if !self.keeps_calls(id) {
            return callee.parameters.len();
        }
        let mut arity = callee.parameters.len();
        let mut result = callee.result;
        while let Some((_, rest)) = self.monotypes.function_parts(result) {
            arity += 1;
            result = rest;
        }
        arity
    }

    /// The names of the parameters a partial application of a known function
    /// has yet to be given.
    fn remaining_parameter_names(&self, body: &Expression) -> Vec<SmolStr> {
        let (id, given) = match &body.kind {
            ExpressionKind::Function(id) => (*id, 0),
            ExpressionKind::Apply { function: callee, arguments } => match callee.kind {
                ExpressionKind::Function(id) => (id, arguments.len()),
                _ => return vec![],
            },
            _ => return vec![],
        };
        let Some(callee) = self.functions.get(id) else {
            return vec![];
        };
        callee.parameters.iter().skip(given).map(|parameter| parameter.name.clone()).collect()
    }

    fn does_no_work(&self, expression: &Expression) -> bool {
        does_no_work(self, expression)
    }

    /// A function whose body is a lambda keeps its parameters as Go parameters,
    /// and so does one whose body only chooses between lambdas: the choice is
    /// too cheap to share between applications of the chosen lambda.
    fn absorb_lambdas(&mut self, mut function: Function) -> Function {
        loop {
            if let ExpressionKind::Lambda { .. } = function.body.kind {
                let ExpressionKind::Lambda { parameters, body } = function.body.kind else {
                    unreachable!()
                };
                function.parameters.extend(parameters);
                function.body = *body;
            } else if !function.parameters.is_empty()
                && let Some(template) = chosen_lambda_parameter(&function.body, self.monotypes)
            {
                let parameter = self.fresh(template);
                let body = std::mem::replace(
                    &mut function.body,
                    Expression::new(ExpressionKind::Unit, parameter.monotype),
                );
                function.body = self.apply_chosen_lambdas(body, &parameter);
                function.parameters.push(parameter);
            } else {
                break;
            }
        }
        function.result = function.body.monotype;
        function
    }

    /// Applies each lambda that `chosen_lambda_parameter` accepted to the
    /// parameter that replaces their first ones.
    fn apply_chosen_lambdas(&mut self, expression: Expression, parameter: &Local) -> Expression {
        let monotype = self.monotypes.result_after(expression.monotype, 1);
        self.map_choices(expression, monotype, &mut |simplifier, chosen| {
            let ExpressionKind::Lambda { mut parameters, body } = chosen.kind else {
                unreachable!("invariant violated: only chosen lambdas take the parameter")
            };
            let first = parameters.remove(0);
            let body = substitute(*body, first.id, &parameter.expression(), simplifier.monotypes);
            if parameters.is_empty() {
                return body;
            }
            Expression::new(ExpressionKind::Lambda { parameters, body: Box::new(body) }, monotype)
        })
    }

    /// Rewrites what a choice evaluates to, through the lets, ifs and cases
    /// that choose it, into expressions of `monotype`.
    fn map_choices(
        &mut self,
        expression: Expression,
        monotype: MonotypeId,
        chosen: &mut impl FnMut(&mut Simplifier<'m>, Expression) -> Expression,
    ) -> Expression {
        // With a directive before every statement, a choice stays where it is written.
        let position = expression.position.filter(|_| self.inlined_lines.is_some());
        let kind = match expression.kind {
            ExpressionKind::Let { bindings, body } => {
                let body = self.map_choices(*body, monotype, chosen);
                ExpressionKind::Let { bindings, body: Box::new(body) }
            }
            ExpressionKind::If { condition, then, otherwise } => {
                let then = self.map_choices(*then, monotype, chosen);
                let otherwise = self.map_choices(*otherwise, monotype, chosen);
                if then == otherwise && is_discardable(&condition) {
                    return then;
                }
                // A test written nowhere, such as one of a dependency's that only chooses which
                // alternative of the case runs, is written where the one it chooses is.
                let position = match (&self.inlined_lines, condition.position) {
                    (None, _) => None,
                    (Some(_), None) => self.test_written_where_chosen(then.position).or(position),
                    (Some(_), Some(_)) => position.or(then.position),
                };
                let joined = self.joined_comparisons(&condition, &then, &otherwise, monotype);
                if let Some(joined) = joined {
                    return joined.located(position);
                }
                if shares_branch_with_next(&condition, &then, &otherwise) {
                    return self
                        .boolean_choice(*condition, then, otherwise, monotype)
                        .located(position);
                }
                let (then, otherwise) = (Box::new(then), Box::new(otherwise));
                return Expression::new(
                    ExpressionKind::If { condition, then, otherwise },
                    monotype,
                )
                .located(position);
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                let alternatives = alternatives.into_iter().map(|alternative| {
                    let body = match alternative.body {
                        Guarded::Unconditional(body) => {
                            Guarded::Unconditional(self.map_choices(body, monotype, chosen))
                        }
                        Guarded::Guards(branches) => {
                            let branches = branches.into_iter().map(|branch| GuardedBranch {
                                guards: branch.guards,
                                body: self.map_choices(branch.body, monotype, chosen),
                            });
                            Guarded::Guards(branches.collect())
                        }
                    };
                    Alternative {
                        patterns: alternative.patterns,
                        body,
                        position: alternative.position,
                    }
                });
                let alternatives = alternatives.collect();
                ExpressionKind::Case { scrutinees, alternatives }
            }
            ExpressionKind::Fail(message) => ExpressionKind::Fail(message),
            kind => {
                let leaf = Expression::new(kind, expression.monotype);
                return chosen(self, leaf.located(expression.position));
            }
        };
        Expression::new(kind, monotype).located(position)
    }

    /// `(case x of A -> f; B -> g) a` is `case x of A -> f a; B -> g a`, with
    /// `a` evaluated once, before the choice.
    fn apply_choice(
        &mut self,
        choice: Expression,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        let mut bindings = vec![];
        let arguments = arguments.into_iter().map(|argument| {
            if is_trivial(&argument) {
                return argument;
            }
            let name = self.monotypes.value_name(argument.monotype);
            let template = Local { id: LocalId(0), name, monotype: argument.monotype };
            let local = self.fresh(&template);
            let reference = local.expression();
            bindings.push(Binding { local, value: argument });
            reference
        });
        let arguments: Vec<Expression> = arguments.collect();
        let applied = self.map_choices(choice, monotype, &mut |simplifier, chosen| {
            simplifier.apply(chosen, arguments.clone(), monotype)
        });
        if bindings.is_empty() {
            return applied;
        }
        Expression::new(ExpressionKind::Let { bindings, body: Box::new(applied) }, monotype)
    }

    fn expression(&mut self, expression: Expression) -> Expression {
        let position = expression.position;
        let binds = matches!(expression.kind, ExpressionKind::Let { .. });
        let mut simplified = stack::guarded(|| self.simplified(expression));
        if self.is_action(&simplified) && self.keeps_own_position(&simplified, position, binds) {
            return simplified;
        }
        if self.stays_where_written(&simplified) {
            return simplified.located(position);
        }
        self.locate_action_body(&mut simplified, position);
        simplified.replacing(position)
    }

    /// The body of the function `id`, about to be inlined where the expression being simplified
    /// is written: its code names the lines it is written on when the function keeps its lines,
    /// else that of the call.
    fn inlined_body(&mut self, id: FunctionId, mut body: Expression) -> Expression {
        let Some(lines) = &self.inlined_lines else { return body };
        if !lines.keeping.contains(&id) {
            let origin = self.functions.get(id).and_then(|function| function.origin);
            if let Some(origin) = origin {
                crate::helper_lines::forget_positions_in(origin, &mut body);
            }
            return body;
        }
        if let Some(lines) = &mut self.inlined_lines {
            lines.choices.extend(body.position);
        }
        body
    }

    /// Where a test of a dependency's that only chooses which alternative of a case runs is
    /// written: where the alternative it chooses is, which stays on the test in place of the
    /// case it was distributed from.
    fn test_written_where_chosen(
        &mut self,
        chosen: Option<SourcePosition>,
    ) -> Option<SourcePosition> {
        let lines = self.inlined_lines.as_mut()?;
        lines.choices.extend(chosen);
        chosen
    }

    /// Whether the choice is one that stays where it is written in place of the expression it was
    /// simplified from.
    fn stays_where_written(&self, simplified: &Expression) -> bool {
        let Some(lines) = &self.inlined_lines else { return false };
        let chooses =
            matches!(simplified.kind, ExpressionKind::If { .. } | ExpressionKind::Case { .. });
        chooses
            && simplified.position.is_some_and(|position| {
                lines.choices.contains(&position)
                    || self.whole.choice_stays(position, self.work)
                    || self.chosen_beside(position)
            })
    }

    /// Whether the settling of a function before this one, which settles beside the others, found
    /// that a choice written at `position` stays there.
    fn chosen_beside(&self, position: SourcePosition) -> bool {
        match &self.functions.view {
            View::Beside(beside) => beside.chosen_before(position),
            _ => false,
        }
    }

    fn keeps_own_position(
        &self,
        simplified: &Expression,
        position: Option<SourcePosition>,
        binds: bool,
    ) -> bool {
        let ranks = &self.source_ranks;
        let continues = binds
            && simplified.position.is_some()
            && ranks.rank(simplified.position) >= ranks.rank(position);
        ranks.outranks(simplified.position, position) || (continues && ranks.ranks_any())
    }

    fn locate_action_body(&self, expression: &mut Expression, position: Option<SourcePosition>) {
        match &mut expression.kind {
            ExpressionKind::Lambda { body, .. }
                if self.is_action(body) && self.source_ranks.outranks(position, body.position) =>
            {
                body.position = position;
            }
            ExpressionKind::Coerce(inner) | ExpressionKind::Let { body: inner, .. } => {
                self.locate_action_body(inner, position)
            }
            _ => {}
        }
    }

    fn is_action(&self, expression: &Expression) -> bool {
        self.monotypes.effect_result(expression.monotype).is_some()
    }

    fn keeping_ranked_position(
        &self,
        mut action: Expression,
        position: Option<SourcePosition>,
    ) -> Expression {
        if self.source_ranks.outranks(position, action.position) {
            action.position = position;
        }
        action
    }

    fn simplified(&mut self, expression: Expression) -> Expression {
        let monotype = expression.monotype;
        let position = expression.position;
        let kind = match expression.kind {
            ExpressionKind::Literal(_)
            | ExpressionKind::Unit
            | ExpressionKind::Local(_)
            | ExpressionKind::Fail(_) => expression.kind,
            ExpressionKind::Function(id) => {
                if let Some(function) = self.inlinable(id)
                    && function.parameters.is_empty()
                    && is_trivial(&function.body)
                {
                    let body = function.body.clone();
                    let mut body = self.inlined_body(id, body);
                    self.rename(&mut body, &mut FxHashMap::default());
                    return self.expression(body);
                }
                ExpressionKind::Function(id)
            }
            ExpressionKind::Array(elements) => {
                let elements = elements.into_iter().map(|element| {
                    // An element is stored, not taken apart: a builder called for one stays a call.
                    self.stores_built = matches!(element.kind, ExpressionKind::Apply { .. });
                    let element = self.expression(element);
                    self.stores_built = false;
                    element
                });
                ExpressionKind::Array(elements.collect())
            }
            ExpressionKind::Record(fields) => ExpressionKind::Record(
                fields.into_iter().map(|(label, value)| (label, self.expression(value))).collect(),
            ),
            ExpressionKind::Access { record, label } => {
                let record = self.expression(*record);
                return self.field_of(record, label, monotype);
            }
            ExpressionKind::Update { record, updates } => {
                let record = self.expression(*record);
                let updates = self.updates(updates);
                return updated_record(record, updates, monotype);
            }
            ExpressionKind::Construct { data, constructor, arguments } => {
                let arguments: Vec<Expression> =
                    arguments.into_iter().map(|argument| self.expression(argument)).collect();
                if let [_] = arguments.as_slice()
                    && self.whole.trampolines.lifts_at(&data, constructor)
                {
                    let [action] = <[Expression; 1]>::try_from(arguments).expect("one action");
                    return self.lifted_in_place(action, monotype);
                }
                if let [_] = arguments.as_slice()
                    && self.whole.trampolines.bounces_at(&data, constructor)
                {
                    let [thunk] = <[Expression; 1]>::try_from(arguments).expect("one thunk");
                    return self.bounced(thunk, monotype);
                }
                ExpressionKind::Construct { data, constructor, arguments }
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                let iteration = match foreign {
                    Foreign::Call { boundary, .. } | Foreign::Perform { boundary, .. } => {
                        boundary.iteration
                    }
                    _ => None,
                };
                let iterates = iteration.is_some();
                let binds = iteration == Some(crate::foreign::Iteration::Bind);
                let arguments = arguments.into_iter().map(|argument| {
                    let argument = self.expression(argument);
                    if iterates { self.saturated_callback(argument, binds) } else { argument }
                });
                let arguments: Vec<Expression> = arguments.collect();
                let arguments = match self.viewed_object_operation(foreign, arguments, monotype) {
                    Ok(read) => return read,
                    Err(arguments) => arguments,
                };
                return self.foreign(foreign, arguments, monotype);
            }
            ExpressionKind::Reuse { .. }
            | ExpressionKind::UniqueEdge { .. }
            | ExpressionKind::UniqueEdges { .. } => {
                unreachable!("invariant violated: cells are reused only after simplification")
            }
            ExpressionKind::Apply { function, arguments } => {
                let function = self.expression(*function);
                let arguments = arguments.into_iter().map(|argument| self.expression(argument));
                let arguments: Vec<Expression> = arguments.collect();
                return self.apply(function, arguments, monotype);
            }
            ExpressionKind::Lambda { mut parameters, body } => {
                let mut body = self.expression(*body);
                while !matches!(body.kind, ExpressionKind::Lambda { .. })
                    && let Some(template) = chosen_lambda_parameter(&body, self.monotypes).cloned()
                {
                    let parameter = self.fresh(&template);
                    body = self.apply_chosen_lambdas(body, &parameter);
                    parameters.push(parameter);
                }
                if matches!(body.kind, ExpressionKind::Apply { .. })
                    && awaits_action(body.monotype, self.monotypes)
                    && is_deferrable(&body)
                    && let Some((argument, result)) = self.monotypes.function_parts(body.monotype)
                {
                    let name = self.monotypes.value_name(argument);
                    let parameter = self.fresh(&Local { id: LocalId(0), name, monotype: argument });
                    body = self.apply(body, vec![parameter.expression()], result);
                    parameters.push(parameter);
                }
                if let Some(function) = self.passed_on_to(&parameters, &body, monotype) {
                    return function;
                }
                ExpressionKind::Lambda { parameters, body: Box::new(body) }
            }
            ExpressionKind::Coerce(value) => {
                let mut value = self.expression(*value);
                if let ExpressionKind::Coerce(inner) = value.kind {
                    value = *inner;
                }
                return self.coerce(value, monotype);
            }
            ExpressionKind::Let { bindings, body } => {
                let scopes = self.recursive_scopes.len();
                if is_recursive_group(&bindings) {
                    self.recursive_scopes.extend(bindings.iter().map(|binding| binding.local.id));
                }
                let bindings = bindings.into_iter().map(|binding| Binding {
                    local: binding.local,
                    value: self.expression(binding.value),
                });
                let bindings: Vec<Binding> = bindings.collect();
                self.recursive_scopes.truncate(scopes);
                let recursive = is_recursive_group(&bindings);
                let mut bindings = bindings;
                let mut outer_constructions = vec![];
                for binding in &mut bindings {
                    self.remember_record_order(binding);
                    self.remember_unsafely_effectful(binding);
                    if !recursive {
                        outer_constructions.push(self.remember_construction(binding));
                    }
                    if !recursive && occurrences_up_to(&body, binding.local.id, 2).total > 1 {
                        let unit = Expression::new(ExpressionKind::Unit, binding.value.monotype);
                        let value = std::mem::replace(&mut binding.value, unit);
                        binding.value = self.shared_view(value);
                        self.remember_record_view(binding);
                    }
                }
                let body = self.expression(*body);
                self.forget_constructions(outer_constructions);
                return self.let_bindings(bindings, body);
            }
            ExpressionKind::If { condition, then, otherwise } => {
                let condition = self.expression(*condition);
                if let ExpressionKind::Literal(Literal::Boolean(value)) = condition.kind {
                    return self.expression(if value { *then } else { *otherwise });
                }
                let mut then = self.expression(*then);
                let mut otherwise = self.expression(*otherwise);
                if replaces_only_when_contained(&condition, &then, &otherwise) {
                    return then;
                }
                if is_discardable(&condition) {
                    settle(&mut then, &condition, true);
                    settle(&mut otherwise, &condition, false);
                }
                return self.boolean_choice(condition, then, otherwise, monotype);
            }
            ExpressionKind::Case { scrutinees, alternatives } if binds_only(&alternatives) => {
                let first = alternatives.into_iter().next();
                let alternative = first.expect("invariant violated: binds_only");
                let Guarded::Unconditional(body) = alternative.body else { unreachable!() };
                let bindings = self.pattern_bindings(alternative.patterns, scrutinees);
                let body = Expression::new(
                    ExpressionKind::Let { bindings, body: Box::new(body) },
                    monotype,
                );
                return self.expression(body);
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                let scrutinees = scrutinees.into_iter().map(|scrutinee| self.expression(scrutinee));
                let mut scrutinees: Vec<Expression> = scrutinees.collect();
                self.see_through_constructions(&mut scrutinees, &alternatives);
                if let Some(distributed) =
                    self.distribute_columns(&mut scrutinees, &alternatives, monotype)
                {
                    return choice_at_case(distributed, position);
                }
                if let [scrutinee] = scrutinees.as_slice()
                    && (self.is_constant_path(scrutinee) || is_built_record(scrutinee))
                    && let Some(fields) = destructured_fields(&alternatives)
                {
                    let bindings = fields.into_iter().map(|(label, local)| Binding {
                        value: Expression::new(
                            ExpressionKind::Access { record: Box::new(scrutinee.clone()), label },
                            local.monotype,
                        ),
                        local,
                    });
                    let bindings = bindings.collect();
                    let first = alternatives.into_iter().next();
                    let Some(Alternative { body: Guarded::Unconditional(body), .. }) = first else {
                        unreachable!("invariant violated: the one alternative was just matched")
                    };
                    let kind = ExpressionKind::Let { bindings, body: Box::new(body) };
                    return self.expression(Expression::new(kind, monotype));
                }
                let eliminated = self.eliminate_columns(scrutinees, alternatives);
                let (bindings, scrutinees, alternatives) = eliminated;
                let reached = reachable(alternatives);
                let alternatives = reached.into_iter().map(|alternative| Alternative {
                    patterns: alternative.patterns,
                    body: self.guarded(alternative.body),
                    position: alternative.position,
                });
                let alternatives: Vec<Alternative> = alternatives.collect();
                // Guards decided by folding may leave an alternative that shadows the rest.
                let alternatives = reachable(alternatives);
                // `case a, b of Just x, Just y -> …; _, _ -> f` met by `Nothing` leaves
                // `case b of _ -> f`, which no longer needs `b`.
                if binds_only(&alternatives) {
                    let first = alternatives.into_iter().next();
                    let Some(Alternative { patterns, body: Guarded::Unconditional(body), .. }) =
                        first
                    else {
                        unreachable!("invariant violated: binds_only")
                    };
                    let mut bindings = bindings;
                    bindings.extend(self.pattern_bindings(patterns, scrutinees));
                    return self.let_bindings(bindings, body);
                }
                if let [scrutinee] = scrutinees.as_slice()
                    && let Some(chosen) = self.three_way_case(scrutinee, &alternatives, monotype)
                {
                    return self.let_bindings(bindings, chosen);
                }
                if let Some(found) = self.found_element(&scrutinees, &alternatives, monotype) {
                    return self.let_bindings(bindings, found);
                }
                if let Some(chosen) = self.enumeration_case(&scrutinees, &alternatives, monotype) {
                    return self.let_bindings(bindings, chosen);
                }
                let case = match alternatives.first() {
                    None => Expression::new(
                        ExpressionKind::Fail(SmolStr::new_static(PATTERN_MATCH_FAILURE)),
                        monotype,
                    ),
                    Some(Alternative { body: Guarded::Unconditional(_), .. })
                        if scrutinees.is_empty() =>
                    {
                        let first = alternatives.into_iter().next();
                        let Some(Alternative { body: Guarded::Unconditional(body), .. }) = first
                        else {
                            unreachable!()
                        };
                        body
                    }
                    Some(_) => {
                        Expression::new(ExpressionKind::Case { scrutinees, alternatives }, monotype)
                    }
                };
                return self.let_bindings(bindings, case);
            }
            ExpressionKind::EffectPure(value) => {
                ExpressionKind::EffectPure(Box::new(self.expression(*value)))
            }
            ExpressionKind::EffectBind { action, local, body } => {
                let action = self.expression(*action);
                let action = self.run_action_copy(&action).unwrap_or(action);
                if matches!(action.kind, ExpressionKind::Foreign { foreign, .. } if *foreign == crate::foreign::APPENDER)
                {
                    self.appenders.insert(local.id);
                }
                let body = self.expression(*body);
                if self.appenders.contains(&local.id)
                    && occurrences_up_to(&body, local.id, 1).total == 0
                {
                    return body;
                }
                return self.effect_bind(action, local, body, monotype);
            }
            ExpressionKind::EffectEach { array, element, body, results } => {
                let array = self.expression(*array);
                let body = self.expression(*body);
                if results == Results::Discarded && self.runs_each_of_literal(&array, &body) {
                    return self.each_of_literal(array, element, body, monotype);
                }
                if results == Results::Discarded
                    && self.runs_each_in_branches(&array, &body, monotype)
                {
                    return self.each_in_branches(array, element, body, monotype);
                }
                ExpressionKind::EffectEach {
                    array: Box::new(array),
                    element,
                    body: Box::new(body),
                    results,
                }
            }
        };
        Expression::new(kind, monotype)
    }

    fn updates(&mut self, updates: Vec<RecordUpdate>) -> Vec<RecordUpdate> {
        let updates = updates.into_iter().map(|update| match update {
            RecordUpdate::Leaf { label, value } => {
                RecordUpdate::Leaf { label, value: self.expression(value) }
            }
            RecordUpdate::Branch { label, updates } => {
                RecordUpdate::Branch { label, updates: self.updates(updates) }
            }
        });
        updates.collect()
    }

    fn guarded(&mut self, guarded: Guarded) -> Guarded {
        match guarded {
            Guarded::Unconditional(body) => Guarded::Unconditional(self.expression(body)),
            Guarded::Guards(branches) => {
                let branches = branches.into_iter().map(|branch| {
                    let guards = branch.guards.into_iter().map(|guard| match guard {
                        Guard::Boolean(condition) => Guard::Boolean(self.expression(condition)),
                        Guard::Pattern { pattern, value } => {
                            Guard::Pattern { pattern, value: self.expression(value) }
                        }
                    });
                    let guards = guards.collect();
                    GuardedBranch { guards, body: self.expression(branch.body) }
                });
                let mut branches: Vec<GuardedBranch> = branches.collect();
                if let [contained, otherwise] = branches.as_slice()
                    && let [Guard::Boolean(condition)] = contained.guards.as_slice()
                    && otherwise.guards.is_empty()
                    && replaces_only_when_contained(condition, &contained.body, &otherwise.body)
                {
                    return Guarded::Unconditional(branches.swap_remove(0).body);
                }
                decided_guards(branches)
            }
        }
    }

    fn apply(
        &mut self,
        function: Expression,
        mut arguments: Vec<Expression>,
        monotype: crate::monotype::MonotypeId,
    ) -> Expression {
        let stored = std::mem::take(&mut self.stores_built);
        if arguments.is_empty() {
            return function;
        }
        if let [_] = arguments.as_slice()
            && self.bounces(&function)
        {
            let thunk = arguments.pop().expect("one thunk");
            return self.bounced(thunk, monotype);
        }
        match function.kind {
            ExpressionKind::Apply { function: inner, arguments: mut leading } => {
                leading.append(&mut arguments);
                let applied = self.apply(*inner, leading, monotype);
                // A partial application given its last arguments runs where it is written.
                match self.inlined_lines {
                    Some(_) => applied.located(function.position),
                    None => applied,
                }
            }
            ExpressionKind::Lambda { parameters, body } if self.fuel > 0 => {
                self.fuel -= 1;
                self.beta(parameters, *body, arguments, monotype)
            }
            ExpressionKind::Coerce(inner)
                if self.fuel > 0 && matches!(inner.kind, ExpressionKind::Lambda { .. }) =>
            {
                self.apply_coerced_lambda(*inner, function.monotype, arguments, monotype)
            }
            ExpressionKind::Coerce(inner)
                if self.changes_fixed_arrays(inner.monotype, function.monotype) =>
            {
                self.apply_coerced_function(*inner, function.monotype, arguments, monotype)
            }
            ExpressionKind::Let { bindings, body } => {
                let body = self.apply(*body, arguments, monotype);
                self.let_bindings(bindings, body)
            }
            ExpressionKind::If { .. } | ExpressionKind::Case { .. } => {
                self.apply_choice(function, arguments, monotype)
            }
            ExpressionKind::Foreign { foreign: Foreign::RunEffect, arguments: ref performed }
                if matches!(self.monotypes.get(monotype), Monotype::Effect(_))
                    && let [allocated] = performed.as_slice()
                    && let ExpressionKind::EffectBind { action, local, body } = &allocated.kind
                    && matches!(action.kind, ExpressionKind::Foreign { foreign, .. } if *foreign == crate::foreign::APPENDER)
                    && let ExpressionKind::EffectPure(value) = &body.kind =>
            {
                let (action, local) = ((**action).clone(), local.clone());
                let applied = self.apply((**value).clone(), arguments, monotype);
                self.effect_bind(action, local, applied, monotype)
            }
            ExpressionKind::Function(id) if self.fuel > 0 => {
                // A partial application inlines too: `beta` binds the given
                // arguments outside the lambda over the missing parameters.
                let inlined = self.inlinable(id).and_then(|function| {
                    (!function.parameters.is_empty()
                        && !self.keeps_table_call(id, function, &arguments)
                        && !self.keeps_loop_apart(id, function, &arguments))
                    .then(|| (function.parameters.clone(), function.body.clone()))
                });
                let inlined = match stored {
                    true => inlined,
                    false => inlined.or_else(|| self.evaluated_call(id, &arguments)),
                };
                let Some((parameters, body)) = inlined else {
                    if let Some(value) = self.evaluated_constant(id, &arguments, monotype) {
                        return value;
                    }
                    let arguments = match self.specialized_call(id, arguments, monotype) {
                        Ok(call) => return call,
                        Err(arguments) => arguments,
                    };
                    let arguments = match self.call_pattern_call(id, arguments, monotype) {
                        Ok(call) => return call,
                        Err(arguments) => arguments,
                    };
                    let function = Expression::new(ExpressionKind::Function(id), function.monotype);
                    let kind = ExpressionKind::Apply { function: Box::new(function), arguments };
                    return Expression::new(kind, monotype);
                };
                self.fuel -= 1;
                let mut renaming = FxHashMap::default();
                let parameters: Vec<Local> = parameters
                    .iter()
                    .map(|parameter| self.rename_binder(parameter, &mut renaming))
                    .collect();
                let mut body = self.inlined_body(id, body);
                self.rename(&mut body, &mut renaming);
                self.beta(parameters, body, arguments, monotype)
            }
            ExpressionKind::Access { .. }
                if self.fuel > 0
                    && let Some((parameters, body)) = self.constant_lambda(&function) =>
            {
                self.fuel -= 1;
                let mut renaming = FxHashMap::default();
                let parameters: Vec<Local> = parameters
                    .iter()
                    .map(|parameter| self.rename_binder(parameter, &mut renaming))
                    .collect();
                let mut body = body;
                self.rename(&mut body, &mut renaming);
                self.beta(parameters, body, arguments, monotype)
            }
            kind => {
                let function = Expression::new(kind, function.monotype);
                let kind = ExpressionKind::Apply { function: Box::new(function), arguments };
                Expression::new(kind, monotype)
            }
        }
    }

    /// A lambda seen as another representation of its type, such as a newtype
    /// over a function, takes its arguments in its own representation.
    fn apply_coerced_lambda(
        &mut self,
        lambda: Expression,
        coerced: MonotypeId,
        mut arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        let ExpressionKind::Lambda { parameters, body } = lambda.kind else {
            unreachable!("invariant violated: only a coerced lambda is applied through")
        };
        let taken = arguments.len().min(parameters.len());
        if crate::arity::arrows(self.monotypes, coerced) < taken {
            let kind = ExpressionKind::Lambda { parameters, body };
            let lambda = Expression::new(kind, lambda.monotype);
            let function = Expression::new(ExpressionKind::Coerce(Box::new(lambda)), coerced);
            let kind = ExpressionKind::Apply { function: Box::new(function), arguments };
            return Expression::new(kind, monotype);
        }
        self.fuel -= 1;
        let rest = arguments.split_off(taken);
        let arguments: Vec<Expression> = arguments
            .into_iter()
            .zip(&parameters)
            .map(|(argument, parameter)| self.coerce(argument, parameter.monotype))
            .collect();
        let result = self.monotypes.result_after(lambda.monotype, taken);
        let applied = self.beta(parameters, *body, arguments, result);
        let applied = self.coerce(applied, self.monotypes.result_after(coerced, taken));
        self.apply(applied, rest, monotype)
    }

    fn beta(
        &mut self,
        mut parameters: Vec<Local>,
        body: Expression,
        mut arguments: Vec<Expression>,
        monotype: crate::monotype::MonotypeId,
    ) -> Expression {
        let rest = if arguments.len() > parameters.len() {
            arguments.split_off(parameters.len())
        } else {
            vec![]
        };
        let remaining_parameters = parameters.split_off(arguments.len());
        let bindings: Vec<Binding> = parameters
            .into_iter()
            .zip(arguments)
            .map(|(local, value)| Binding { local, value })
            .collect();
        let mut body = body;
        if !remaining_parameters.is_empty() {
            let mut lambda_monotype = body.monotype;
            for parameter in remaining_parameters.iter().rev() {
                lambda_monotype =
                    self.monotypes.function_shared(parameter.monotype, lambda_monotype);
            }
            body = Expression::new(
                ExpressionKind::Lambda { parameters: remaining_parameters, body: Box::new(body) },
                lambda_monotype,
            );
        }
        let mut outer_constructions = vec![];
        for binding in &bindings {
            self.remember_record_order(binding);
            self.remember_unsafely_effectful(binding);
            outer_constructions.push(self.remember_construction(binding));
            self.pass_on_thunk_parameter(binding);
        }
        let (bindings, body) = self.substituted_constant_arrays(bindings, body);
        let body = self.expression(body);
        self.forget_constructions(outer_constructions);
        let result = self.let_bindings(bindings, body);
        self.apply(result, rest, monotype)
    }

    /// The bindings an alternative of variables and wildcards makes of the scrutinees it matches.
    fn pattern_bindings(
        &self,
        patterns: Vec<Pattern>,
        scrutinees: Vec<Expression>,
    ) -> Vec<Binding> {
        let bound = patterns.into_iter().zip(scrutinees);
        let bindings = bound.filter_map(|(pattern, value)| match pattern.kind {
            // A newtype pattern may bind the wrapped representation of a
            // recursive newtype, which the binding keeps.
            PatternKind::Variable(local)
                if !self.monotypes.same_without_causes(local.monotype, value.monotype) =>
            {
                let monotype = local.monotype;
                let kind = ExpressionKind::Coerce(Box::new(value));
                let value = Expression::new(kind, monotype);
                Some(Binding { local, value })
            }
            PatternKind::Variable(local) => Some(Binding { local, value }),
            _ => None,
        });
        bindings.collect()
    }

    fn let_bindings(&mut self, bindings: Vec<Binding>, body: Expression) -> Expression {
        stack::guarded(|| self.let_bindings_on_stack(bindings, body))
    }

    fn let_bindings_on_stack(&mut self, bindings: Vec<Binding>, body: Expression) -> Expression {
        let mut body = body;
        let mut kept = vec![];
        let recursive = is_recursive_group(&bindings);
        if !recursive
            && let Some(position) = bindings
                .iter()
                .position(|binding| matches!(binding.value.kind, ExpressionKind::Let { .. }))
        {
            return self.float_let(bindings, position, body);
        }
        if recursive {
            let (mut bindings, mut body) = (bindings, body);
            if self.inline_continuation_helper(&mut bindings, &mut body) {
                return self.let_bindings(bindings, body);
            }
            let (mut bindings, body) = self.specialize_local_calls(bindings, body);
            self.append_to_owned_arrays(&mut bindings);
            let (bindings, body) = self.specialize_call_patterns(bindings, body);
            bindings.iter().for_each(|binding| self.remember_unsafely_effectful(binding));
            let monotype = body.monotype;
            return Expression::new(
                ExpressionKind::Let { bindings, body: Box::new(body) },
                monotype,
            );
        }
        for binding in bindings.into_iter().rev() {
            // A cell helper's two uses are told from more.
            let helper = self.is_cell_helper(&binding.value);
            body = count_lengths_at_source(&binding, body);
            let uses = occurrences_up_to(&body, binding.local.id, if helper { 3 } else { 2 });
            if uses.total == 1
                && uses.under_lambda == 1
                && self.is_partial_application_with_work(&binding.value)
                && !kept
                    .iter()
                    .any(|kept: &Binding| mentions_any(&kept.value, std::slice::from_ref(&binding)))
            {
                let local = binding.local.id;
                let (arguments, partial) = self.bind_arguments(binding.value);
                body = substitute(body, local, &partial, self.monotypes);
                body = self.expression(body);
                kept.extend(arguments.into_iter().rev());
                continue;
            }
            // A record of trivial fields, such as a rank-N value's
            // specializations, is copied so that its field accesses resolve.
            let trivial_record = matches!(&binding.value.kind, ExpressionKind::Record(fields)
                if fields.iter().all(|(_, value)| is_trivial(value)));
            let substitutable = is_trivial(&binding.value)
                || matches!(binding.value.kind, ExpressionKind::Fail(_))
                || matches!(&binding.value.kind, ExpressionKind::EffectPure(value) if is_trivial(value))
                || trivial_record
                || self.is_constant_path(&binding.value)
                || self.is_coerced_record_read(&binding, &body)
                || constants::is_consumed_literal_array(&binding, &body, &|id| {
                    self.functions.size(id)
                })
                || uses.total == 0
                || (uses.total == 1
                    && (uses.under_lambda == 0 || self.does_no_work(&binding.value)))
                || (helper && uses.total == 2 && uses.applied == 2);
            let named_choice = self.is_named_choice(&binding, &body);
            let reused = uses.total > 1 || uses.under_lambda > 0;
            let materialized_at_each_use = reused && self.is_viewed_record(&binding.value);
            let view_field = uses.total > 0 && self.is_view_field(binding.local.id);
            let stays_bound = named_choice || materialized_at_each_use || view_field;
            let substitutable = substitutable && !stays_bound;
            let built_in_place = uses.total == 1
                && matches!(&body.kind, ExpressionKind::EffectBind { action, .. }
                    if matches!(action.kind, ExpressionKind::Local(id) if id == binding.local.id));
            if self.is_small_applied_lambda(&binding, &body)
                || self.is_small_run_action(&binding, &body)
                || self.is_continuation_helper(&binding, &[&body])
                || self.is_coerced_helper(&binding, &body)
                || (self.is_closed_tiny_lambda(&binding.value)
                    && passed_whole_at_most_once(&body, binding.local.id))
            {
                body = self.inline_applied(body, &binding);
                body = self.expression(body);
            } else if substitutable && (built_in_place || !runs_effect(self, &binding.value)) {
                if uses.total > 0 {
                    self.substituting_alias(&binding.local, &binding.value);
                    body = substitute(body, binding.local.id, &binding.value, self.monotypes);
                    body = self.expression(body);
                }
            } else if unpack::unpackable(&binding, &body, self.monotypes) {
                body = self.unpack(binding, body);
            } else if views::viewable(&binding, &body) {
                body = self.view(binding, body);
            } else if iterated::iterated_only(&binding, &body) {
                body = self.iterate_in_place(&binding, body);
            } else {
                // A lambda whose every call was evaluated is no longer needed.
                let called = occurrences_up_to(&body, binding.local.id, 1).total > 0;
                body = self.evaluated_local_calls(&binding, body);
                if !called || occurrences_up_to(&body, binding.local.id, 1).total > 0 {
                    read_field_through(&mut body, &binding);
                    kept.push(binding);
                }
            }
        }
        if kept.is_empty() {
            return body;
        }
        kept.reverse();
        let monotype = body.monotype;
        Expression::new(ExpressionKind::Let { bindings: kept, body: Box::new(body) }, monotype)
    }

    fn field_of(&mut self, record: Expression, label: SmolStr, monotype: MonotypeId) -> Expression {
        if matches!(record.kind, ExpressionKind::If { .. } | ExpressionKind::Case { .. })
            && self.monotypes.is_instantiated_record(record.monotype)
            && !self.whole.trampolines.is_empty()
        {
            return self.map_choices(record, monotype, &mut |simplifier, chosen| {
                simplifier.field_of(chosen, label.clone(), monotype)
            });
        }
        let record = match self.field_of_call(record, &label, monotype) {
            Ok(field) => return field,
            Err(record) => record,
        };
        if let Some(value) = self.constant_field(&record, &label)
            && (value.monotype == monotype || self.monotypes.function_parts(monotype).is_none())
        {
            return self.coerce(value, monotype);
        }
        let record = match self.read_through_coercion(record, &label, monotype) {
            Ok(read) => return read,
            Err(record) => record,
        };
        let record = match self.field_of_viewed_object(record, &label, monotype) {
            Ok(read) => return read,
            Err(record) => record,
        };
        project(record, label, monotype)
    }

    fn constant_field(&self, record: &Expression, label: &str) -> Option<Expression> {
        let ExpressionKind::Record(fields) = &self.constant_value(record)?.kind else {
            return None;
        };
        let (_, value) = fields.iter().find(|(field, _)| field == label)?;
        let value = self.constant_value(value)?;
        is_trivial(value).then(|| value.clone())
    }

    fn constant_value<'e>(&'e self, expression: &'e Expression) -> Option<&'e Expression> {
        match &expression.kind {
            ExpressionKind::Function(id) => {
                let function = self.functions.get(*id)?;
                if !function.parameters.is_empty() || self.functions.recursive(*id) {
                    return Some(expression);
                }
                self.constant_value(&function.body).or(Some(expression))
            }
            ExpressionKind::Coerce(value) => self.constant_value(value),
            ExpressionKind::Access { record, label } => {
                let ExpressionKind::Record(fields) = &self.constant_value(record)?.kind else {
                    return None;
                };
                let (_, value) = fields.iter().find(|(field, _)| field == label)?;
                self.constant_value(value)
            }
            ExpressionKind::Record(_) => Some(expression),
            _ if is_trivial(expression) => Some(expression),
            _ => None,
        }
    }

    fn constant_lambda(&self, field: &Expression) -> Option<(Vec<Local>, Expression)> {
        let ExpressionKind::Access { record, label } = &field.kind else { return None };
        if !self.monotypes.is_instantiated_record(record.monotype) {
            return None;
        }
        let ExpressionKind::Record(fields) = &self.constant_value(record)?.kind else {
            return None;
        };
        let (_, value) = fields.iter().find(|(name, _)| name == label)?;
        let ExpressionKind::Lambda { parameters, body } = &value.kind else { return None };
        let inlined = self.whole.trampolines.answers(body.monotype, self.monotypes)
            && is_within_size(value, INLINE_SIZE)
            && self.monotypes.same_without_causes(value.monotype, field.monotype);
        inlined.then(|| (parameters.clone(), body.as_ref().clone()))
    }

    fn is_constant_path(&self, expression: &Expression) -> bool {
        match &expression.kind {
            ExpressionKind::Access { record, .. } | ExpressionKind::Coerce(record) => {
                self.is_constant_path(record)
            }
            ExpressionKind::Function(id) => {
                self.functions.get(*id).is_some_and(|function| function.parameters.is_empty())
            }
            _ => false,
        }
    }

    /// Whether a binding names an `if` or a `case` that its body uses once, other than as what
    /// it chooses on: Go assigns the choice to a variable either way, and the binding's name
    /// says what it holds, `discount` rather than `result`.
    fn is_named_choice(&self, binding: &Binding, body: &Expression) -> bool {
        let kind = &binding.value.kind;
        let choice = matches!(kind, ExpressionKind::If { .. } | ExpressionKind::Case { .. });
        choice
            && !is_vague(&binding.local.name)
            && !self.is_made_up(&binding.local.name, binding.local.monotype)
            && !matches!(self.monotypes.get(binding.local.monotype), Monotype::Unit)
            && !chooses_on(body, binding.local.id)
    }

    /// A small local function over a mutable array of its surroundings, such as a `where`
    /// helper that peeks with a default, is inlined at each of its calls when it is only ever
    /// called. Its accesses are then seen where it is called, next to the caller's own, so that
    /// accesses of the same indices share their bounds tests (emit/guards.rs). So is a tiny
    /// helper, `meanOf totals = totals.sum / totals.count`, which costs less copied than called
    /// with its arguments built for it. Any other helper stays one function.
    fn is_small_applied_lambda(&self, binding: &Binding, body: &Expression) -> bool {
        let ExpressionKind::Lambda { parameters, .. } = &binding.value.kind else { return false };
        let mutable = |monotype: &Monotype| matches!(monotype, Monotype::MutableArray(_));
        let mutable_parameter = |parameter: &Local| mutable(self.monotypes.get(parameter.monotype));
        // The array may as well be passed, `peekOr0 index array`, when the helper only reads
        // it: a helper that writes a passed array stays a function over its slice.
        let passed_array = parameters.iter().any(mutable_parameter);
        let over_mutable_array = captures_free(&binding.value, self.monotypes, mutable)
            || (passed_array && only_reads_arrays(&binding.value));
        let tiny = is_within_size(&binding.value, TINY_HELPER) && only_computes(&binding.value);
        let worth_copying = over_mutable_array || tiny;
        self.fuel > 0
            && is_within_size(&binding.value, INLINE_SIZE)
            && worth_copying
            && !can_fail(&binding.value)
            && !runs_any_effect(&binding.value)
            && only_called(body, binding.local.id, parameters.len())
    }

    fn is_small_run_action(&self, binding: &Binding, body: &Expression) -> bool {
        let action = matches!(self.monotypes.get(binding.local.monotype), Monotype::Effect(_));
        let cell = |monotype: &Monotype| {
            matches!(monotype, Monotype::MutableArray(_) | Monotype::Reference(_))
        };
        action
            && self.fuel > 0
            && is_within_size(&binding.value, INLINE_SIZE)
            && captures_free(&binding.value, self.monotypes, cell)
            && only_reads_arrays(&binding.value)
            && !can_fail(&binding.value)
            && !runs_any_effect(&binding.value)
            && only_run(body, binding.local.id)
    }

    /// A tiny lambda that captures nothing, such as a `where` helper `square n = n * n`, is
    /// copied wherever it is used, also where it is passed on: a function that takes it then
    /// sees which function it is, and is specialized for it.
    fn is_closed_tiny_lambda(&self, value: &Expression) -> bool {
        matches!(value.kind, ExpressionKind::Lambda { .. })
            && self.fuel > 0
            && is_within_size(value, TINY_HELPER)
            && only_computes(value)
            && !can_fail(value)
            && !runs_any_effect(value)
            && free_locals(value).is_empty()
    }

    /// The body with each call of the binding's lambda given a copy of the lambda with fresh
    /// binders.
    fn inline_applied(&mut self, mut body: Expression, binding: &Binding) -> Expression {
        if let ExpressionKind::Local(id) = body.kind
            && id == binding.local.id
        {
            let mut copy = binding.value.clone();
            self.rename(&mut copy, &mut FxHashMap::default());
            return copy;
        }
        for_each_child_mut(&mut body, &mut |child| {
            let placeholder = Expression::new(ExpressionKind::Unit, child.monotype);
            let taken = std::mem::replace(child, placeholder);
            *child = self.inline_applied(taken, binding);
        });
        body
    }

    /// A small lambda that reads or writes a reference cell of its
    /// surroundings, which is inlined where it is called (never passed) at
    /// both of two uses. Inlined, it leaves the cell in one Go function, where
    /// the cell can stay a plain local (emit/references.rs); lifted, it would
    /// take the cell as a parameter and keep it in memory. A lambda passed as
    /// a value would become two closures that `unsafeRefEq` tells apart, and
    /// one that performs effects through `unsafePerformEffect` keeps them
    /// where JavaScript runs them.
    fn is_cell_helper(&self, value: &Expression) -> bool {
        matches!(value.kind, ExpressionKind::Lambda { .. })
            && is_within_size(value, INLINE_SIZE)
            && captures_reference(value, self.monotypes)
            && !can_fail(value)
            && !runs_any_effect(value)
    }

    fn is_partial_application_with_work(&self, expression: &Expression) -> bool {
        let ExpressionKind::Apply { function, arguments } = &expression.kind else { return false };
        let ExpressionKind::Function(id) = function.kind else { return false };
        let count = self.functions.parameter_count(id);
        count.is_some_and(|count| arguments.len() < count)
            && arguments.iter().any(|argument| !is_trivial(argument))
    }

    fn bind_arguments(&mut self, application: Expression) -> (Vec<Binding>, Expression) {
        let Expression { kind, monotype, position } = application;
        let ExpressionKind::Apply { function, arguments } = kind else {
            unreachable!("invariant violated: a partial application that is no application")
        };
        let ExpressionKind::Function(id) = function.kind else {
            unreachable!("invariant violated: a partial application of no known function")
        };
        let names: Vec<SmolStr> = match self.functions.get(id) {
            Some(callee) => {
                callee.parameters.iter().map(|parameter| parameter.name.clone()).collect()
            }
            None => vec![],
        };
        let mut bindings = vec![];
        let arguments = arguments.into_iter().enumerate().map(|(index, argument)| {
            if is_trivial(&argument) {
                return argument;
            }
            let name = names.get(index).cloned().unwrap_or_else(|| SmolStr::new_static("argument"));
            let template = Local { id: LocalId(0), name, monotype: argument.monotype };
            let local = self.fresh(&template);
            let reference = local.expression();
            bindings.push(Binding { local, value: argument });
            reference
        });
        let arguments = arguments.collect();
        let kind = ExpressionKind::Apply { function, arguments };
        (bindings, Expression { kind, monotype, position })
    }

    /// A field of a record coerced to another record type is the field of the
    /// original, coerced. A coercion converts an erased field when it reads
    /// it, and `Data.Variant` reads a payload at a type only after checking
    /// the label that promises it.
    fn read_through_coercion(
        &mut self,
        record: Expression,
        label: &SmolStr,
        monotype: MonotypeId,
    ) -> Result<Expression, Expression> {
        let ExpressionKind::Coerce(source) = &record.kind else { return Err(record) };
        let Monotype::Record(from) = self.monotypes.get(source.monotype) else {
            return Err(record);
        };
        let Monotype::Record(_) = self.monotypes.get(record.monotype) else {
            return Err(record);
        };
        let Some(field) = from.iter().find(|field| field.label == *label) else {
            return Err(record);
        };
        let field_monotype = field.monotype;
        let ExpressionKind::Coerce(source) = record.kind else {
            unreachable!("invariant violated: the record was just matched as a coercion")
        };
        let read = project(*source, label.clone(), field_monotype);
        Ok(self.coerce(read, monotype))
    }

    /// A binding of a trivial record coerced to another record type, whose
    /// every use reads a field: each read converts only its own field.
    fn is_coerced_record_read(&self, binding: &Binding, body: &Expression) -> bool {
        let ExpressionKind::Coerce(source) = &binding.value.kind else { return false };
        is_trivial(source)
            && matches!(self.monotypes.get(source.monotype), Monotype::Record(_))
            && matches!(self.monotypes.get(binding.value.monotype), Monotype::Record(_))
            && unpack::only_read(binding, body, self.monotypes)
    }

    /// `let a = (let b = e in v)` binds `b` before `a`, which evaluates `e`
    /// when it did and lets `a` be judged by `v` alone.
    fn float_let(
        &mut self,
        mut bindings: Vec<Binding>,
        position: usize,
        body: Expression,
    ) -> Expression {
        let mut rest = bindings.split_off(position);
        let value = std::mem::replace(
            &mut rest[0].value,
            Expression::new(ExpressionKind::Unit, body.monotype),
        );
        let ExpressionKind::Let { bindings: inner, body: value } = value.kind else {
            unreachable!("invariant violated: the floated binding holds a let")
        };
        rest[0].value = *value;
        let body = self.let_bindings(rest, body);
        let body = self.let_bindings(inner, body);
        self.let_bindings(bindings, body)
    }
}

/// The first parameter of the lambdas that an expression chooses between, when
/// it does nothing else: its conditions, scrutinees and bindings are cheap and
/// cannot fail, so every application may repeat them instead of sharing the
/// chosen lambda.
fn chosen_lambda_parameter<'e>(
    expression: &'e Expression,
    monotypes: &Monotypes,
) -> Option<&'e Local> {
    match &expression.kind {
        ExpressionKind::Lambda { parameters, .. } => parameters.first(),
        ExpressionKind::Let { bindings, body } => {
            let one_shot = awaits_action(expression.monotype, monotypes);
            let repeatable = |value: &Expression| {
                is_cheap(value)
                    || matches!(value.kind, ExpressionKind::Lambda { .. })
                    || (one_shot && (is_deferrable(value) || builds_action(value, monotypes)))
            };
            bindings.iter().all(|binding| repeatable(&binding.value)).then_some(())?;
            chosen_lambda_parameter(body, monotypes)
        }
        ExpressionKind::If { condition, then, otherwise } => {
            is_cheap(condition).then_some(())?;
            chosen_lambda_parameter(otherwise, monotypes)?;
            chosen_lambda_parameter(then, monotypes)
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            scrutinees.iter().all(is_cheap).then_some(())?;
            let mut chosen = None;
            for alternative in alternatives {
                match &alternative.body {
                    Guarded::Unconditional(body) => {
                        chosen = chosen.or(Some(chosen_lambda_parameter(body, monotypes)?));
                    }
                    Guarded::Guards(branches) => {
                        for branch in branches {
                            let cheap = branch.guards.iter().all(|guard| is_cheap(guard.value()));
                            cheap.then_some(())?;
                            let lambda = chosen_lambda_parameter(&branch.body, monotypes)?;
                            chosen = chosen.or(Some(lambda));
                        }
                    }
                }
            }
            chosen
        }
        _ => None,
    }
}

fn destructured_fields(alternatives: &[Alternative]) -> Option<Vec<(SmolStr, Local)>> {
    let [Alternative { patterns, body: Guarded::Unconditional(_), .. }] = alternatives else {
        return None;
    };
    let [Pattern { kind: PatternKind::Record(fields), .. }] = patterns.as_slice() else {
        return None;
    };
    let mut bound = vec![];
    for (label, pattern) in fields {
        match &pattern.kind {
            PatternKind::Variable(local) => bound.push((label.clone(), local.clone())),
            PatternKind::Wildcard => {}
            _ => return None,
        }
    }
    Some(bound)
}

fn builds_action(value: &Expression, monotypes: &Monotypes) -> bool {
    matches!(monotypes.get(value.monotype), Monotype::Effect(_)) && !runs_any_effect(value)
}

fn awaits_action(monotype: MonotypeId, monotypes: &Monotypes) -> bool {
    monotypes
        .function_parts(monotype)
        .is_some_and(|(_, result)| matches!(monotypes.get(result), Monotype::Effect(_)))
}

/// A field of a record that was just built is the field's value, once the
/// other fields' values can be dropped.
fn project(record: Expression, label: SmolStr, monotype: MonotypeId) -> Expression {
    match record.kind {
        ExpressionKind::Record(fields)
            if fields.iter().all(|(field, value)| *field == label || is_discardable(value)) =>
        {
            let (_, value) = fields
                .into_iter()
                .find(|(field, _)| *field == label)
                .expect("invariant violated: a record has the field its type promises");
            value
        }
        ExpressionKind::Let { bindings, body } => {
            let body = project(*body, label, monotype);
            Expression::new(ExpressionKind::Let { bindings, body: Box::new(body) }, monotype)
        }
        kind => {
            let record = Expression::new(kind, record.monotype);
            Expression::new(ExpressionKind::Access { record: Box::new(record), label }, monotype)
        }
    }
}

impl KnownFunctions for Simplifier<'_> {
    fn known(&self, id: FunctionId) -> Option<&Function> {
        self.functions.get(id)
    }

    fn is_recursive(&self, id: FunctionId) -> bool {
        self.functions.recursive(id)
    }

    fn runs_effect_when_applied(&self, local: LocalId) -> bool {
        self.is_unsafely_effectful(local)
    }

    fn is_total_library_operation(&self, id: FunctionId) -> bool {
        self.whole.tree_operations.contains(&id)
    }

    fn is_terminating_local(&self, local: LocalId) -> bool {
        self.is_terminating(local)
    }

    fn is_function_valued(&self, monotype: MonotypeId) -> bool {
        self.monotypes.function_parts(monotype).is_some()
    }
}

/// The locals that the tree operations bind, as written in the library, such as `insert`'s `go`:
/// before simplification copies any other code into them.
fn terminating_locals(
    functions: &[Function],
    tree_operations: &FxHashSet<FunctionId>,
) -> FxHashSet<LocalId> {
    let mut locals = FxHashSet::default();
    for id in tree_operations {
        visit(&functions[id.0 as usize].body, &mut |node| {
            if let ExpressionKind::Let { bindings, .. } = &node.kind {
                locals.extend(bindings.iter().map(|binding| binding.local.id));
            }
        });
    }
    locals
}

fn read_field_through(body: &mut Expression, binding: &Binding) {
    let ExpressionKind::Access { record, label } = &binding.value.kind else { return };
    let ExpressionKind::Local(record) = record.kind else { return };
    replace_field_read(body, record, label, &binding.local);
}

fn replace_field_read(expression: &mut Expression, record: LocalId, label: &str, local: &Local) {
    if let ExpressionKind::Access { record: read, label: read_label } = &expression.kind
        && matches!(read.kind, ExpressionKind::Local(id) if id == record)
        && read_label == label
        && expression.monotype == local.monotype
    {
        let position = expression.position;
        *expression = Expression { position, ..local.expression() };
        return;
    }
    for_each_child_mut(expression, &mut |child| replace_field_read(child, record, label, local));
}

fn substitute(
    expression: Expression,
    local: LocalId,
    value: &Expression,
    monotypes: &Monotypes,
) -> Expression {
    let mut expression = expression;
    substitute_in_place(&mut expression, local, value, monotypes);
    expression
}

fn substitute_in_place(
    expression: &mut Expression,
    local: LocalId,
    value: &Expression,
    monotypes: &Monotypes,
) {
    if let ExpressionKind::Local(id) = expression.kind
        && id == local
    {
        // The reference may expect another representation of the same value,
        // as a newtype constructor's result does a recursive newtype.
        let monotype = expression.monotype;
        *expression = value.clone();
        if !monotypes.same_without_causes(expression.monotype, monotype) {
            let placeholder = Expression::new(ExpressionKind::Unit, monotype);
            let coerced = std::mem::replace(expression, placeholder);
            expression.kind = ExpressionKind::Coerce(Box::new(coerced));
        }
        return;
    }
    for_each_child_mut(expression, &mut |child| {
        substitute_in_place(child, local, value, monotypes)
    });
}

/// Whether the local is passed on whole, not called, at most once. unsafeRefEq tells two copies
/// of a lambda apart, so a lambda passed on twice, `[ kitchen, garden, kitchen ]`, stays one
/// function that both places share.
fn passed_whole_at_most_once(body: &Expression, local: LocalId) -> bool {
    let uses = occurrences_up_to(body, local, usize::MAX);
    uses.total - uses.applied <= 1
}

/// Whether the expression only computes a value: it neither builds nor runs an action, nor
/// throws, so that a copy of it adds no effect and no failure.
fn only_computes(expression: &Expression) -> bool {
    let mut computes = true;
    visit(expression, &mut |node| {
        computes &= !matches!(
            node.kind,
            ExpressionKind::Foreign {
                foreign: Foreign::Throw | Foreign::Crash | Foreign::Perform { .. },
                ..
            } | ExpressionKind::EffectPure(_)
                | ExpressionKind::EffectBind { .. }
                | ExpressionKind::EffectEach { .. }
                | ExpressionKind::Fail(_)
        );
    });
    computes
}

/// Whether the expression runs a loop whose body it holds, more than `sum`'s `+` or `elem`'s
/// `==`: a copy of it repeats that body at every call. A loop over a callback it is passed or a
/// known function, or with a body of a few nodes, is copied so that it fuses where it is used.
fn runs_own_loop(expression: &Expression) -> bool {
    let holds_body = |body: &Expression| !is_within_size(body, COPIED_LOOP_BODY);
    let mut loops = false;
    visit(expression, &mut |node| {
        loops |= match &node.kind {
            ExpressionKind::Foreign {
                foreign: Foreign::Call { boundary: Boundary { iteration: Some(_), .. }, .. },
                arguments,
            } => arguments.first().is_some_and(|callback| {
                matches!(&callback.kind, ExpressionKind::Lambda { body, .. } if holds_body(body))
            }),
            ExpressionKind::EffectEach { body, .. } => holds_body(body),
            _ => false,
        };
    });
    loops
}

fn runs_effect_loop(expression: &Expression) -> bool {
    let mut loops = false;
    visit(expression, &mut |node| {
        loops |= matches!(
            &node.kind,
            ExpressionKind::Foreign {
                foreign: Foreign::Perform { boundary: Boundary { iteration: Some(_), .. }, .. }
                    | Foreign::EffectFor
                    | Foreign::EffectForEach
                    | Foreign::EffectForArray
                    | Foreign::EffectForArrayWithIndex
                    | Foreign::EffectForArrayResults
                    | Foreign::EffectTraverseArray
                    | Foreign::EffectTraverseArrayWithIndex
                    | Foreign::EffectTraverseArrayResults
                    | Foreign::EffectFoldArray
                    | Foreign::EffectWhile
                    | Foreign::EffectUntil,
                ..
            } | ExpressionKind::EffectEach { .. }
        );
    });
    loops
}

/// Whether every action the expression performs on a mutable array reads it.
fn only_run(expression: &Expression, local: LocalId) -> bool {
    match &expression.kind {
        ExpressionKind::Local(id) => *id != local,
        ExpressionKind::EffectBind { action, body, .. } if matches!(action.kind, ExpressionKind::Local(id) if id == local) => {
            only_run(body, local)
        }
        _ => {
            let mut run = true;
            for_each_child(expression, &mut |child| run &= only_run(child, local));
            run
        }
    }
}

fn only_reads_arrays(expression: &Expression) -> bool {
    let mut reads_only = true;
    visit(expression, &mut |node| {
        if let ExpressionKind::Foreign { foreign, .. } = &node.kind
            && let Foreign::Perform { function, .. } = foreign
        {
            reads_only &=
                function.name.starts_with("Peek") || matches!(function.name, "Within" | "Length");
        }
    });
    reads_only
}

/// Whether `expression` chooses on `local`: an `if` on it, or a `case` of it.
fn chooses_on(expression: &Expression, local: LocalId) -> bool {
    let mut found = false;
    visit(expression, &mut |node| match &node.kind {
        ExpressionKind::If { condition, .. } => {
            found |= matches!(condition.kind, ExpressionKind::Local(id) if id == local)
        }
        ExpressionKind::Case { scrutinees, .. } => {
            found |= scrutinees
                .iter()
                .any(|scrutinee| matches!(scrutinee.kind, ExpressionKind::Local(id) if id == local))
        }
        // An enumeration's value compared with a constructor, as its derived `eq` is.
        ExpressionKind::Foreign {
            foreign:
                Foreign::Operator(crate::foreign::Operator::Compare(
                    crate::foreign::Comparison::Equal | crate::foreign::Comparison::NotEqual,
                )),
            arguments,
        } => {
            let is_local = |argument: &Expression| matches!(argument.kind, ExpressionKind::Local(id) if id == local);
            let is_constructor = |argument: &Expression| matches!(&argument.kind, ExpressionKind::Construct { arguments, .. } if arguments.is_empty());
            found |= matches!(arguments.as_slice(), [left, right]
                if is_local(left) && is_constructor(right) || is_constructor(left) && is_local(right));
        }
        _ => {}
    });
    found
}

/// Whether `if contains pattern text then replaceAll pattern replacement text else text` is
/// `replaceAll pattern replacement text`: a text without the pattern is its own replacement, so
/// the test only scans the text once more. The plain replacement then joins the chains of
/// replacements that are written in one pass.
fn replaces_only_when_contained(
    condition: &Expression,
    then: &Expression,
    otherwise: &Expression,
) -> bool {
    let ExpressionKind::Foreign { foreign: tested, arguments: tested_arguments } = &condition.kind
    else {
        return false;
    };
    let ExpressionKind::Foreign { foreign: replaced, arguments: replaced_arguments } = &then.kind
    else {
        return false;
    };
    let ([pattern, text], [replaced_pattern, _, replaced_text]) =
        (tested_arguments.as_slice(), replaced_arguments.as_slice())
    else {
        return false;
    };
    tested.calls(CODE_UNIT_CONTAINS)
        && replaced.calls(STRING_REPLACE_ALL)
        && matches!(pattern.kind, ExpressionKind::Literal(Literal::String(_)))
        && matches!(text.kind, ExpressionKind::Local(_))
        && pattern == replaced_pattern
        && text == replaced_text
        && text == otherwise
}

/// Each test of `condition` within a branch that `condition` being `truth` leads to, as the
/// branch that `truth` takes: a discardable condition reads values that never change.
fn settle(expression: &mut Expression, condition: &Expression, truth: bool) {
    if let ExpressionKind::If { condition: tested, then, otherwise } = &mut expression.kind
        && **tested == *condition
    {
        let chosen = if truth { then } else { otherwise };
        let unit = Expression::new(ExpressionKind::Unit, chosen.monotype);
        *expression = std::mem::replace(chosen.as_mut(), unit);
        return settle(expression, condition, truth);
    }
    for_each_child_mut(expression, &mut |child| settle(child, condition, truth));
}

fn prune(functions: Vec<Function>, entry: FunctionId) -> Program {
    prune_unreachable(functions, entry).0
}

/// The case distributed into its scrutinee's choice, the choice under the lets the distribution
/// binds written where the case is, as the lets are: `index xs (length xs - 1)`'s bounds test is the
/// test of `case Array.last xs of`.
fn choice_at_case(mut distributed: Expression, position: Option<SourcePosition>) -> Expression {
    let mut choice = &mut distributed;
    while let ExpressionKind::Let { body, .. } = &mut choice.kind {
        choice = body;
    }
    choice.position = choice.position.or(position);
    distributed
}

/// A record literal whose fields can be read one by one: a case that takes it apart reads each
/// field it binds from the literal, and the others are dropped.
fn is_built_record(expression: &Expression) -> bool {
    matches!(&expression.kind, ExpressionKind::Record(fields)
        if fields.iter().all(|(_, value)| is_discardable(value)))
}

impl Simplifier<'_> {
    /// Whether calls of the function stay calls: it is neither copied into its callers nor
    /// specialised to their arguments.
    pub(super) fn keeps_calls(&self, id: FunctionId) -> bool {
        self.whole.calls_kept.contains(&id)
    }
}
