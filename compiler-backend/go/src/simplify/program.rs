//! What the simplifications of a program's functions share while they run side by side: the
//! functions each finished, the copies they made, the facts they noted about their locals, the
//! answers they remembered, and the ids they take their new locals from.
//!
//! The functions are simplified a component of the reference graph at a time, callees first; one
//! component's simplification is a piece of *work*, numbered in the order a single thread does
//! them. A piece of work reads only what the work before it in that order left behind, so that it
//! comes out the same whichever thread runs it and whatever runs beside it: the bodies of its
//! callees, which finished before it began; the facts about the locals of those bodies, which their
//! work noted; and the copies and answers remembered for a function it calls with known arguments,
//! which it reads only once every earlier piece of work that could ask about that function has
//! finished ([`super::schedule`]). Locals, copies and new types take ids that tell the work that
//! made them, and end up with the ids one thread would have given them ([`super::renumber`]).

use std::sync::atomic::{AtomicU32, AtomicUsize, Ordering};
use std::sync::{Mutex, OnceLock, RwLock};

use files::FileId;
use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::AdoptedName;
use super::arguments::ArgumentSpecializations;
use super::call_patterns::CallPatternCopies;
use super::schedule::Schedule;
use crate::monomorphic::{
    Expression, Function, FunctionId, FunctionSpelling, Local, LocalId, SourcePosition,
};
use crate::monotype::Monotypes;
use crate::suspension::Suspension;

/// The program being simplified, as every piece of work sees it.
pub(super) struct Whole<'m> {
    pub(super) entry: FunctionId,
    pub(super) monotypes: &'m Monotypes,
    pub(super) calls_kept: &'m FxHashSet<FunctionId>,
    pub(super) tree_operations: &'m FxHashSet<FunctionId>,
    pub(super) writes: crate::ownership::Writes,
    /// Whether functions are copied for the known arguments their calls pass.
    pub(super) specialize_calls: bool,
    /// The functions whose inlined code names its own lines, when every statement names one.
    pub(super) keeping_lines: Option<FxHashSet<FunctionId>>,
    /// The file of the entry point, when every statement names its line.
    pub(super) entry_file: Option<FileId>,
    pub(super) suspension: Suspension,
    pub(super) trampolines: &'m super::trampolines::Trampolines,
    /// How many functions the program has; each copy of one has an id after them.
    pub(super) originals: u32,
    pub(super) component_of: Vec<u32>,
    pub(super) uses: Vec<usize>,
    /// Whether each function lies on a cycle of calls, before simplification.
    pub(super) recursive: Vec<bool>,
    pub(super) finished: Vec<OnceLock<Finished>>,
    pub(super) copies: boxcar::Vec<Copy>,
    /// The facts each piece of work noted about its locals, once it finished.
    pub(super) facts: Vec<OnceLock<LocalFacts>>,
    pub(super) thunk_parameters: FxHashSet<LocalId>,
    pub(super) terminating_locals: FxHashSet<LocalId>,
    /// The piece of work that simplifies the function each local of the program is bound in.
    local_work: Vec<u32>,
    pub(super) locals: LocalSpace,
    /// The ranges of ids each piece of work took for its locals, with how many of each it used.
    pub(super) taken: Vec<OnceLock<Vec<(u32, u32)>>>,
    pub(super) remembered: Mutex<Remembered>,
    /// Where choices stay that a piece of work found ([`super::InlinedLines`]), with the first
    /// piece of work that found each.
    choices: RwLock<FxHashMap<SourcePosition, u32>>,
    /// How the names of the copies were formed, with the piece of work that first named each.
    spellings: Mutex<FxHashMap<SmolStr, (Made, FunctionSpelling)>>,
    /// Whether one thread does every piece of work, one after another: each then hands the
    /// next the facts and choices it noted, as one simplification of the whole program would.
    pub(super) alone: bool,
    /// What the last piece of work handed on, when one thread does them all.
    pub(super) handed_on: Mutex<Option<HandedOn>>,
    pub(super) schedule: Schedule,
}

/// The facts about locals and the choices found to stay so far, which one thread doing every piece
/// of work hands from each to the next.
#[derive(Default)]
pub(super) struct HandedOn {
    pub(super) facts: LocalFacts,
    pub(super) choices: FxHashSet<SourcePosition>,
}

/// A function as its piece of work left it.
pub(super) struct Finished {
    pub(super) function: Function,
    pub(super) size: usize,
    pub(super) recursive: bool,
}

/// A copy of a function made for the arguments of some of its calls.
pub(super) struct Copy {
    /// The copy, once simplified.
    pub(super) function: OnceLock<Function>,
    pub(super) size: AtomicUsize,
    pub(super) recursive: bool,
    pub(super) uses: usize,
    /// The function of the program the copy was made of, through copies of copies.
    pub(super) original: FunctionId,
    pub(super) made: Made,
}

/// Where in the work done one piece after another something was made: the piece of work, and
/// how many it had made before.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub(super) struct Made {
    pub(super) work: u32,
    pub(super) order: u32,
}

/// What simplification notes about locals, which later simplification reads.
#[derive(Default)]
pub(super) struct LocalFacts {
    pub(super) record_orders: FxHashMap<LocalId, Vec<SmolStr>>,
    pub(super) narrowed_records: FxHashMap<LocalId, Expression>,
    pub(super) record_views: FxHashMap<LocalId, Expression>,
    pub(super) view_fields: FxHashSet<LocalId>,
    pub(super) unsafely_effectful_locals: FxHashSet<LocalId>,
    pub(super) thunk_parameters: FxHashSet<LocalId>,
    pub(super) terminating_locals: FxHashSet<LocalId>,
    pub(super) names: FxHashMap<LocalId, AdoptedName>,
    pub(super) copies: FxHashSet<LocalId>,
    pub(super) forwarded: FxHashMap<LocalId, LocalId>,
    pub(super) appenders: FxHashSet<LocalId>,
}

impl LocalFacts {
    pub(super) fn is_empty(&self) -> bool {
        self.record_orders.is_empty()
            && self.narrowed_records.is_empty()
            && self.record_views.is_empty()
            && self.view_fields.is_empty()
            && self.unsafely_effectful_locals.is_empty()
            && self.thunk_parameters.is_empty()
            && self.terminating_locals.is_empty()
            && self.names.is_empty()
            && self.copies.is_empty()
            && self.forwarded.is_empty()
            && self.appenders.is_empty()
    }

    /// Adds the facts another piece of work noted, about locals of its own.
    pub(super) fn absorb(&mut self, other: LocalFacts) {
        self.record_orders.extend(other.record_orders);
        self.narrowed_records.extend(other.narrowed_records);
        self.record_views.extend(other.record_views);
        self.view_fields.extend(other.view_fields);
        self.unsafely_effectful_locals.extend(other.unsafely_effectful_locals);
        self.thunk_parameters.extend(other.thunk_parameters);
        self.terminating_locals.extend(other.terminating_locals);
        self.names.extend(other.names);
        self.copies.extend(other.copies);
        self.forwarded.extend(other.forwarded);
        self.appenders.extend(other.appenders);
    }
}

/// The answers simplification remembers for calls with known arguments, shared by every piece of
/// work that makes them.
#[derive(Default)]
pub(super) struct Remembered {
    pub(super) argument_specializations: ArgumentSpecializations,
    pub(super) call_pattern_copies: CallPatternCopies,
    /// What calls with constant arguments evaluated to at compile time, when that is a constant.
    pub(super) evaluated_constants:
        FxHashMap<(FunctionId, Vec<Expression>, Option<SmolStr>), Evaluated>,
}

/// What a call with constant arguments evaluated to.
pub(super) enum Evaluated {
    /// The piece of work evaluating it has yet to say; once it finished without saying, the call
    /// is no constant.
    Pending(u32),
    Done(Option<Expression>),
}

/// The inputs of [`Whole::new`] that describe the program rather than its functions.
pub(super) struct Described<'m> {
    pub(super) entry: FunctionId,
    pub(super) monotypes: &'m Monotypes,
    pub(super) calls_kept: &'m FxHashSet<FunctionId>,
    pub(super) tree_operations: &'m FxHashSet<FunctionId>,
    pub(super) writes: crate::ownership::Writes,
    pub(super) specialize_calls: bool,
    pub(super) keeping_lines: Option<FxHashSet<FunctionId>>,
    pub(super) entry_file: Option<FileId>,
    pub(super) suspension: Suspension,
    pub(super) trampolines: &'m super::trampolines::Trampolines,
    pub(super) thunk_parameters: FxHashSet<LocalId>,
    pub(super) terminating_locals: FxHashSet<LocalId>,
    pub(super) next_local: u32,
    pub(super) threads: usize,
}

impl<'m> Whole<'m> {
    pub(super) fn new(
        described: Described<'m>,
        functions: &[Function],
        components: &[Vec<usize>],
        references: &[Vec<usize>],
    ) -> Whole<'m> {
        let Described {
            entry,
            monotypes,
            calls_kept,
            tree_operations,
            writes,
            specialize_calls,
            keeping_lines,
            entry_file,
            suspension,
            trampolines,
            thunk_parameters,
            terminating_locals,
            next_local,
            threads,
        } = described;
        let alone = threads <= 1;
        let mut component_of = vec![0; functions.len()];
        for (index, component) in components.iter().enumerate() {
            for &member in component {
                component_of[member] = index as u32;
            }
        }
        let recursive = crate::graph::on_cycles(references, components);
        let mut uses = vec![0usize; functions.len()];
        for function in functions {
            crate::monomorphic::traversal::visit(&function.body, &mut |node| {
                if let crate::monomorphic::ExpressionKind::Function(id) = node.kind {
                    uses[id.0 as usize] += 1;
                }
            });
        }
        let local_work = match alone {
            true => vec![],
            false => local_work(functions, &component_of, next_local),
        };
        let schedule = Schedule::new(components, references, alone);
        // Every component is a piece of work, and the settling of the whole program one more.
        let works = components.len() + 1;
        Whole {
            entry,
            monotypes,
            calls_kept,
            tree_operations,
            writes,
            specialize_calls,
            keeping_lines,
            entry_file,
            suspension,
            trampolines,
            originals: functions.len() as u32,
            component_of,
            uses,
            recursive,
            finished: (0..functions.len()).map(|_| OnceLock::new()).collect(),
            copies: boxcar::Vec::new(),
            facts: (0..works).map(|_| OnceLock::new()).collect(),
            thunk_parameters,
            terminating_locals,
            local_work,
            locals: LocalSpace::new(next_local, works as u32, alone),
            taken: (0..works).map(|_| OnceLock::new()).collect(),
            remembered: Mutex::new(Remembered::default()),
            choices: RwLock::new(FxHashMap::default()),
            spellings: Mutex::new(FxHashMap::default()),
            schedule,
            alone,
            handed_on: Mutex::new(Some(HandedOn::default())),
        }
    }

    /// Whether the copy is as one thread would see it from `work`: simplified, or being made by
    /// `work` itself.
    pub(super) fn copy_settled(&self, id: FunctionId, work: u32) -> bool {
        let copy = self.copy(id.0 - self.originals);
        copy.made.work == work || copy.function.get().is_some()
    }

    /// Whether the piece of work has finished; the settling of the whole program never has.
    pub(super) fn work_finished(&self, work: u32) -> bool {
        self.schedule.has_finished(work)
    }

    /// The function of the program a function or a copy was made of.
    pub(super) fn original(&self, id: FunctionId) -> FunctionId {
        match id.0.checked_sub(self.originals) {
            Some(copy) => self.copy(copy).original,
            None => id,
        }
    }

    pub(super) fn copy(&self, index: u32) -> &Copy {
        self.copies
            .get(index as usize)
            .expect("invariant violated: a copy is made before it is used")
    }

    /// The piece of work that noted the facts about a local: the one that bound it.
    pub(super) fn work_of_local(&self, local: LocalId) -> Option<u32> {
        match self.local_work.get(local.0 as usize) {
            Some(&work) => (work != u32::MAX).then_some(work),
            None => self.locals.work_of(local),
        }
    }

    /// Whether a piece of work before `work` found that a choice written at `position` stays
    /// there.
    pub(super) fn choice_stays(&self, position: SourcePosition, work: u32) -> bool {
        if self.alone {
            return false;
        }
        let choices = self.choices.read().expect("invariant violated: a piece of work panicked");
        choices.get(&position).is_some_and(|&found| found < work)
    }

    pub(super) fn publish_choices(&self, found: &FxHashSet<SourcePosition>, work: u32) {
        if found.is_empty() {
            return;
        }
        let mut choices =
            self.choices.write().expect("invariant violated: a piece of work panicked");
        for &position in found {
            let first = choices.entry(position).or_insert(work);
            *first = (*first).min(work);
        }
    }

    /// How the copy named `name` was named, by the first piece of work to name it.
    pub(super) fn spelling(&self, name: &str) -> Option<FunctionSpelling> {
        if let Some(spelling) = self.monotypes.function_spellings.get(name) {
            return Some(spelling.clone());
        }
        let spellings =
            self.spellings.lock().expect("invariant violated: a piece of work panicked");
        spellings.get(name).map(|(_, spelling)| spelling.clone())
    }

    pub(super) fn spell(&self, name: SmolStr, spelling: FunctionSpelling, made: Made) {
        if self.monotypes.function_spellings.contains_key(&name) {
            return;
        }
        let mut spellings =
            self.spellings.lock().expect("invariant violated: a piece of work panicked");
        let entry = spellings.entry(name).or_insert((made, spelling.clone()));
        if made < entry.0 {
            *entry = (made, spelling);
        }
    }

    /// The spellings of the copies' names, for the program's types to keep.
    pub(super) fn take_spellings(&mut self) -> Vec<(SmolStr, FunctionSpelling)> {
        let spellings = std::mem::take(
            self.spellings.get_mut().expect("invariant violated: a piece of work panicked"),
        );
        let mut spellings: Vec<_> = spellings.into_iter().collect();
        spellings.sort_by_key(|(_, (made, _))| *made);
        spellings.into_iter().map(|(name, (_, spelling))| (name, spelling)).collect()
    }
}

/// The piece of work that simplifies each function's locals, by local id, for the locals bound
/// before simplification began.
fn local_work(functions: &[Function], component_of: &[u32], next_local: u32) -> Vec<u32> {
    let mut work = vec![u32::MAX; next_local as usize];
    for (index, function) in functions.iter().enumerate() {
        let component = component_of[index];
        let mut note = |local: &Local| {
            if let Some(slot) = work.get_mut(local.id.0 as usize) {
                *slot = component;
            }
        };
        function.parameters.iter().for_each(&mut note);
        crate::monomorphic::traversal::for_each_binder(&function.body, &mut note);
    }
    work
}

/// The ids new locals take: each piece of work has a range of its own, after the ids of the
/// program's locals, and takes chunks from the space after every range when it runs out.
pub(super) struct LocalSpace {
    pub(super) first: u32,
    /// When one thread does every piece of work, the id the next one starts at: each takes
    /// the ids after the last, as one simplification of the whole program does.
    alone: Option<AtomicU32>,
    stride: u32,
    works: u32,
    overflow: AtomicU32,
    /// The chunks taken from the space after the ranges, with the piece of work that took each.
    chunks: Mutex<Vec<(u32, u32)>>,
}

const CHUNK: u32 = 4096;

impl LocalSpace {
    fn new(first: u32, works: u32, alone: bool) -> LocalSpace {
        // Half of the ids left go to the ranges, half to the chunks.
        let stride = (u32::MAX - first) / 2 / works.max(1);
        let overflow = first + stride * works;
        LocalSpace {
            first,
            alone: alone.then(|| AtomicU32::new(first)),
            stride,
            works,
            overflow: AtomicU32::new(overflow),
            chunks: Mutex::new(vec![]),
        }
    }

    /// The first id of the ranges, and how many ids each holds.
    pub(super) fn layout(&self) -> (u32, u32) {
        (self.first, self.stride)
    }

    /// The range of ids the piece of work takes its locals from first.
    pub(super) fn range(&self, work: u32) -> (u32, u32) {
        if let Some(next) = &self.alone {
            return (next.load(Ordering::Relaxed), u32::MAX);
        }
        let start = self.first + self.stride * work;
        (start, start + self.stride)
    }

    /// Another chunk of ids for the piece of work.
    pub(super) fn chunk(&self, work: u32) -> (u32, u32) {
        let start = self.overflow.fetch_add(CHUNK, Ordering::Relaxed);
        assert!(start.checked_add(CHUNK).is_some(), "invariant violated: local ids ran out");
        let mut chunks = self.chunks.lock().expect("invariant violated: a piece of work panicked");
        chunks.push((start, work));
        (start, start + CHUNK)
    }

    /// Notes that the piece of work stopped taking ids at `next`.
    pub(super) fn stop(&self, next: u32) {
        if let Some(alone) = &self.alone {
            alone.store(next, Ordering::Relaxed);
        }
    }

    /// Whether the ids the pieces of work took are those one thread would have given.
    pub(super) fn in_order(&self) -> bool {
        self.alone.is_some()
    }

    fn work_of(&self, local: LocalId) -> Option<u32> {
        let offset = local.0.checked_sub(self.first)?;
        if self.stride > 0 && offset / self.stride < self.works {
            return Some(offset / self.stride);
        }
        let chunks = self.chunks.lock().expect("invariant violated: a piece of work panicked");
        let found = chunks.iter().find(|(start, _)| (*start..*start + CHUNK).contains(&local.0));
        found.map(|&(_, work)| work)
    }
}

/// The ids of the locals a piece of work makes, in the order it makes them.
pub(super) struct LocalIds {
    next: u32,
    end: u32,
    /// The ranges taken, with how many ids of each are used.
    pub(super) taken: Vec<(u32, u32)>,
}

impl LocalIds {
    pub(super) fn new(space: &LocalSpace, work: u32) -> LocalIds {
        let (start, end) = space.range(work);
        LocalIds { next: start, end, taken: vec![(start, 0)] }
    }

    /// Ids that come from chunks only, the first taken with the first local.
    pub(super) fn chunked() -> LocalIds {
        LocalIds { next: 0, end: 0, taken: vec![] }
    }

    /// The id after the last one taken.
    pub(super) fn next(&self) -> u32 {
        self.next
    }

    pub(super) fn fresh(&mut self, space: &LocalSpace, work: u32) -> LocalId {
        if self.next == self.end {
            let (start, end) = space.chunk(work);
            self.next = start;
            self.end = end;
            self.taken.push((start, 0));
        }
        let id = LocalId(self.next);
        self.next += 1;
        let (_, used) = self.taken.last_mut().expect("invariant violated: a range is taken");
        *used += 1;
        id
    }
}
