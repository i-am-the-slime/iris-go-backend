//! Which piece of work runs when. A component is simplified once its callees are: on one thread
//! in the order of the components, on several as soon as its callees finished. A piece of work
//! that reads what is remembered for calls of a function with known arguments first waits for
//! every earlier piece of work that could still meet a call of that function, so that it reads
//! what it would one thread after another. A thread that waits helps with earlier work meanwhile.
//!
//! A piece of work meets a call only in code it simplifies: its own functions as written, and the
//! bodies of the functions it copies from, which are finished and so as simplified as they get.
//! Code can reach a function through the functions it refers to, an unfinished one through those
//! its definition refers to and a finished one through those its simplified body still refers to.
//! Simplification only takes references away from what a function could reach before, so work
//! that cannot reach a function now never will.

use std::cmp::Reverse;
use std::collections::BinaryHeap;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock};

use rustc_hash::{FxHashMap, FxHashSet};

use super::program::Whole;
use crate::monomorphic::traversal::function_references;
use crate::monomorphic::{Function, FunctionId};

pub(super) struct Schedule {
    /// The functions of each component, until its work takes them.
    inputs: Vec<Mutex<Vec<(usize, Function)>>>,
    /// The functions of each component, by index.
    members: Vec<Vec<u32>>,
    finished: Vec<AtomicBool>,
    /// How many components, from the first, have all finished.
    finished_before: AtomicUsize,
    /// The components that call each component.
    callers: Vec<Vec<u32>>,
    /// How many of each component's callees have yet to finish.
    unfinished_callees: Vec<AtomicU32>,
    /// The functions each function's definition refers to.
    references: Vec<Vec<u32>>,
    /// The functions that refer to each function.
    referrers: Vec<Vec<u32>>,
    /// The functions each finished function's simplified body refers to, once asked for.
    simplified_references: Vec<OnceLock<Vec<FunctionId>>>,
    /// For a function, the functions and components that reach it before any is simplified.
    reaching: Mutex<FxHashMap<FunctionId, Arc<Reaching>>>,
    /// The pieces of work found unable to reach a function, which stays so.
    unreaching: Mutex<FxHashSet<(u32, FunctionId)>>,
    queue: Mutex<Queue>,
    progress: Condvar,
    failed: AtomicBool,
}

struct Queue {
    ready: BinaryHeap<Reverse<u32>>,
    unfinished: usize,
    waiting: Vec<Waiting>,
}

struct Waiting {
    work: u32,
    blocking: u32,
    woken: Arc<Condvar>,
}

struct Reaching {
    functions: Vec<bool>,
    components: Vec<bool>,
}

impl Schedule {
    /// The schedule of the components; one thread doing them all needs no references to wait by.
    pub(super) fn new(
        components: &[Vec<usize>],
        references: &[Vec<usize>],
        alone: bool,
    ) -> Schedule {
        let mut component_of = vec![0u32; references.len()];
        for (index, component) in components.iter().enumerate() {
            for &member in component {
                component_of[member] = index as u32;
            }
        }
        let mut callers = vec![vec![]; components.len()];
        let mut unfinished_callees = vec![0u32; components.len()];
        for (index, component) in components.iter().enumerate() {
            let mut callees: Vec<u32> = component
                .iter()
                .flat_map(|&member| &references[member])
                .map(|&callee| component_of[callee])
                .filter(|&callee| callee as usize != index)
                .collect();
            callees.sort_unstable();
            callees.dedup();
            unfinished_callees[index] = callees.len() as u32;
            for callee in callees {
                callers[callee as usize].push(index as u32);
            }
        }
        let waits_by = match alone {
            true => &[][..],
            false => references,
        };
        let mut referrers = vec![vec![]; waits_by.len()];
        for (referrer, referenced) in waits_by.iter().enumerate() {
            for &function in referenced {
                referrers[function].push(referrer as u32);
            }
        }
        let ready = (0..components.len() as u32)
            .filter(|&index| unfinished_callees[index as usize] == 0)
            .map(Reverse)
            .collect();
        let as_ids = |functions: &Vec<usize>| functions.iter().map(|&id| id as u32).collect();
        Schedule {
            inputs: (0..components.len()).map(|_| Mutex::new(vec![])).collect(),
            members: if alone { vec![] } else { components.iter().map(as_ids).collect() },
            finished: (0..components.len()).map(|_| AtomicBool::new(false)).collect(),
            finished_before: AtomicUsize::new(0),
            callers,
            unfinished_callees: unfinished_callees.into_iter().map(AtomicU32::new).collect(),
            references: waits_by.iter().map(as_ids).collect(),
            referrers,
            simplified_references: (0..waits_by.len()).map(|_| OnceLock::new()).collect(),
            reaching: Mutex::new(FxHashMap::default()),
            unreaching: Mutex::new(FxHashSet::default()),
            queue: Mutex::new(Queue { ready, unfinished: components.len(), waiting: vec![] }),
            progress: Condvar::new(),
            failed: AtomicBool::new(false),
        }
    }

    /// Hands the functions of the components to their work.
    pub(super) fn give(&mut self, components: &[Vec<usize>], functions: Vec<Function>) {
        let mut functions: Vec<Option<Function>> = functions.into_iter().map(Some).collect();
        for (index, component) in components.iter().enumerate() {
            let members = component.iter().map(|&member| {
                let function = functions[member].take();
                (member, function.expect("invariant violated: a function is in one component"))
            });
            *self.inputs[index].get_mut().expect("invariant violated: no work ran yet") =
                members.collect();
        }
    }

    pub(super) fn take(&self, work: u32) -> Vec<(usize, Function)> {
        let mut inputs = self.inputs[work as usize].lock().expect("invariant violated: poisoned");
        std::mem::take(&mut *inputs)
    }

    pub(super) fn has_finished(&self, work: u32) -> bool {
        self.finished.get(work as usize).is_some_and(|finished| finished.load(Ordering::Acquire))
    }

    fn components(&self) -> usize {
        self.finished.len()
    }
}

/// Simplifies every component with `threads` threads, `run` simplifying one.
pub(super) fn run_all(whole: &Whole, threads: usize, run: &(dyn Fn(&Whole, u32) + Sync)) {
    let schedule = &whole.schedule;
    if threads <= 1 {
        for work in 0..schedule.components() as u32 {
            run(whole, work);
            finish(schedule, work);
        }
        return;
    }
    rayon::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|_| work_until_done(whole, run));
        }
    });
    assert!(!schedule.failed.load(Ordering::Relaxed), "invariant violated: a piece of work failed");
}

fn work_until_done(whole: &Whole, run: &(dyn Fn(&Whole, u32) + Sync)) {
    let schedule = &whole.schedule;
    loop {
        let next = {
            let mut queue = schedule.queue.lock().expect("invariant violated: poisoned");
            loop {
                if schedule.failed.load(Ordering::Relaxed) || queue.unfinished == 0 {
                    return;
                }
                if let Some(Reverse(work)) = queue.ready.pop() {
                    break work;
                }
                queue = schedule.progress.wait(queue).expect("invariant violated: poisoned");
            }
        };
        run_guarded(whole, next, run);
    }
}

fn run_guarded(whole: &Whole, work: u32, run: &(dyn Fn(&Whole, u32) + Sync)) {
    let schedule = &whole.schedule;
    let ran = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| run(whole, work)));
    if let Err(panic) = ran {
        schedule.failed.store(true, Ordering::Relaxed);
        if let Ok(queue) = schedule.queue.lock() {
            queue.waiting.iter().for_each(|waiting| waiting.woken.notify_one());
        }
        schedule.progress.notify_all();
        std::panic::resume_unwind(panic);
    }
    finish(schedule, work);
}

fn finish(schedule: &Schedule, work: u32) {
    schedule.finished[work as usize].store(true, Ordering::Release);
    let mut before = schedule.finished_before.load(Ordering::Acquire);
    while before < schedule.components() && schedule.finished[before].load(Ordering::Acquire) {
        match schedule.finished_before.compare_exchange(
            before,
            before + 1,
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(_) => before += 1,
            Err(current) => before = current,
        }
    }
    let ready: Vec<u32> = schedule.callers[work as usize]
        .iter()
        .copied()
        .filter(|&caller| {
            schedule.unfinished_callees[caller as usize].fetch_sub(1, Ordering::AcqRel) == 1
        })
        .collect();
    let mut queue = schedule.queue.lock().expect("invariant violated: poisoned");
    queue.ready.extend(ready.into_iter().map(Reverse));
    queue.unfinished -= 1;
    let least_ready = queue.ready.peek().map(|&Reverse(least)| least);
    for waiting in &queue.waiting {
        if waiting.blocking == work || least_ready.is_some_and(|least| least < waiting.work) {
            waiting.woken.notify_one();
        }
    }
    schedule.progress.notify_all();
}

/// Waits until every piece of work before `work` that could still meet a call of `function` has
/// finished, helping with earlier work meanwhile.
pub(super) fn await_turn(
    whole: &Whole,
    work: u32,
    function: FunctionId,
    run: &(dyn Fn(&Whole, u32) + Sync),
) {
    let schedule = &whole.schedule;
    if schedule.finished_before.load(Ordering::Acquire) >= work as usize {
        return;
    }
    let function = whole.original(function);
    let reaching = reaching(whole, function);
    debug_assert!(
        reaching.components[work as usize],
        "invariant violated: work asks about a function none of its functions refers to"
    );
    let unfinished = |earlier: usize| !schedule.finished[earlier].load(Ordering::Acquire);
    let mut cleared = 0;
    loop {
        let from = schedule.finished_before.load(Ordering::Acquire).max(cleared);
        let blocking = (from..work as usize).find(|&earlier| {
            reaching.components[earlier]
                && unfinished(earlier)
                && still_reaches(whole, earlier as u32, function, &reaching)
        });
        let Some(blocking) = blocking else { return };
        cleared = blocking;
        let helped = {
            // A piece of work marks itself finished before it takes the queue to wake the waiting,
            // so a test made while holding the queue misses no wake-up.
            let mut queue = schedule.queue.lock().expect("invariant violated: poisoned");
            assert!(
                !schedule.failed.load(Ordering::Relaxed),
                "invariant violated: a piece of work failed"
            );
            match queue.ready.peek() {
                _ if !unfinished(blocking) => None,
                Some(&Reverse(earlier)) if earlier < work => {
                    queue.ready.pop();
                    Some(earlier)
                }
                _ => {
                    let woken = Arc::new(Condvar::new());
                    let blocking = blocking as u32;
                    queue.waiting.push(Waiting { work, blocking, woken: Arc::clone(&woken) });
                    let mut queue = woken.wait(queue).expect("invariant violated: poisoned");
                    queue.waiting.retain(|waiting| !Arc::ptr_eq(&waiting.woken, &woken));
                    None
                }
            }
        };
        if let Some(earlier) = helped {
            stack::guarded(|| run_guarded(whole, earlier, run));
        }
    }
}

/// Whether the functions of the piece of work can still reach `function`, through the
/// references of the functions as they stand.
fn still_reaches(whole: &Whole, work: u32, function: FunctionId, reaching: &Reaching) -> bool {
    let schedule = &whole.schedule;
    let unreaching = || schedule.unreaching.lock().expect("invariant violated: poisoned");
    if unreaching().contains(&(work, function)) {
        return false;
    }
    let mut seen = FxHashSet::default();
    let mut pending: Vec<FunctionId> =
        schedule.members[work as usize].iter().map(|&member| FunctionId(member)).collect();
    while let Some(next) = pending.pop() {
        if !seen.insert(next) {
            continue;
        }
        let original = whole.original(next);
        if original == function {
            return true;
        }
        // A copy refers to the functions its arguments name, which its original need not reach.
        let copy = next != original;
        if copy || reaching.functions[original.0 as usize] {
            pending.extend(current_references(whole, next));
        }
    }
    unreaching().insert((work, function));
    false
}

/// The functions a function refers to as it stands: those of its simplified body once it is
/// finished, else those of its definition.
fn current_references(whole: &Whole, id: FunctionId) -> Vec<FunctionId> {
    let schedule = &whole.schedule;
    match id.0.checked_sub(whole.originals) {
        Some(copy) => match whole.copy(copy).function.get() {
            Some(function) => function_references(&function.body),
            None => current_references(whole, whole.original(id)),
        },
        None => match whole.finished[id.0 as usize].get() {
            Some(finished) => schedule.simplified_references[id.0 as usize]
                .get_or_init(|| function_references(&finished.function.body))
                .clone(),
            None => schedule.references[id.0 as usize].iter().map(|&id| FunctionId(id)).collect(),
        },
    }
}

/// The functions and components that refer to `function` through any chain of references of
/// their definitions.
fn reaching(whole: &Whole, function: FunctionId) -> Arc<Reaching> {
    let schedule = &whole.schedule;
    let mut reaching = schedule.reaching.lock().expect("invariant violated: poisoned");
    let found = reaching.entry(function).or_insert_with(|| {
        let mut components = vec![false; schedule.components()];
        let mut functions = vec![false; schedule.referrers.len()];
        let mut pending = vec![function.0];
        while let Some(next) = pending.pop() {
            if std::mem::replace(&mut functions[next as usize], true) {
                continue;
            }
            components[whole.component_of[next as usize] as usize] = true;
            pending.extend(schedule.referrers[next as usize].iter().copied());
        }
        Arc::new(Reaching { functions, components })
    });
    Arc::clone(found)
}
