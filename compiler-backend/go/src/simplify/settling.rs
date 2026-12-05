//! The settling of the program's functions on several threads at once, with what one thread
//! settling them one after another would leave. A function settles reading the functions
//! before it in that order as they settled, and the ones after it as they were before: a thread
//! that reads one before it waits until that one settled. The facts a function's settling notes
//! are about locals of its own, so a later function reads them only where it reads that
//! function's settled body; it consults them there, and the facts every component noted
//! otherwise. What settling shares with all others, the answers remembered for calls with known
//! arguments and the copies made for them, it touches only once every function before it settled.

use std::cell::RefCell;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Condvar, Mutex, OnceLock};

use super::program::{LocalFacts, LocalIds, Whole};
use super::{Settling, Simplifier, View};
use rustc_hash::FxHashSet;

use crate::monomorphic::{Function, FunctionId, SourcePosition};
use crate::monotype::AskingAs;
use crate::purity::size;

/// The program's functions as they settle side by side.
pub(super) struct SideBySide {
    /// The functions before they settle, by index.
    unsettled: Settling,
    /// The index of the function settled at each place of the order.
    order: Vec<usize>,
    /// The place in the order of each function, by index.
    places: Vec<usize>,
    settled: Vec<OnceLock<SettledFunction>>,
    /// The facts each function's settling noted, by place.
    noted: Vec<OnceLock<LocalFacts>>,
    /// Where the choices stay that each function's settling found, by place.
    choices: Vec<OnceLock<FxHashSet<SourcePosition>>>,
    /// The ids each function's settling took for its locals, by place.
    taken: Vec<OnceLock<Vec<(u32, u32)>>>,
    /// The facts every component noted.
    pub(super) facts: LocalFacts,
    next: AtomicUsize,
    finished: Vec<AtomicBool>,
    /// How many places, from the first, have all settled.
    finished_before: AtomicUsize,
    progress: Mutex<()>,
    settling: Condvar,
    failed: AtomicBool,
}

struct SettledFunction {
    function: Function,
    size: usize,
}

/// What a function's settling sees of the others.
pub(super) struct Beside<'m> {
    side: &'m SideBySide,
    place: usize,
    /// The places of the settled functions read whose settling noted facts.
    consulted: RefCell<Vec<usize>>,
}

/// The settled program: its functions by index, and the ids their settling took for locals,
/// in order.
pub(super) struct SettledSideBySide {
    pub(super) functions: Vec<Function>,
    pub(super) taken: Vec<(u32, u32)>,
}

impl SideBySide {
    pub(super) fn new(unsettled: Settling, order: Vec<usize>, facts: LocalFacts) -> SideBySide {
        let mut places = vec![usize::MAX; unsettled.functions.len()];
        for (place, &index) in order.iter().enumerate() {
            places[index] = place;
        }
        let count = order.len();
        SideBySide {
            unsettled,
            order,
            places,
            settled: (0..count).map(|_| OnceLock::new()).collect(),
            noted: (0..count).map(|_| OnceLock::new()).collect(),
            taken: (0..count).map(|_| OnceLock::new()).collect(),
            choices: (0..count).map(|_| OnceLock::new()).collect(),
            facts,
            next: AtomicUsize::new(0),
            finished: (0..count).map(|_| AtomicBool::new(false)).collect(),
            finished_before: AtomicUsize::new(0),
            progress: Mutex::new(()),
            settling: Condvar::new(),
            failed: AtomicBool::new(false),
        }
    }

    /// Settles every function with `threads` threads, `settle` settling one with the simplifier
    /// it is handed.
    pub(super) fn settle_all(
        self,
        whole: &Whole,
        threads: usize,
        settle: &(dyn Fn(&mut Simplifier, &mut Function) + Sync),
    ) -> SettledSideBySide {
        rayon::scope(|scope| {
            for _ in 0..threads {
                scope.spawn(|_| self.settle_until_done(whole, settle));
            }
        });
        assert!(!self.failed.load(Ordering::Relaxed), "invariant violated: a settling failed");
        let mut taken = vec![];
        for place in self.taken {
            taken.extend(place.into_inner().expect("invariant violated: every function settled"));
        }
        let functions = self.settled.into_iter().map(|settled| {
            settled.into_inner().expect("invariant violated: every function settled").function
        });
        SettledSideBySide { functions: functions.collect(), taken }
    }

    fn settle_until_done(
        &self,
        whole: &Whole,
        settle: &(dyn Fn(&mut Simplifier, &mut Function) + Sync),
    ) {
        loop {
            let place = self.next.fetch_add(1, Ordering::Relaxed);
            if place >= self.order.len() || self.failed.load(Ordering::Relaxed) {
                return;
            }
            let settled = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                self.settle_one(whole, place, settle)
            }));
            if let Err(panic) = settled {
                self.failed.store(true, Ordering::Relaxed);
                let _progress = self.progress.lock();
                self.settling.notify_all();
                std::panic::resume_unwind(panic);
            }
        }
    }

    fn settle_one(
        &self,
        whole: &Whole,
        place: usize,
        settle: &(dyn Fn(&mut Simplifier, &mut Function) + Sync),
    ) {
        let index = self.order[place];
        let work = whole.facts.len() as u32 - 1;
        let _asking = AskingAs::work(work + place as u32);
        let beside = Beside { side: self, place, consulted: RefCell::default() };
        let mut simplifier = Simplifier::new(whole, work, View::Beside(beside));
        simplifier.locals = LocalIds::chunked();
        simplifier.appenders = self.facts.appenders.clone();
        let function = self.unsettled.functions[index].as_ref();
        let mut function =
            function.expect("invariant violated: function lost during simplification").clone();
        settle(&mut simplifier, &mut function);
        let taken = std::mem::take(&mut simplifier.locals.taken);
        let mut noted = simplifier.noted_facts();
        noted.appenders.clear();
        let choices =
            simplifier.inlined_lines.take().map(|lines| lines.choices).unwrap_or_default();
        let size = size(&function.body);
        let published = self.noted[place].set(noted).is_ok()
            && self.choices[place].set(choices).is_ok()
            && self.taken[place].set(taken).is_ok()
            && self.settled[index].set(SettledFunction { function, size }).is_ok();
        assert!(published, "invariant violated: a function settles once");
        self.finish(place);
    }

    fn finish(&self, place: usize) {
        self.finished[place].store(true, Ordering::Release);
        let mut before = self.finished_before.load(Ordering::Acquire);
        while before < self.finished.len() && self.finished[before].load(Ordering::Acquire) {
            match self.finished_before.compare_exchange(
                before,
                before + 1,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => before += 1,
                Err(current) => before = current,
            }
        }
        let _progress = self.progress.lock().expect("invariant violated: poisoned");
        self.settling.notify_all();
    }

    /// Waits until `done` holds, which a function settling makes hold.
    fn wait_until(&self, done: impl Fn() -> bool) {
        if done() {
            return;
        }
        let mut progress = self.progress.lock().expect("invariant violated: poisoned");
        // A function marks itself settled before it takes the lock to wake the waiting, so a
        // test made while holding the lock misses no wake-up.
        while !done() {
            assert!(!self.failed.load(Ordering::Relaxed), "invariant violated: a settling failed");
            progress = self.settling.wait(progress).expect("invariant violated: poisoned");
        }
    }

    fn settled(&self, index: usize) -> &SettledFunction {
        self.wait_until(|| self.settled[index].get().is_some());
        self.settled[index].get().expect("invariant violated: the function just settled")
    }
}

impl<'m> Beside<'m> {
    /// The function as the settling at this place sees it: settled when it comes before, as it
    /// was when it comes after, and none while it is the one settling.
    pub(super) fn get(&self, id: FunctionId) -> Option<&'m Function> {
        let side = self.side;
        let index = id.0 as usize;
        let place = *side.places.get(index)?;
        if place == self.place {
            return None;
        }
        if place > self.place {
            return side.unsettled.functions[index].as_ref();
        }
        let settled = side.settled(index);
        let noted = side.noted[place].get();
        let noted_any = noted.is_some_and(|noted| !noted.is_empty());
        let mut consulted = self.consulted.borrow_mut();
        if noted_any && !consulted.contains(&place) {
            consulted.push(place);
        }
        Some(&settled.function)
    }

    pub(super) fn size(&self, id: FunctionId) -> usize {
        let side = self.side;
        let index = id.0 as usize;
        match side.places[index] < self.place {
            true => side.settled(index).size,
            false => side.unsettled.sizes[index],
        }
    }

    pub(super) fn unsettled(&self) -> &'m Settling {
        &self.side.unsettled
    }

    /// The fact `lookup` finds, among the facts noted by the settling of the functions read and
    /// by the components.
    pub(super) fn noted<T>(&self, lookup: impl Fn(&'m LocalFacts) -> Option<T>) -> Option<T> {
        let side = self.side;
        let consulted = self.consulted.borrow();
        let noted = consulted.iter().filter_map(|&place| side.noted[place].get());
        noted.chain([&side.facts]).find_map(lookup)
    }

    /// Whether the settling of a function before this one found that a choice written at
    /// `position` stays there, which it knows once every one of them settled.
    pub(super) fn chosen_before(&self, position: SourcePosition) -> bool {
        self.await_earlier();
        let choices = self.side.choices[..self.place].iter().filter_map(OnceLock::get);
        choices.into_iter().any(|choices| choices.contains(&position))
    }

    /// Waits until every function before this one settled.
    pub(super) fn await_earlier(&self) {
        let side = self.side;
        side.wait_until(|| side.finished_before.load(Ordering::Acquire) >= self.place);
    }
}
