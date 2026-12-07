//! Owned parameters (phase B of #11): which places of which parameters arrive unique on every
//! call, so that the function may change them in place, and where it does.
//!
//! Ownership is monovariant: a function owns a place of a parameter when every one of its
//! callers passes it something nothing else holds, and there is no copy of the function for the
//! callers that do not. What a caller passes is unique when it is *fresh*:
//!
//! - built where it is passed: an array literal, a copy that an array operation makes, a
//!   construction;
//! - a place of a parameter the caller owns itself, or of a local bound to something fresh,
//!   which the caller then uses linearly ([`Uses`]): it consumes it at most once on every path
//!   and only peeks at it before;
//! - the result of a call whose result summary says so: a function's result place is `Fresh`,
//!   `FreshIf` the places of its parameters it hands on are passed unique, or `Shared`.
//!
//! The owned places are the greatest fixpoint: every candidate, a place the function uses
//! linearly, starts owned, and a call that passes it something that is not unique drops it,
//! until no call does. A tail call passes the place on to the same function, so a loop owns what
//! its first call passes and every iteration keeps it. Iteration protocols pass places too: a
//! fold's step gets the accumulator, an unfold's step its state, unique when the seed is and the
//! step answers a version of it (`FreshIf` only its own place).
//!
//! A cell that a body makes and only reads and writes in turn is a loop's state as well: a `foldM`
//! in Effect or ST, or a `for_` that reads and writes or modifies a `Ref` or an `STRef`. Each read
//! is written over before the cell is read again, on every path and every time round its loops,
//! and a modification reads and writes at once, so the local a read is bound to, or the lambda a
//! modification runs is passed, holds the only version when what the cell was made with and
//! everything written into it is unique ([`CellSite`]). A read's local is used in the rest of the
//! effect, whose binds run one after another ([`Uses::performed_use`]).
//!
//! A loop, a fold or a cell whose seed is not unique may buy it, copying it once on entry and
//! never inside the loop: any place of it that only fields of records lead to, however deep, as
//! Go keeps records by value. A loop or a fold buys it when a write in another function needs it,
//! its own writes copying on their own; a cell whenever a write needs it.
//!
//! A write, `snoc`, an update, insertion or deletion of an array, an object or a hash map, is in
//! place when its operand is fresh with every place it depends on owned.

use std::cell::RefCell;

use rustc_hash::{FxHashMap, FxHashSet};

use super::places::{Layout, Place, Step};
use super::summaries::{Use, Uses};
use super::takes::Takes;
use crate::foreign::{self, Foreign, Iteration};
use crate::graph::strongly_connected;
use crate::monomorphic::traversal::{for_each_child, mentions_local, visit};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Guarded, LocalId, Program, RecordUpdate,
    Results,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// A place of a local of a function: a parameter, or the accumulator or state that a fold or an
/// unfold passes its step written where it is folded.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub(crate) struct Owner {
    pub(crate) function: FunctionId,
    pub(crate) local: LocalId,
    pub(crate) place: Place,
}

/// Whether nothing but its holder holds a value's place.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Freshness {
    Fresh,
    /// Fresh when each of these places is unique where the value is made.
    FreshIf(Vec<Owner>),
    Shared,
}

impl Freshness {
    fn join(self, other: Freshness) -> Freshness {
        match (self, other) {
            (Freshness::Shared, _) | (_, Freshness::Shared) => Freshness::Shared,
            (Freshness::Fresh, other) | (other, Freshness::Fresh) => other,
            (Freshness::FreshIf(mut left), Freshness::FreshIf(right)) => {
                left.extend(right);
                left.sort();
                left.dedup();
                Freshness::FreshIf(left)
            }
        }
    }

    fn only(owner: Owner) -> Freshness {
        Freshness::FreshIf(vec![owner])
    }

    /// Whether it is unique where each place it depends on is that `owned` holds.
    fn holds(&self, owned: &FxHashSet<Owner>) -> bool {
        match self {
            Freshness::Fresh => true,
            Freshness::FreshIf(owners) => owners.iter().all(|owner| owned.contains(owner)),
            Freshness::Shared => false,
        }
    }

    /// Whether it depends on no place but `owner`.
    fn depends_only_on(&self, owner: &Owner) -> bool {
        match self {
            Freshness::Fresh => true,
            Freshness::FreshIf(owners) => owners.iter().all(|other| other == owner),
            Freshness::Shared => false,
        }
    }

    fn owners(&self) -> &[Owner] {
        match self {
            Freshness::FreshIf(owners) => owners,
            _ => &[],
        }
    }
}

/// What the program may change in place.
#[derive(Default)]
pub(crate) struct Ownership {
    /// The operands written in place.
    sites: FxHashSet<*const Expression>,
    /// The places of parameters that loops copy once on entry to own them, by function.
    bought: FxHashMap<FunctionId, Vec<Purchase>>,
    /// The places of the seeds that folds and unfolds copy once before they loop.
    bought_seeds: FxHashMap<*const Expression, Vec<Purchase>>,
    /// The places every caller passes unique.
    owned: FxHashSet<Owner>,
    /// The keys of the lookups of Go maps whose values go back under them ([`super::takes`]).
    written_back_keys: FxHashSet<*const Expression>,
    /// The keys of the inserts that put back what such a lookup found.
    put_back_keys: FxHashSet<*const Expression>,
}

/// A place copied once to be owned; only appended to when no write overwrites an element.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Purchase {
    pub(crate) position: usize,
    pub(crate) place: Place,
    pub(crate) overwritten: bool,
}

impl Ownership {
    pub(crate) fn analyse(program: &Program, monotypes: &Monotypes) -> Ownership {
        let operations = FxHashMap::default();
        let uses = Uses::analyse(program, monotypes, &operations);
        let mut takes = Takes::find(program, monotypes);
        // A map type one of whose stored values turns out shared takes nothing, which can only
        // make fewer values fresh: the analysis runs again without it until every one is.
        loop {
            let mut engine = Engine::new(program, monotypes, &uses, &takes);
            engine.settle_results();
            // First every purchase that could pay off, then only those that do.
            let purchases = engine.settle_owned(&Buying::Anything);
            let needed = engine.needed_purchases(&purchases);
            let purchases = engine.settle_owned(&Buying::Only(needed.keys().cloned().collect()));
            let sharing = engine.maps_storing_shared_values();
            if sharing.is_empty() {
                let mut ownership = engine.into_ownership(purchases);
                ownership.written_back_keys = takes.written_back_keys();
                ownership.put_back_keys = takes.put_back_keys();
                return ownership;
            }
            drop(engine);
            takes.share(&sharing);
        }
    }

    /// Whether `operand`, the array, object or hash map a write changes, is changed in place.
    pub(crate) fn writes_in_place(&self, operand: &Expression) -> bool {
        self.sites.contains(&std::ptr::from_ref(operand))
    }

    /// Whether the insert into a Go map by this key, its first argument, puts back the value a
    /// lookup of the key found, when one did.
    pub(crate) fn puts_back(&self, key: &Expression) -> bool {
        self.put_back_keys.contains(&std::ptr::from_ref(key))
    }

    /// Whether the value that the lookup of a Go map by this key, its first argument, finds goes
    /// back under the key, or is dropped with the map.
    pub(crate) fn writes_back(&self, key: &Expression) -> bool {
        self.written_back_keys.contains(&std::ptr::from_ref(key))
    }

    /// The places of parameters `function` copies on entry.
    pub(crate) fn bought(&self, function: FunctionId) -> &[Purchase] {
        self.bought.get(&function).map_or(&[], Vec::as_slice)
    }

    /// The places of a fold's or an unfold's seed copied before the loop.
    pub(crate) fn bought_seed(&self, seed: &Expression) -> &[Purchase] {
        self.bought_seeds.get(&std::ptr::from_ref(seed)).map_or(&[], Vec::as_slice)
    }
}

/// Which purchases a settling may make.
enum Buying {
    Anything,
    Only(FxHashSet<Owner>),
}

impl Buying {
    fn allows(&self, owner: &Owner) -> bool {
        match self {
            Buying::Anything => true,
            Buying::Only(owners) => owners.contains(owner),
        }
    }
}

/// Where a local comes from, as far as its freshness goes.
#[derive(Clone)]
enum Origin<'p> {
    Parameter,
    /// Bound by a let whose expression is the scope it is used in.
    Bound {
        value: &'p Expression,
        scope: &'p Expression,
    },
    /// The accumulator or state a fold or an unfold passes a lambda written there.
    Protocol {
        body: &'p Expression,
    },
    /// Handed what a cell holds that only a loop's state goes through ([`CellSite`]).
    Cell {
        scope: &'p Expression,
        performed: bool,
    },
    /// Bound by a pattern, of a record or a product, to the place `steps` lead to in what the
    /// `case` that is its scope matches.
    Pattern {
        scrutinee: &'p Expression,
        steps: Vec<Step>,
        scope: &'p Expression,
    },
}

/// A call of a function with all its arguments.
struct CallSite<'p> {
    caller: FunctionId,
    callee: FunctionId,
    arguments: &'p [Expression],
}

/// A fold or an unfold, its step a function or a lambda.
struct ProtocolSite<'p> {
    caller: FunctionId,
    seed: &'p Expression,
    step: Step_<'p>,
    /// The path inside the step's result to the next accumulator or state.
    result: Vec<Step>,
}

enum Step_<'p> {
    /// A function, applied to its first arguments, whose parameter at `position` the protocol
    /// passes.
    Function {
        function: FunctionId,
        position: usize,
    },
    Lambda {
        local: LocalId,
        monotype: MonotypeId,
        body: &'p Expression,
    },
}

/// A write of an operand that may change it in place.
struct WriteSite<'p> {
    function: FunctionId,
    operand: &'p Expression,
    overwrites: bool,
}

struct Engine<'p, 'u> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    uses: &'u Uses<'p>,
    /// The lookups that take their values out of Go maps.
    takes: &'u Takes<'p>,
    origins: Vec<FxHashMap<LocalId, Origin<'p>>>,
    results: Vec<Vec<(Place, Freshness)>>,
    calls: Vec<CallSite<'p>>,
    protocols: Vec<ProtocolSite<'p>>,
    cells: Vec<CellSite<'p>>,
    writes: Vec<WriteSite<'p>>,
    /// The calls of each function, by their positions in `calls`.
    callers: FxHashMap<FunctionId, Vec<usize>>,
    /// Functions referred to other than by a call with all their arguments or as a step.
    escaping: FxHashSet<FunctionId>,
    linear: RefCell<FxHashMap<(FunctionId, LocalId, Place), bool>>,
    /// The functions that call no function that calls them back but themselves.
    alone: FxHashSet<FunctionId>,
    owned: FxHashSet<Owner>,
}

impl<'p, 'u> Engine<'p, 'u> {
    fn new(
        program: &'p Program,
        monotypes: &'p Monotypes,
        uses: &'u Uses<'p>,
        takes: &'u Takes<'p>,
    ) -> Engine<'p, 'u> {
        let mut engine = Engine {
            program,
            monotypes,
            uses,
            takes,
            origins: vec![],
            results: vec![vec![]; program.functions.len()],
            calls: vec![],
            protocols: vec![],
            cells: vec![],
            writes: vec![],
            callers: FxHashMap::default(),
            escaping: FxHashSet::default(),
            linear: RefCell::default(),
            alone: FxHashSet::default(),
            owned: FxHashSet::default(),
        };
        for (index, function) in program.functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            let mut origins = FxHashMap::default();
            for parameter in &function.parameters {
                origins.insert(parameter.id, Origin::Parameter);
            }
            engine.collect(id, &function.body, &mut origins);
            engine.origins.push(origins);
        }
        engine.escaping.insert(program.entry);
        for (index, call) in engine.calls.iter().enumerate() {
            engine.callers.entry(call.callee).or_default().push(index);
        }
        let edges: Vec<Vec<usize>> = program.functions.iter().map(callees).collect();
        for component in strongly_connected(&edges) {
            if let [alone] = component.as_slice() {
                engine.alone.insert(FunctionId(*alone as u32));
            }
        }
        engine
    }

    /// The locals, calls, protocols and writes of a body.
    fn collect(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        origins: &mut FxHashMap<LocalId, Origin<'p>>,
    ) {
        stack::guarded(|| self.collect_on_stack(function, expression, origins));
    }

    fn collect_on_stack(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        origins: &mut FxHashMap<LocalId, Origin<'p>>,
    ) {
        match &expression.kind {
            ExpressionKind::Let { bindings, .. } => {
                for binding in bindings {
                    let origin = Origin::Bound { value: &binding.value, scope: expression };
                    origins.insert(binding.local.id, origin);
                }
            }
            ExpressionKind::Apply { function: head, arguments } => {
                if let ExpressionKind::Function(callee) = head.kind {
                    let arity = self.program.function(callee).parameters.len();
                    match arguments.len() == arity && arity > 0 {
                        true => self.calls.push(CallSite { caller: function, callee, arguments }),
                        false => {
                            self.escaping.insert(callee);
                        }
                    }
                    for argument in arguments {
                        self.collect(function, argument, origins);
                    }
                    return;
                }
            }
            ExpressionKind::Function(id) => {
                self.escaping.insert(*id);
            }
            ExpressionKind::EffectBind { action, local, body } => {
                if let ExpressionKind::Foreign { foreign: Foreign::ReferenceNew, arguments } =
                    &action.kind
                    && let [seed] = arguments.as_slice()
                {
                    self.cell(function, seed, local.id, body, origins);
                }
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                for (position, scrutinee) in scrutinees.iter().enumerate() {
                    if self.takes.takes(scrutinee) {
                        self.taken(scrutinee, position, alternatives, expression, origins);
                        continue;
                    }
                    if !is_path(scrutinee) {
                        continue;
                    }
                    for alternative in alternatives {
                        let mut bound = vec![];
                        self.pattern_steps(
                            &alternative.patterns[position],
                            &mut vec![],
                            &mut bound,
                        );
                        for (local, steps) in bound {
                            let origin = Origin::Pattern { scrutinee, steps, scope: expression };
                            origins.insert(local, origin);
                        }
                    }
                }
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                if let Some(site) = self.protocol(function, foreign, arguments, origins) {
                    // A function as the step is called by the protocol, not referred to; its
                    // first arguments are passed as they would be anywhere.
                    let step = match &site.step {
                        Step_::Function { .. } => protocol_step(foreign, arguments),
                        Step_::Lambda { .. } => None,
                    };
                    self.protocols.push(site);
                    for (position, argument) in arguments.iter().enumerate() {
                        match (Some(position) == step, &argument.kind) {
                            (true, ExpressionKind::Apply { arguments: leading, .. }) => {
                                for leading in leading {
                                    self.collect(function, leading, origins);
                                }
                            }
                            (true, _) => {}
                            (false, _) => self.collect(function, argument, origins),
                        }
                    }
                    return;
                }
                if let Some((position, overwrites)) = write_position(foreign, arguments) {
                    let operand = &arguments[position];
                    self.writes.push(WriteSite { function, operand, overwrites });
                }
            }
            _ => {}
        }
        for_each_child(expression, &mut |child| self.collect(function, child, origins));
    }

    /// A cell made with `seed` that `body` only reads and writes in turn.
    fn cell(
        &mut self,
        caller: FunctionId,
        seed: &'p Expression,
        cell: LocalId,
        body: &'p Expression,
        origins: &mut FxHashMap<LocalId, Origin<'p>>,
    ) {
        let mut walk =
            CellWalk { cell, monotypes: self.monotypes, readers: vec![], written: vec![] };
        if walk.walk(body, Contents::Unread, false).is_none() {
            return;
        }
        let CellWalk { mut readers, mut written, .. } = walk;
        readers.sort_by_key(|reader| reader.local);
        readers.dedup_by_key(|reader| reader.local);
        written.dedup_by(|left, right| {
            std::ptr::eq(left.expression, right.expression) && left.prefix == right.prefix
        });
        for reader in &readers {
            let origin = Origin::Cell { scope: reader.scope, performed: reader.performed };
            origins.insert(reader.local, origin);
        }
        self.cells.push(CellSite { caller, seed, readers, written });
    }

    /// A fold or an unfold whose step is a function applied to its first arguments or a lambda.
    fn protocol(
        &self,
        caller: FunctionId,
        foreign: &Foreign,
        arguments: &'p [Expression],
        origins: &mut FxHashMap<LocalId, Origin<'p>>,
    ) -> Option<ProtocolSite<'p>> {
        let (step, seed, passed, arity, result) = match foreign {
            Foreign::Call { boundary, .. } => {
                let accumulator = match boundary.iteration? {
                    Iteration::FoldLeft => 0,
                    Iteration::FoldRight => 1,
                    _ => return None,
                };
                let [step, seed, _] = arguments else { return None };
                (step, seed, accumulator, 2, vec![])
            }
            Foreign::Unfoldr if arguments.len() == 6 => {
                let produced = self.monotypes.result_after(arguments[4].monotype, 1);
                (&arguments[4], &arguments[5], 0, 1, self.state_path(produced)?)
            }
            _ => return None,
        };
        let step = match &step.kind {
            ExpressionKind::Function(function) => {
                let callee = self.program.function(*function);
                (callee.parameters.len() == arity)
                    .then_some(Step_::Function { function: *function, position: passed })?
            }
            ExpressionKind::Apply { function: head, arguments: leading } => {
                let ExpressionKind::Function(function) = head.kind else { return None };
                let callee = self.program.function(function);
                (callee.parameters.len() == leading.len() + arity)
                    .then_some(Step_::Function { function, position: leading.len() + passed })?
            }
            ExpressionKind::Lambda { .. } => {
                let (parameters, body) = lambda_parameters(step, arity)?;
                let local = parameters[passed];
                origins.insert(local.0, Origin::Protocol { body });
                Step_::Lambda { local: local.0, monotype: local.1, body }
            }
            _ => return None,
        };
        Some(ProtocolSite { caller, seed, step, result })
    }

    /// The path from an unfold step's `Maybe (Tuple value state)` to the state.
    fn state_path(&self, produced: MonotypeId) -> Option<Vec<Step>> {
        let just = self.constructor_field(produced, "Just", 0)?;
        let (just_index, tuple) = just;
        let (tuple_index, _) = self.constructor_field(tuple, "Tuple", 1)?;
        Some(vec![
            Step::Constructor { constructor: just_index, field: 0 },
            Step::Constructor { constructor: tuple_index, field: 1 },
        ])
    }

    fn constructor_field(
        &self,
        monotype: MonotypeId,
        name: &str,
        field: usize,
    ) -> Option<(usize, MonotypeId)> {
        let Monotype::Data(data) = self.monotypes.get(monotype) else { return None };
        let constructors = self.monotypes.known_constructors(data)?;
        let index = constructors.iter().position(|constructor| constructor.name == name)?;
        Some((index, *constructors[index].fields.get(field)?))
    }

    /// Every function's result summary, callees first, each component from the optimistic
    /// `Fresh` down to what its bodies give.
    fn settle_results(&mut self) {
        let edges: Vec<Vec<usize>> = self.program.functions.iter().map(callees).collect();
        for component in strongly_connected(&edges) {
            for &member in &component {
                let result = self.program.functions[member].result;
                let places = match Layout::of(self.monotypes, result) {
                    Layout::Tracked(places) => places,
                    _ => vec![],
                };
                self.results[member] =
                    places.into_iter().map(|place| (place, Freshness::Fresh)).collect();
            }
            // Each round can only lower a summary, and a summary only lowers a bounded number
            // of times; past the bound what is left is shared.
            for round in 0.. {
                let mut lowered = false;
                for &member in &component {
                    let id = FunctionId(member as u32);
                    let body = &self.program.functions[member].body;
                    for index in 0..self.results[member].len() {
                        let place = self.results[member][index].0.clone();
                        let found = self.freshness(id, body, &place.0);
                        if found != self.results[member][index].1 {
                            self.results[member][index].1 = found;
                            lowered = true;
                        }
                    }
                }
                if !lowered {
                    break;
                }
                if round > 16 {
                    for &member in &component {
                        self.results[member].iter_mut().for_each(|(_, f)| *f = Freshness::Shared);
                    }
                    break;
                }
            }
        }
    }

    /// The freshness of what `function`'s body answers at `path`, from its summary where the
    /// path is a place of its result.
    fn result(&self, function: FunctionId, path: &[Step]) -> Freshness {
        let results = &self.results[function.0 as usize];
        match results.iter().find(|(place, _)| place.0 == path) {
            Some((_, freshness)) => freshness.clone(),
            None => Freshness::Shared,
        }
    }

    /// Whether a value of the type runs later: what it holds may be read any number of times.
    fn is_suspended(&self, monotype: MonotypeId) -> bool {
        matches!(
            self.monotypes.get(monotype),
            Monotype::Effect(_) | Monotype::Function(..) | Monotype::Lazy(_)
        )
    }

    /// The freshness of the place at `path` of what `expression`, in `function`, evaluates to.
    fn freshness(&self, function: FunctionId, expression: &Expression, path: &[Step]) -> Freshness {
        match &expression.kind {
            ExpressionKind::Local(id) => self.local_freshness(function, *id, path),
            ExpressionKind::Access { record, label } => {
                let mut deeper = vec![Step::Field(label.clone())];
                deeper.extend_from_slice(path);
                self.freshness(function, record, &deeper)
            }
            ExpressionKind::Record(fields) => match path.split_first() {
                Some((Step::Field(label), rest)) => {
                    match fields.iter().find(|(field, _)| field == label) {
                        Some((_, value)) => self.freshness(function, value, rest),
                        None => Freshness::Shared,
                    }
                }
                _ => Freshness::Shared,
            },
            ExpressionKind::Update { record, updates } => {
                self.updated(function, record, &[], updates, path)
            }
            ExpressionKind::Construct { constructor, arguments, .. } => match path.split_first() {
                None => Freshness::Fresh,
                Some((Step::Constructor { constructor: wanted, field }, rest)) => {
                    match *wanted == *constructor {
                        true => match arguments.get(*field) {
                            Some(argument) => self.freshness(function, argument, rest),
                            None => Freshness::Shared,
                        },
                        // Another constructor holds no such place.
                        false => Freshness::Fresh,
                    }
                }
                Some(_) => Freshness::Shared,
            },
            ExpressionKind::Array(_) if path.is_empty() => Freshness::Fresh,
            ExpressionKind::Coerce(inner) => {
                let layout = |monotype| Layout::of(self.monotypes, monotype);
                match layout(expression.monotype) == layout(inner.monotype) {
                    true => self.freshness(function, inner, path),
                    false => Freshness::Shared,
                }
            }
            ExpressionKind::Let { body, .. } => self.freshness(function, body, path),
            ExpressionKind::If { then, otherwise, .. } => {
                self.freshness(function, then, path).join(self.freshness(function, otherwise, path))
            }
            ExpressionKind::Case { alternatives, .. } => {
                let mut joined = Freshness::Fresh;
                for alternative in alternatives {
                    for body in guarded_bodies(&alternative.body) {
                        joined = joined.join(self.freshness(function, body, path));
                        if joined == Freshness::Shared {
                            return joined;
                        }
                    }
                }
                joined
            }
            ExpressionKind::Fail(_) => Freshness::Fresh,
            ExpressionKind::Apply { function: head, arguments } => {
                let ExpressionKind::Function(callee) = head.kind else { return Freshness::Shared };
                let parameters = &self.program.function(callee).parameters;
                if parameters.len() != arguments.len() || parameters.is_empty() {
                    return Freshness::Shared;
                }
                self.call_freshness(function, callee, arguments, self.result(callee, path))
            }
            ExpressionKind::Foreign { foreign, .. } if self.takes.takes(expression) => {
                taken_freshness(foreign, path)
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                self.foreign_freshness(function, foreign, arguments, path)
            }
            _ => Freshness::Shared,
        }
    }

    /// The freshness of a call's result whose summary is `summary`: what it depends on, of the
    /// arguments the call passes.
    fn call_freshness(
        &self,
        caller: FunctionId,
        callee: FunctionId,
        arguments: &[Expression],
        summary: Freshness,
    ) -> Freshness {
        let Freshness::FreshIf(owners) = summary else { return summary };
        let parameters = &self.program.function(callee).parameters;
        let mut joined = Freshness::Fresh;
        for owner in owners {
            let position = parameters.iter().position(|parameter| parameter.id == owner.local);
            let Some(position) = position.filter(|_| owner.function == callee) else {
                return Freshness::Shared;
            };
            joined = joined.join(self.freshness(caller, &arguments[position], &owner.place.0));
        }
        joined
    }

    /// The place at `path` of `record` read at `prefix` and updated by `updates`.
    fn updated(
        &self,
        function: FunctionId,
        record: &Expression,
        prefix: &[Step],
        updates: &[RecordUpdate],
        path: &[Step],
    ) -> Freshness {
        let Some((Step::Field(label), rest)) = path.split_first() else {
            return Freshness::Shared;
        };
        let update = updates.iter().find(|update| match update {
            RecordUpdate::Leaf { label: updated, .. }
            | RecordUpdate::Branch { label: updated, .. } => updated == label,
        });
        match update {
            Some(RecordUpdate::Leaf { value, .. }) => self.freshness(function, value, rest),
            Some(RecordUpdate::Branch { updates, .. }) => {
                let mut deeper = prefix.to_vec();
                deeper.push(Step::Field(label.clone()));
                self.updated(function, record, &deeper, updates, rest)
            }
            None => {
                let mut whole = prefix.to_vec();
                whole.extend_from_slice(path);
                self.freshness(function, record, &whole)
            }
        }
    }

    fn local_freshness(&self, function: FunctionId, local: LocalId, path: &[Step]) -> Freshness {
        let owner = || Owner { function, local, place: Place(path.to_vec()) };
        match self.origins[function.0 as usize].get(&local).cloned() {
            Some(Origin::Parameter) => {
                let parameters = &self.program.function(function).parameters;
                let position = parameters.iter().position(|parameter| parameter.id == local);
                let Some(position) = position else { return Freshness::Shared };
                let used = self.uses.parameter_use(function, position, &Place(path.to_vec()));
                match used <= Use::Linear {
                    true => Freshness::only(owner()),
                    false => Freshness::Shared,
                }
            }
            Some(Origin::Protocol { body }) => match self.is_linear(function, local, path, body) {
                true => Freshness::only(owner()),
                false => Freshness::Shared,
            },
            Some(Origin::Cell { scope, performed }) => {
                match self.is_used_linearly(function, local, path, scope, performed) {
                    true => Freshness::only(owner()),
                    false => Freshness::Shared,
                }
            }
            Some(Origin::Pattern { scrutinee, steps, scope }) => {
                match self.is_linear(function, local, path, scope) {
                    true => {
                        let mut whole = steps;
                        whole.extend_from_slice(path);
                        self.freshness(function, scrutinee, &whole)
                    }
                    false => Freshness::Shared,
                }
            }
            Some(Origin::Bound { value, scope }) => {
                match self.is_linear(function, local, path, scope) {
                    true => self.freshness(function, value, path),
                    false => Freshness::Shared,
                }
            }
            None => Freshness::Shared,
        }
    }

    fn is_linear(
        &self,
        function: FunctionId,
        local: LocalId,
        path: &[Step],
        scope: &Expression,
    ) -> bool {
        self.is_used_linearly(function, local, path, scope, false)
    }

    /// Whether `scope` uses the place of a local linearly; `performed` when the scope is an
    /// effect performed once, whose binds use it one after another.
    fn is_used_linearly(
        &self,
        function: FunctionId,
        local: LocalId,
        path: &[Step],
        scope: &Expression,
        performed: bool,
    ) -> bool {
        let key = (function, local, Place(path.to_vec()));
        if let Some(&linear) = self.linear.borrow().get(&key) {
            return linear;
        }
        let place = Place(path.to_vec());
        let used = match performed {
            true => self.uses.performed_use(local, &place, scope),
            false => self.uses.local_use(local, &place, scope),
        };
        let linear = used <= Use::Linear;
        self.linear.borrow_mut().insert(key, linear);
        linear
    }

    fn foreign_freshness(
        &self,
        function: FunctionId,
        foreign: &Foreign,
        arguments: &[Expression],
        path: &[Step],
    ) -> Freshness {
        let builds_an_array = matches!(
            foreign,
            Foreign::Snoc
                | Foreign::ArrayWithRoom
                | Foreign::ArrayUpdated
                | Foreign::ArrayInserted
                | Foreign::ArrayDeleted
                | Foreign::Range
                | Foreign::Unfoldr
                | Foreign::Unfoldr1
                | Foreign::TurnRound
        ) || foreign.calls(foreign::ARRAY_MAP)
            || foreign.calls(foreign::ARRAY_APPEND)
            || foreign.calls(foreign::ARRAY_REPLICATE)
            || foreign.calls(foreign::ARRAY_REVERSE)
            || foreign.calls(foreign::ARRAY_FROM_LIST);
        if builds_an_array {
            return match path.is_empty() {
                true => Freshness::Fresh,
                false => Freshness::Shared,
            };
        }
        if let Foreign::PopStack = foreign {
            // A pop keeps the stack it pops.
            return self.freshness(function, &arguments[0], path);
        }
        if let Some((position, _)) = map_write_position(foreign) {
            // A write shares what it keeps of the map it writes.
            return self.freshness(function, &arguments[position], path);
        }
        if let Foreign::Identity | Foreign::UnsafeCoerce = foreign {
            return match arguments.first() {
                Some(argument) => self.freshness(function, argument, path),
                None => Freshness::Shared,
            };
        }
        match self.folded(function, foreign, arguments) {
            Some(site) if self.step_hands_on(site, path) => {
                self.freshness(function, site.seed, path)
            }
            _ => Freshness::Shared,
        }
    }

    /// The protocol site a fold is, found again by its seed.
    fn folded(
        &self,
        function: FunctionId,
        foreign: &Foreign,
        arguments: &[Expression],
    ) -> Option<&ProtocolSite<'p>> {
        let Foreign::Call { boundary, .. } = foreign else { return None };
        if !matches!(boundary.iteration, Some(Iteration::FoldLeft | Iteration::FoldRight)) {
            return None;
        }
        let seed = arguments.get(1)?;
        self.protocols.iter().find(|site| site.caller == function && std::ptr::eq(site.seed, seed))
    }

    /// Whether a protocol's step answers, at `path` past the protocol's result path, a version
    /// of what it is passed there and nothing else that is not fresh.
    fn step_hands_on(&self, site: &ProtocolSite<'p>, path: &[Step]) -> bool {
        let mut result = site.result.clone();
        result.extend_from_slice(path);
        match &site.step {
            Step_::Function { function, position } => {
                let parameter = &self.program.function(*function).parameters[*position];
                let owner =
                    Owner { function: *function, local: parameter.id, place: Place(path.to_vec()) };
                let answered = match site.result.is_empty() {
                    true => self.result(*function, path),
                    false => {
                        let body = &self.program.function(*function).body;
                        self.freshness(*function, body, &result)
                    }
                };
                answered.depends_only_on(&owner)
            }
            Step_::Lambda { local, body, .. } => {
                let owner =
                    Owner { function: site.caller, local: *local, place: Place(path.to_vec()) };
                self.freshness(site.caller, body, &result).depends_only_on(&owner)
            }
        }
    }

    /// The candidates for ownership: every place a function that only calls know of uses
    /// linearly, and every place a protocol's lambda does.
    fn candidates(&self) -> FxHashSet<Owner> {
        let mut candidates = FxHashSet::default();
        for (index, function) in self.program.functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            if self.escaping.contains(&id) || self.is_suspended(function.result) {
                continue;
            }
            for (position, parameter) in function.parameters.iter().enumerate() {
                // A protocol hands its step the same first arguments and elements every time
                // round; only the accumulator or state it passes on is a version of its own.
                let repeated = self.protocols.iter().any(|site| {
                    matches!(site.step, Step_::Function { function, position: passed }
                        if function == id && passed != position)
                });
                if repeated {
                    continue;
                }
                let Layout::Tracked(places) = Layout::of(self.monotypes, parameter.monotype) else {
                    continue;
                };
                for place in places {
                    if self.uses.parameter_use(id, position, &place) == Use::Linear {
                        candidates.insert(Owner { function: id, local: parameter.id, place });
                    }
                }
            }
        }
        for site in &self.protocols {
            let Step_::Lambda { local, monotype, body } = site.step else { continue };
            let Layout::Tracked(places) = Layout::of(self.monotypes, monotype) else { continue };
            for place in places {
                if self.is_linear(site.caller, local, &place.0, body) {
                    candidates.insert(Owner { function: site.caller, local, place });
                }
            }
        }
        for site in &self.cells {
            for reader in &site.readers {
                let layout = Layout::of(self.monotypes, reader.monotype);
                let Layout::Tracked(places) = layout else { continue };
                for place in places {
                    let (local, scope) = (reader.local, reader.scope);
                    if self.is_used_linearly(site.caller, local, &place.0, scope, reader.performed)
                    {
                        candidates.insert(Owner { function: site.caller, local, place });
                    }
                }
            }
        }
        candidates
    }

    /// The greatest set of owned places that every call and protocol passes unique, buying
    /// what `buying` allows where it would not be; the purchases made.
    fn settle_owned(&mut self, buying: &Buying) -> Vec<(Owner, Bought)> {
        self.owned = self.candidates();
        loop {
            let mut purchases = vec![];
            let mut dropped = vec![];
            for owner in &self.owned {
                match self.entries_hold(owner, buying) {
                    Some(mut bought) => purchases.append(&mut bought),
                    None => dropped.push(owner.clone()),
                }
            }
            if dropped.is_empty() {
                purchases.sort_by(|(left, _), (right, _)| left.cmp(right));
                purchases.dedup_by(|(left, at_left), (right, at_right)| {
                    left == right && at_left == at_right
                });
                return purchases;
            }
            for owner in dropped {
                self.owned.remove(&owner);
            }
        }
    }

    /// Whether everything that passes the owner's place passes it unique, with the purchases
    /// that make it so; none when something passes it shared.
    fn entries_hold(&self, owner: &Owner, buying: &Buying) -> Option<Vec<(Owner, Bought)>> {
        let mut bought = vec![];
        let function = self.program.function(owner.function);
        let parameter =
            function.parameters.iter().position(|parameter| parameter.id == owner.local);
        if let Some(position) = parameter {
            let loops = self.loops(owner.function);
            for call in self.calls_into(owner.function) {
                let passed = self.freshness(call.caller, &call.arguments[position], &owner.place.0);
                if passed.holds(&self.owned) {
                    continue;
                }
                // A loop may copy what its first call passes, but every iteration must hand on
                // what it owns.
                if loops && call.caller != owner.function && self.buys(owner, buying) {
                    bought.push((owner.clone(), Bought::OnEntry));
                    continue;
                }
                return None;
            }
            for site in &self.protocols {
                let Step_::Function { function, position: passed } = site.step else { continue };
                if function != owner.function || passed != position {
                    continue;
                }
                if !self.step_hands_on(site, &owner.place.0) {
                    return None;
                }
                let seeded = self.freshness(site.caller, site.seed, &owner.place.0);
                if seeded.holds(&self.owned) {
                    continue;
                }
                match self.buys(owner, buying) {
                    true => {
                        bought.push((owner.clone(), Bought::Seed(std::ptr::from_ref(site.seed))))
                    }
                    false => return None,
                }
            }
            return Some(bought);
        }
        if let Some(site) = self.cell_of(owner) {
            for written in &site.written {
                if !self.written_freshness(site, written, &owner.place.0).holds(&self.owned) {
                    return None;
                }
            }
            let seeded = self.freshness(site.caller, site.seed, &owner.place.0);
            if !seeded.holds(&self.owned) {
                if !self.buys(owner, buying) {
                    return None;
                }
                bought.push((owner.clone(), Bought::Seed(std::ptr::from_ref(site.seed))));
            }
            return Some(bought);
        }
        let site = self.protocols.iter().find(|site| {
            matches!(site.step, Step_::Lambda { local, .. } if local == owner.local)
                && site.caller == owner.function
        })?;
        if !self.step_hands_on(site, &owner.place.0) {
            return None;
        }
        let seeded = self.freshness(site.caller, site.seed, &owner.place.0);
        if !seeded.holds(&self.owned) {
            if !self.buys(owner, buying) {
                return None;
            }
            bought.push((owner.clone(), Bought::Seed(std::ptr::from_ref(site.seed))));
        }
        Some(bought)
    }

    /// The cell whose contents an owner's local is handed.
    fn cell_of(&self, owner: &Owner) -> Option<&CellSite<'p>> {
        self.cells.iter().find(|site| {
            site.caller == owner.function
                && site.readers.iter().any(|reader| reader.local == owner.local)
        })
    }

    /// The freshness of the place at `path` of what a write puts into a cell.
    fn written_freshness(
        &self,
        site: &CellSite<'p>,
        written: &Written<'p>,
        path: &[Step],
    ) -> Freshness {
        let mut whole = written.prefix.clone();
        whole.extend_from_slice(path);
        self.freshness(site.caller, written.expression, &whole)
    }

    fn calls_into(&self, callee: FunctionId) -> impl Iterator<Item = &CallSite<'p>> {
        let calls = self.callers.get(&callee).map_or(&[][..], Vec::as_slice);
        calls.iter().map(|&index| &self.calls[index])
    }

    /// Whether a place may be bought: the value itself or a field of its records, however deep,
    /// which the loop copies where it is entered.
    fn buys(&self, owner: &Owner, buying: &Buying) -> bool {
        owner.place.labels().is_some() && buying.allows(owner)
    }

    /// Whether the function is a loop: it calls itself, and only in tail position, so that a
    /// copy on entry is made once however often it goes round.
    fn loops(&self, function: FunctionId) -> bool {
        let body = &self.program.function(function).body;
        let arity = self.program.function(function).parameters.len();
        let mut tail = 0;
        count_tail_calls(body, function, arity, &mut tail);
        let mut all = 0;
        visit(body, &mut |expression| {
            if matches!(expression.kind, ExpressionKind::Function(id) if id == function) {
                all += 1;
            }
        });
        tail > 0 && tail == all && self.alone.contains(&function)
    }

    /// The writes in place, with what each depends on.
    fn sites(&self) -> Vec<(&WriteSite<'p>, Freshness)> {
        let mut sites = vec![];
        for write in &self.writes {
            let freshness = self.freshness(write.function, write.operand, &[]);
            if freshness.holds(&self.owned) {
                sites.push((write, freshness));
            }
        }
        sites
    }

    /// The purchases that a write in place depends on, through any chain of calls, in a function
    /// other than where the copy is made: the loop's or the fold's own writes copy on their own,
    /// a cell's do not. Each with whether a write that depends on it overwrites elements, so that
    /// the copy must be a copy, not a lent or clipped value.
    fn needed_purchases(&self, purchases: &[(Owner, Bought)]) -> FxHashMap<Owner, bool> {
        let mut needed: FxHashMap<Owner, bool> = FxHashMap::default();
        for (write, freshness) in self.sites() {
            let mut seen = FxHashSet::default();
            let mut pending: Vec<Owner> = freshness.owners().to_vec();
            while let Some(owner) = pending.pop() {
                if !seen.insert(owner.clone()) {
                    continue;
                }
                let buyer = purchases.iter().find(|(bought, _)| *bought == owner);
                if let Some((_, how)) = buyer {
                    let copies_on_its_own = match how {
                        Bought::OnEntry => owner.function == write.function,
                        Bought::Seed(seed) => {
                            !self.is_cell_seed(*seed) && self.seed_caller(*seed) == write.function
                        }
                    };
                    if !copies_on_its_own {
                        *needed.entry(owner.clone()).or_default() |= write.overwrites;
                    }
                }
                pending.extend(self.supports(&owner));
            }
        }
        needed
    }

    fn is_cell_seed(&self, seed: *const Expression) -> bool {
        self.cells.iter().any(|site| std::ptr::eq(site.seed, seed))
    }

    fn seed_caller(&self, seed: *const Expression) -> FunctionId {
        let site = self.protocols.iter().find(|site| std::ptr::eq(site.seed, seed));
        site.map_or(self.program.entry, |site| site.caller)
    }

    /// The places that what is passed to an owner's place depends on.
    fn supports(&self, owner: &Owner) -> Vec<Owner> {
        let mut supports = vec![];
        let function = self.program.function(owner.function);
        let parameter =
            function.parameters.iter().position(|parameter| parameter.id == owner.local);
        if let Some(position) = parameter {
            for call in self.calls_into(owner.function) {
                let passed = self.freshness(call.caller, &call.arguments[position], &owner.place.0);
                supports.extend(passed.owners().iter().cloned());
            }
        }
        for site in &self.protocols {
            let passes = match site.step {
                Step_::Function { function, position } => {
                    function == owner.function && parameter == Some(position)
                }
                Step_::Lambda { local, .. } => {
                    local == owner.local && site.caller == owner.function
                }
            };
            if passes {
                let seeded = self.freshness(site.caller, site.seed, &owner.place.0);
                supports.extend(seeded.owners().iter().cloned());
            }
        }
        if let Some(site) = self.cell_of(owner) {
            let seeded = self.freshness(site.caller, site.seed, &owner.place.0);
            supports.extend(seeded.owners().iter().cloned());
            for written in &site.written {
                let passed = self.written_freshness(site, written, &owner.place.0);
                supports.extend(passed.owners().iter().cloned());
            }
        }
        supports
    }

    fn into_ownership(self, purchases: Vec<(Owner, Bought)>) -> Ownership {
        let mut ownership = Ownership::default();
        let sites = self.sites();
        let needed = self.needed_purchases(&purchases);
        let overwritten = |owner: &Owner| needed.get(owner).copied().unwrap_or(true);
        for (write, _) in &sites {
            ownership.sites.insert(std::ptr::from_ref(write.operand));
        }
        for (owner, how) in purchases {
            let function = self.program.function(owner.function);
            let purchase = |position| Purchase {
                position,
                place: owner.place.clone(),
                overwritten: overwritten(&owner),
            };
            match how {
                Bought::OnEntry => {
                    let position = function
                        .parameters
                        .iter()
                        .position(|parameter| parameter.id == owner.local);
                    let Some(position) = position else { continue };
                    ownership.bought.entry(owner.function).or_default().push(purchase(position));
                }
                Bought::Seed(seed) => {
                    ownership.bought_seeds.entry(seed).or_default().push(purchase(0));
                }
            }
        }
        ownership.owned = self.owned;
        ownership
    }
}

/// How a place is bought.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Bought {
    /// The loop copies it when it is entered.
    OnEntry,
    /// The fold or unfold copies the seed before it loops.
    Seed(*const Expression),
}

/// The position of the protocol's step among a foreign's arguments.
fn protocol_step(foreign: &Foreign, arguments: &[Expression]) -> Option<usize> {
    match foreign {
        Foreign::Unfoldr if arguments.len() == 6 => Some(4),
        Foreign::Call { .. } => Some(0),
        _ => None,
    }
}

/// The parameters of the lambda, and of the lambdas it is made of, that a protocol passes its
/// `arity` arguments to, and the body they are passed to.
fn lambda_parameters(
    step: &Expression,
    arity: usize,
) -> Option<(Vec<(LocalId, MonotypeId)>, &Expression)> {
    let mut parameters = vec![];
    let mut body = step;
    while parameters.len() < arity {
        let ExpressionKind::Lambda { parameters: more, body: inner } = &body.kind else {
            return None;
        };
        if parameters.len() + more.len() > arity {
            return None;
        }
        parameters.extend(more.iter().map(|local| (local.id, local.monotype)));
        body = inner;
    }
    Some((parameters, body))
}

/// The position of the operand a write may change in place, and whether it overwrites an element
/// rather than appending.
fn write_position(foreign: &Foreign, arguments: &[Expression]) -> Option<(usize, bool)> {
    match foreign {
        Foreign::Snoc => Some((0, false)),
        Foreign::ArrayUpdated | Foreign::ArrayInserted => Some((2, true)),
        Foreign::ArrayDeleted => Some((1, true)),
        Foreign::TurnRound => Some((0, true)),
        _ if foreign.calls(foreign::ARRAY_APPEND) => {
            matches!(arguments.get(1).map(|array| &array.kind), Some(ExpressionKind::Array(_)))
                .then_some((0, false))
        }
        _ => map_write_position(foreign),
    }
}

/// The position of the map a write into an object or a hash map takes.
fn map_write_position(foreign: &Foreign) -> Option<(usize, bool)> {
    if foreign.calls(foreign::OBJECT_INSERT) {
        return Some((2, true));
    }
    if foreign.calls(foreign::OBJECT_DELETE) {
        return Some((1, true));
    }
    foreign::owned_hash_map_write(foreign).map(|(position, _)| (position, true))
}

fn guarded_bodies(guarded: &Guarded) -> Vec<&Expression> {
    match guarded {
        Guarded::Unconditional(body) => vec![body],
        Guarded::Guards(branches) => branches.iter().map(|branch| &branch.body).collect(),
    }
}

/// The functions a body refers to.
fn callees(function: &Function) -> Vec<usize> {
    let mut callees = vec![];
    visit(&function.body, &mut |expression| {
        if let ExpressionKind::Function(id) = expression.kind {
            callees.push(id.0 as usize);
        }
    });
    callees
}

/// The calls of `function` in tail position of `expression`.
fn count_tail_calls(
    expression: &Expression,
    function: FunctionId,
    arity: usize,
    count: &mut usize,
) {
    match &expression.kind {
        ExpressionKind::Apply { function: head, arguments }
            if matches!(head.kind, ExpressionKind::Function(id) if id == function)
                && arguments.len() == arity =>
        {
            *count += 1;
        }
        ExpressionKind::Let { body, .. } => count_tail_calls(body, function, arity, count),
        ExpressionKind::If { then, otherwise, .. } => {
            count_tail_calls(then, function, arity, count);
            count_tail_calls(otherwise, function, arity, count);
        }
        ExpressionKind::Case { alternatives, .. } => {
            for alternative in alternatives {
                for body in guarded_bodies(&alternative.body) {
                    count_tail_calls(body, function, arity, count);
                }
            }
        }
        _ => {}
    }
}

impl<'p> Engine<'p, '_> {
    /// The locals the alternatives of a `case` on a take bind of the value it takes: of the
    /// constructor that holds it, `Just`, and of the records and products it holds.
    fn taken(
        &self,
        scrutinee: &'p Expression,
        position: usize,
        alternatives: &'p [crate::monomorphic::Alternative],
        scope: &'p Expression,
        origins: &mut FxHashMap<LocalId, Origin<'p>>,
    ) {
        use crate::monomorphic::PatternKind;
        for alternative in alternatives {
            let PatternKind::Constructor { constructor, arguments, .. } =
                &alternative.patterns[position].kind
            else {
                continue;
            };
            let [value] = arguments.as_slice() else { continue };
            let mut bound = vec![];
            let mut steps = vec![Step::Constructor { constructor: *constructor, field: 0 }];
            self.pattern_steps(value, &mut steps, &mut bound);
            for (local, steps) in bound {
                origins.insert(local, Origin::Pattern { scrutinee, steps, scope });
            }
        }
    }

    /// The map types whose lookups take although a value stored in one is not fresh there.
    fn maps_storing_shared_values(&self) -> FxHashSet<MonotypeId> {
        let mut sharing = FxHashSet::default();
        for stored in self.takes.stored() {
            let (Monotype::HashMap(_, value) | Monotype::OrderedMap(_, value)) =
                self.monotypes.get(stored.map)
            else {
                sharing.insert(stored.map);
                continue;
            };
            let Layout::Tracked(places) = Layout::of(self.monotypes, *value) else {
                sharing.insert(stored.map);
                continue;
            };
            let fresh = places.iter().all(|place| {
                self.freshness(stored.function, stored.value, &place.0).holds(&self.owned)
            });
            if !fresh {
                sharing.insert(stored.map);
            }
        }
        sharing
    }

    /// The locals a pattern binds of the places of records and products it takes apart, with the
    /// steps to each; a constructor of a type of more than one holds no places.
    fn pattern_steps(
        &self,
        pattern: &crate::monomorphic::Pattern,
        steps: &mut Vec<Step>,
        bound: &mut Vec<(LocalId, Vec<Step>)>,
    ) {
        use crate::monomorphic::PatternKind;
        match &pattern.kind {
            PatternKind::Variable(local) => bound.push((local.id, steps.clone())),
            PatternKind::Named { local, pattern } => {
                bound.push((local.id, steps.clone()));
                self.pattern_steps(pattern, steps, bound);
            }
            PatternKind::Record(fields) => {
                for (label, field) in fields {
                    steps.push(Step::Field(label.clone()));
                    self.pattern_steps(field, steps, bound);
                    steps.pop();
                }
            }
            PatternKind::Constructor { data, constructor, arguments } => {
                let product =
                    self.monotypes.known_constructors(data).is_some_and(|all| all.len() == 1);
                if !product {
                    return;
                }
                for (field, argument) in arguments.iter().enumerate() {
                    steps.push(Step::Constructor { constructor: *constructor, field });
                    self.pattern_steps(argument, steps, bound);
                    steps.pop();
                }
            }
            _ => {}
        }
    }
}

/// What a take answers at `path`: its value, which the map held alone and gives up, is fresh
/// at every place; the `Maybe` a lookup wraps it in holds it in `Just`.
fn taken_freshness(foreign: &Foreign, path: &[Step]) -> Freshness {
    match (foreign, path.first()) {
        (Foreign::HashMap(crate::maps::HashMapOperation::Get), _) => Freshness::Fresh,
        (_, Some(Step::Constructor { field: 0, .. })) => Freshness::Fresh,
        _ => Freshness::Shared,
    }
}

fn is_path(expression: &Expression) -> bool {
    match &expression.kind {
        ExpressionKind::Local(_) => true,
        ExpressionKind::Access { record, .. } => is_path(record),
        _ => false,
    }
}

/// A cell a body makes and then only reads and writes, so that what it holds is a loop's state:
/// each read is written over before the cell is read again, and a modification reads and writes
/// at once. What it holds is unique when what it is made with and everything written into it is.
struct CellSite<'p> {
    caller: FunctionId,
    seed: &'p Expression,
    /// The locals its reads are bound to and the parameters of the lambdas that modify it.
    readers: Vec<Reader<'p>>,
    written: Vec<Written<'p>>,
}

/// A local that is handed what a cell holds.
struct Reader<'p> {
    local: LocalId,
    monotype: MonotypeId,
    scope: &'p Expression,
    /// Whether the scope is the rest of an effect, performed once after the read.
    performed: bool,
}

/// What a write puts into a cell: what `expression` evaluates to at `prefix`.
struct Written<'p> {
    expression: &'p Expression,
    prefix: Vec<Step>,
}

/// Whether a cell has been read since it was last written.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Contents {
    Unread,
    Read,
}

impl Contents {
    fn join(self, other: Contents) -> Contents {
        match (self, other) {
            (Contents::Unread, Contents::Unread) => Contents::Unread,
            _ => Contents::Read,
        }
    }
}

/// The reads and writes of one cell, found in the order they are performed.
struct CellWalk<'p, 'm> {
    cell: LocalId,
    monotypes: &'m Monotypes,
    readers: Vec<Reader<'p>>,
    written: Vec<Written<'p>>,
}

impl<'p> CellWalk<'p, '_> {
    /// What the cell holds after `expression` is performed with `contents` before; none where
    /// the cell is used otherwise than read and written in turn. `discarded` says that what the
    /// expression answers is not used.
    fn walk(
        &mut self,
        expression: &'p Expression,
        contents: Contents,
        discarded: bool,
    ) -> Option<Contents> {
        if !mentions_local(expression, self.cell) {
            return Some(contents);
        }
        match &expression.kind {
            ExpressionKind::EffectBind { action, local, body } => {
                if self.is_read(action) {
                    (contents == Contents::Unread).then_some(())?;
                    let reader = Reader {
                        local: local.id,
                        monotype: local.monotype,
                        scope: body,
                        performed: true,
                    };
                    self.readers.push(reader);
                    return self.walk(body, Contents::Read, discarded);
                }
                let after = self.walk(action, contents, !mentions_local(body, local.id))?;
                self.walk(body, after, discarded)
            }
            ExpressionKind::EffectEach { array, body, results, .. } => {
                self.unmentioned(array)?;
                self.repeated(body, contents, *results == Results::Discarded)
            }
            ExpressionKind::Let { bindings, body } => {
                for binding in bindings {
                    self.unmentioned(&binding.value)?;
                }
                self.walk(body, contents, discarded)
            }
            ExpressionKind::If { condition, then, otherwise } => {
                self.unmentioned(condition)?;
                let then = self.walk(then, contents, discarded)?;
                Some(then.join(self.walk(otherwise, contents, discarded)?))
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                for scrutinee in scrutinees {
                    self.unmentioned(scrutinee)?;
                }
                let mut joined: Option<Contents> = None;
                for alternative in alternatives {
                    if let Guarded::Guards(branches) = &alternative.body {
                        for guard in branches.iter().flat_map(|branch| &branch.guards) {
                            self.unmentioned(guard.value())?;
                        }
                    }
                    for body in guarded_bodies(&alternative.body) {
                        let after = self.walk(body, contents, discarded)?;
                        joined = Some(joined.map_or(after, |joined| joined.join(after)));
                    }
                }
                Some(joined.unwrap_or(contents))
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                self.operation(foreign, arguments, contents, discarded)
            }
            _ => None,
        }
    }

    fn operation(
        &mut self,
        foreign: &Foreign,
        arguments: &'p [Expression],
        contents: Contents,
        discarded: bool,
    ) -> Option<Contents> {
        match (foreign, arguments) {
            (Foreign::ReferenceRead, [cell]) if self.is_cell(cell) => {
                (contents == Contents::Unread).then_some(Contents::Read)
            }
            (Foreign::ReferenceWrite | Foreign::ReferenceWriteThrough, [value, cell])
                if self.is_cell(cell) =>
            {
                self.unmentioned(value)?;
                // A write that answers what it writes hands it on twice.
                let answered = matches!(foreign, Foreign::ReferenceWriteThrough) && !discarded;
                (!answered || !self.is_tracked(value.monotype)).then_some(())?;
                self.written.push(Written { expression: value, prefix: vec![] });
                Some(Contents::Unread)
            }
            (Foreign::ReferenceModify, [modification, cell]) if self.is_cell(cell) => {
                self.unmentioned(modification)?;
                (contents == Contents::Unread).then_some(())?;
                let ExpressionKind::Lambda { parameters, body } = &modification.kind else {
                    return None;
                };
                let [parameter] = parameters.as_slice() else { return None };
                let reader = Reader {
                    local: parameter.id,
                    monotype: parameter.monotype,
                    scope: body,
                    performed: false,
                };
                self.readers.push(reader);
                let written = self.modified(body, discarded)?;
                self.written.push(written);
                Some(Contents::Unread)
            }
            (Foreign::EffectFor, [start, end, action]) => {
                self.unmentioned(start)?;
                self.unmentioned(end)?;
                let ExpressionKind::Lambda { body, .. } = &action.kind else { return None };
                self.repeated(body, contents, true)
            }
            _ => None,
        }
    }

    /// What the cell holds after a loop's body is performed any number of times.
    fn repeated(
        &mut self,
        body: &'p Expression,
        contents: Contents,
        discarded: bool,
    ) -> Option<Contents> {
        let mut entry = contents;
        loop {
            let exit = self.walk(body, entry, discarded)?;
            match entry.join(exit) == entry {
                true => return Some(entry),
                false => entry = entry.join(exit),
            }
        }
    }

    /// What a modification writes: the `state` its lambda answers. Where what it answers as
    /// its `value` is not used, a `state` and `value` that name one let-bound value write that
    /// value, as `modify` answers what it writes.
    fn modified(&self, body: &'p Expression, discarded: bool) -> Option<Written<'p>> {
        let mut bindings = vec![];
        let mut answered = body;
        while let ExpressionKind::Let { bindings: more, body: inner } = &answered.kind {
            bindings.extend(more);
            answered = inner;
        }
        let ExpressionKind::Record(fields) = &answered.kind else { return None };
        let field = |label: &str| fields.iter().find(|(field, _)| field == label).map(|(_, v)| v);
        let (state, value) = (field("state")?, field("value")?);
        if !discarded {
            (!self.is_tracked(value.monotype)).then_some(())?;
        }
        let named = match (&state.kind, &value.kind) {
            (ExpressionKind::Local(state), ExpressionKind::Local(value)) if state == value => {
                Some(*state)
            }
            _ => None,
        };
        let shared_name = named.filter(|_| discarded).and_then(|name| {
            let binding = bindings.iter().find(|binding| binding.local.id == name)?;
            let mut uses = 0;
            visit(body, &mut |node| {
                uses += usize::from(matches!(node.kind, ExpressionKind::Local(id) if id == name));
            });
            (uses == 2).then_some(&binding.value)
        });
        Some(match shared_name {
            Some(value) => Written { expression: value, prefix: vec![] },
            None => Written { expression: body, prefix: vec![Step::Field("state".into())] },
        })
    }

    fn is_read(&self, action: &Expression) -> bool {
        matches!(&action.kind, ExpressionKind::Foreign { foreign: Foreign::ReferenceRead, arguments }
            if matches!(arguments.as_slice(), [cell] if self.is_cell(cell)))
    }

    fn is_cell(&self, expression: &Expression) -> bool {
        matches!(expression.kind, ExpressionKind::Local(id) if id == self.cell)
    }

    fn unmentioned(&self, expression: &Expression) -> Option<()> {
        (!mentions_local(expression, self.cell)).then_some(())
    }

    fn is_tracked(&self, monotype: MonotypeId) -> bool {
        Layout::of(self.monotypes, monotype).is_tracked()
    }
}
