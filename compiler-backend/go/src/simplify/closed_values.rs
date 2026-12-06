//! Values a function works out from constants alone, lifted out of it as top-level values that
//! are worked out once.
//!
//! A closed value only built of literals with appends, concatenations and reversals of arrays
//! cannot fail and costs little, so it is built before main, as a top-level value is. A closed
//! value that calls a function, as `force (buildThunks 1000 (defer \_ -> 0))` in a recursive
//! loop does, may cost a lot, fail or never finish, and the function may reach it on some paths
//! only, or never: it is computed on first use, in a cell that goroutines share, and on every
//! use after that it is only read. A use that fails leaves the cell to compute again, as the
//! code it came from would. A value stays alive from its first use on, as a top-level value the
//! program wrote itself would: one per place in the code, which holds a value the function
//! computed whenever it reached that place.
//!
//! Only what is worth it moves, and only where it keeps what the code means and how fast it runs:
//! - pure values: nothing that runs an effect with `unsafePerformEffect`, in it or in a function
//!   it calls, and nothing that is a function, an action or a mutable cell;
//! - values that take work: a call, or a foreign that builds more than a number or a string from
//!   literals, as `show 5` does; nothing that only fails;
//! - from code that runs many times: not from the entry's own code, which runs once, nor all of
//!   what a thunk, a lambda of `Unit`, is there to work out at each call;
//! - nothing code may build on in place or keep as a Go map, as a fold does with the value it
//!   starts from: a list, a map or another recursive structure, nor an array a foreign action
//!   takes, as `unsafeThaw` does;
//! - no array a loop over it would run through without building it: a range, a replicated value,
//!   or a stage of a pipeline a foreign loops over;
//! - no `Either`-shaped value, which its reader may take apart into a value and a failure;
//! - no call of the function itself, which stays a loop.

use std::cmp::max;

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::{SmolStr, format_smolstr};

use crate::foreign::{
    ARRAY_APPEND, ARRAY_CONCAT, ARRAY_REPLICATE, ARRAY_REVERSE, Foreign, Iteration, Operator,
};
use crate::monomorphic::traversal::{
    for_each_binder_mut, for_each_child, for_each_child_mut, reference_graph,
};
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, FunctionSpelling, Local, LocalId,
};
use crate::monotype::{Monotype, MonotypeId, Monotypes};
use crate::naming::capitalise;

pub(super) fn lift_closed_values(
    functions: &mut Vec<Function>,
    entry: FunctionId,
    monotypes: &mut Monotypes,
) {
    let running_effects = functions_running_effects(functions);
    let failing = functions.iter().map(|function| only_fails(&function.body, &[]));
    let failing: Vec<bool> = failing.collect();
    let mut lifter = Lifter {
        lifted: vec![],
        known: FxHashMap::default(),
        first: functions.len(),
        names: functions.iter().map(|function| function.name.clone()).collect(),
        parent: SmolStr::default(),
        origin: None,
        current: FunctionId(0),
        running_effects,
        failing,
        surveys: vec![],
        binders: FxHashMap::default(),
        next_binder: 0,
        cursor: 0,
        structures: FxHashMap::default(),
        monotypes,
    };
    for (index, function) in functions.iter_mut().enumerate() {
        if is_constant(function, lifter.monotypes) {
            continue;
        }
        lifter.parent = function.name.clone();
        lifter.origin = function.origin;
        lifter.current = FunctionId(index as u32);
        lifter.survey_function(&function.body);
        // The entry runs once, so its own code works out each of its values once already.
        let place = if lifter.current == entry { Place::ONCE } else { Place::REPEATED };
        lifter.place(&mut function.body, place);
    }
    functions.extend(lifter.lifted);
}

fn is_constant(function: &Function, monotypes: &Monotypes) -> bool {
    function.parameters.is_empty() && monotypes.effect_result(function.result).is_none()
}

/// What working out a closed value costs: nothing worth lifting, building arrays or text, which
/// cannot fail, or running code, which may cost anything, fail or never finish.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Cost {
    Open,
    Cheap,
    Built,
    Runs,
}

/// What a node of the function's body is, worked out bottom up before anything moves.
#[derive(Clone, Copy)]
struct Survey {
    /// Every local the node mentions is bound inside it.
    closed: bool,
    cost: Cost,
    /// Working the node out does work worth doing once: it calls a function, or a foreign that
    /// does more than turn literals into a number or a string, as `show 5` does, which reading a
    /// cell would cost as much as.
    works: bool,
}

/// The work a node does itself.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Work {
    None,
    Call,
    /// A foreign, which works when it builds more than a number or a string, or is given values
    /// that took work.
    Foreign,
}

/// The binders a node's locals refer to, numbered in the order they are met, which numbers the
/// binders inside any node consecutively: a node is closed when the numbers its locals refer
/// to lie in its own range.
#[derive(Clone, Copy)]
struct Reach {
    cost: Cost,
    works: bool,
    lowest: u32,
    highest: u32,
}

/// Where a node is.
#[derive(Clone, Copy)]
struct Place {
    /// The code around it may run many times, where a value that runs code is worth lifting:
    /// not in code that runs once, as a value being lifted and the entry's own code do, nor in a
    /// thunk, a lambda of `Unit` such as `timed \_ -> build keys`, which is there to work its
    /// value out at each call, but in the bodies of other lambdas and of loops.
    repeated: bool,
    /// A foreign action takes it, and may change it in place.
    taken_by_action: bool,
    /// A foreign loops over it, as a fold or a map does, or a loop of an effect does: an array
    /// the loop's stages make may then never be built.
    iterated: bool,
}

impl Place {
    const REPEATED: Place = Place { repeated: true, taken_by_action: false, iterated: false };
    const ONCE: Place = Place { repeated: false, ..Place::REPEATED };
}

struct Lifter<'m> {
    lifted: Vec<Function>,
    /// The position in `lifted` of each value lifted so far, so that a value written in several
    /// places is worked out once.
    known: FxHashMap<Expression, usize>,
    first: usize,
    names: FxHashSet<SmolStr>,
    parent: SmolStr,
    origin: Option<files::FileId>,
    current: FunctionId,
    running_effects: Vec<bool>,
    /// The functions whose bodies do nothing but fail.
    failing: Vec<bool>,
    /// The surveys of the current function's nodes, in the order `place` meets them.
    surveys: Vec<Survey>,
    binders: FxHashMap<LocalId, u32>,
    next_binder: u32,
    cursor: usize,
    /// Whether a value of each type met so far holds a structure, see `holds_structure`.
    structures: FxHashMap<MonotypeId, bool>,
    monotypes: &'m mut Monotypes,
}

impl Lifter<'_> {
    fn survey_function(&mut self, body: &Expression) {
        self.surveys.clear();
        self.binders.clear();
        self.next_binder = 0;
        self.cursor = 0;
        self.survey(body);
    }

    fn survey(&mut self, expression: &Expression) -> Reach {
        let slot = self.surveys.len();
        self.surveys.push(Survey { closed: false, cost: Cost::Open, works: false });
        let start = self.next_binder;
        own_binders(expression, &mut |local| {
            self.binders.insert(local.id, self.next_binder);
            self.next_binder += 1;
        });
        let (cost, work) = self.own_cost(expression);
        let mut reach = Reach { cost, works: false, lowest: u32::MAX, highest: 0 };
        if let ExpressionKind::Local(id) = expression.kind {
            match self.binders.get(&id) {
                Some(&binder) => (reach.lowest, reach.highest) = (binder, binder),
                None => reach.cost = Cost::Open,
            }
        }
        for_each_child(expression, &mut |child| {
            let inner = self.survey(child);
            reach.cost = match (reach.cost, inner.cost) {
                (Cost::Open, _) | (_, Cost::Open) => Cost::Open,
                (own, inner) => max(own, inner),
            };
            reach.works |= inner.works;
            reach.lowest = reach.lowest.min(inner.lowest);
            reach.highest = reach.highest.max(inner.highest);
        });
        reach.works |= match work {
            Work::None => false,
            Work::Call => true,
            Work::Foreign => !self.is_scalar(expression),
        };
        // Making a closure runs none of its body.
        if let ExpressionKind::Lambda { .. } = expression.kind
            && reach.cost != Cost::Open
        {
            (reach.cost, reach.works) = (Cost::Cheap, false);
        }
        let mentions_nothing_outside =
            reach.lowest == u32::MAX || (start <= reach.lowest && reach.highest < self.next_binder);
        let closed = reach.cost != Cost::Open && mentions_nothing_outside;
        self.surveys[slot] = Survey { closed, cost: reach.cost, works: reach.works };
        reach
    }

    fn own_cost(&self, expression: &Expression) -> (Cost, Work) {
        match &expression.kind {
            ExpressionKind::Literal(_)
            | ExpressionKind::Unit
            | ExpressionKind::Local(_)
            | ExpressionKind::Array(_)
            | ExpressionKind::Record(_)
            | ExpressionKind::Construct { .. }
            | ExpressionKind::Access { .. }
            | ExpressionKind::Coerce(_)
            | ExpressionKind::Update { .. }
            | ExpressionKind::Lambda { .. }
            | ExpressionKind::Let { .. }
            | ExpressionKind::If { .. }
            | ExpressionKind::Case { .. }
            | ExpressionKind::EffectPure(_)
            | ExpressionKind::EffectBind { .. }
            | ExpressionKind::EffectEach { .. } => (Cost::Cheap, Work::None),
            ExpressionKind::Function(id) if *id == self.current => (Cost::Open, Work::None),
            ExpressionKind::Function(id)
                if self.running_effects.get(id.0 as usize).copied().unwrap_or(false) =>
            {
                (Cost::Open, Work::None)
            }
            ExpressionKind::Function(_) => (Cost::Cheap, Work::None),
            ExpressionKind::Apply { .. } => (Cost::Runs, Work::Call),
            ExpressionKind::Fail(_) => (Cost::Runs, Work::None),
            ExpressionKind::Foreign { foreign, arguments } => match foreign_cost(**foreign) {
                Cost::Runs if !arguments.is_empty() => (Cost::Runs, Work::Foreign),
                cost => (cost, Work::None),
            },
            ExpressionKind::Reuse { .. }
            | ExpressionKind::UniqueEdge { .. }
            | ExpressionKind::UniqueEdges { .. } => (Cost::Open, Work::None),
        }
    }

    /// Lifts the closed values of a node met in `place`, in the order `survey` met them.
    fn place(&mut self, expression: &mut Expression, place: Place) {
        let survey = self.surveys[self.cursor];
        self.cursor += 1;
        let lifted = survey.closed && self.is_liftable(expression, survey, place);
        let repeated = place.repeated && !(lifted && survey.cost == Cost::Runs);
        self.place_children(expression, Place { repeated, ..Place::ONCE });
        if lifted {
            self.lift(expression, survey.cost == Cost::Runs);
        }
    }

    fn place_children(&mut self, expression: &mut Expression, inside: Place) {
        let inside = match &expression.kind {
            ExpressionKind::Lambda { parameters, .. } => {
                let thunk = parameters.iter().all(|parameter| self.is_unit(parameter.monotype));
                if thunk { Place::ONCE } else { Place::REPEATED }
            }
            ExpressionKind::Foreign { foreign, .. } if foreign.is_effectful() => {
                Place { taken_by_action: true, ..inside }
            }
            ExpressionKind::Foreign { foreign, .. } if iterates(**foreign) => {
                Place { iterated: true, ..inside }
            }
            _ => inside,
        };
        if let ExpressionKind::EffectEach { array, body, .. } = &mut expression.kind {
            self.place(array, Place { iterated: true, ..inside });
            return self.place(body, Place::REPEATED);
        }
        for_each_child_mut(expression, &mut |child| self.place(child, inside));
    }

    /// Whether the closed expression is lifted where it is: a value built of literals anywhere
    /// but where an action takes it, and one that runs code only where it may run many times.
    fn is_liftable(&mut self, expression: &Expression, survey: Survey, place: Place) -> bool {
        let taken_in_place = place.taken_by_action && self.is_changed_in_place(expression);
        let counted_through =
            is_counted(expression) || (place.iterated && self.is_stage(expression));
        match survey.cost {
            Cost::Open | Cost::Cheap => false,
            Cost::Built => !taken_in_place && self.is_shared_value(expression),
            Cost::Runs => {
                place.repeated
                    && !taken_in_place
                    && survey.works
                    && !only_fails(expression, &self.failing)
                    && !counted_through
                    && !self.is_returned_apart(expression)
                    && self.is_shared_value(expression)
                    && !self.holds_structure(expression.monotype)
            }
        }
    }

    /// Whether the expression is a stage of a pipeline, a map, a filter or a `concatMap` of an
    /// array, which a loop over it runs through without building the array.
    fn is_stage(&self, expression: &Expression) -> bool {
        let ExpressionKind::Foreign { foreign: Foreign::Call { boundary, .. }, .. } =
            &expression.kind
        else {
            return false;
        };
        matches!(
            boundary.iteration,
            Some(
                Iteration::Map
                    | Iteration::MapWithIndex
                    | Iteration::Filter
                    | Iteration::Bind
                    | Iteration::ZipWith
            )
        )
    }

    /// Whether a value of the type holds a structure that the code taking it may build on, in
    /// place where it owns it, or keep as a Go map, as a fold builds on the value it starts from: a
    /// list, a map, a tree or another recursive type, or a foreign object. Shared, it would be
    /// copied on the first change, or kept a tree.
    fn holds_structure(&mut self, monotype: MonotypeId) -> bool {
        if let Some(&known) = self.structures.get(&monotype) {
            return known;
        }
        // A type met again while it is being looked into refers to itself.
        self.structures.insert(monotype, true);
        let holds = match self.monotypes.get(monotype).clone() {
            Monotype::Recursive(_)
            | Monotype::Object(_)
            | Monotype::HashMap(..)
            | Monotype::OrderedMap(..)
            | Monotype::ConsList(_) => true,
            Monotype::Array(element)
            | Monotype::FixedArray(_, element)
            | Monotype::Nullable(element)
            | Monotype::Lazy(element) => self.holds_structure(element),
            Monotype::Record(fields) => {
                fields.iter().any(|field| self.holds_structure(field.monotype))
            }
            Monotype::Data(data) => match self.monotypes.known_constructors(&data) {
                Some(constructors) => constructors.iter().any(|constructor| {
                    constructor.fields.iter().any(|&field| self.holds_structure(field))
                }),
                None => true,
            },
            _ => false,
        };
        self.structures.insert(monotype, holds);
        holds
    }

    /// Whether an action taking a value of the expression's type may write into it in place, as
    /// `unsafeThaw` does into an array.
    fn is_changed_in_place(&self, expression: &Expression) -> bool {
        matches!(self.monotypes.get(expression.monotype), Monotype::Array(_) | Monotype::Object(_))
    }

    /// Whether the expression is of a type of two constructors of one field each, as `Either` is,
    /// whose values the code that reads them may take apart, as a value and a failure returned as
    /// two results, where a cell would hold one whole. What it is made of may still be lifted.
    fn is_returned_apart(&self, expression: &Expression) -> bool {
        let Monotype::Data(data) = self.monotypes.get(expression.monotype) else { return false };
        let Some(constructors) = self.monotypes.known_constructors(data) else { return false };
        matches!(&constructors[..], [left, right] if left.fields.len() == 1 && right.fields.len() == 1)
    }

    fn is_unit(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Unit)
    }

    /// Whether a value of the expression's type is a number, a character or a string.
    fn is_scalar(&self, expression: &Expression) -> bool {
        matches!(
            self.monotypes.get(expression.monotype),
            Monotype::Int
                | Monotype::Number
                | Monotype::Boolean
                | Monotype::Char
                | Monotype::String
                | Monotype::Unit
                | Monotype::Int64
                | Monotype::UInt64
        )
    }

    /// Whether one value of the expression's type may stand for every evaluation of it: it is
    /// neither a function nor an action, which only a call or a run works out, nor a mutable cell,
    /// nor an `Error`, each of which is its own.
    fn is_shared_value(&self, expression: &Expression) -> bool {
        !matches!(
            self.monotypes.get(expression.monotype),
            Monotype::Function(..)
                | Monotype::Effect(_)
                | Monotype::Reference(_)
                | Monotype::MutableArray(_)
                | Monotype::Mutex
                | Monotype::Erased(_)
                | Monotype::Error
        )
    }

    fn lift(&mut self, value: &mut Expression, on_first_use: bool) {
        let key = canonical(value);
        let position = match self.known.get(&key) {
            Some(&position) => position,
            None => {
                let position = self.make(value.clone(), on_first_use);
                self.known.insert(key, position);
                position
            }
        };
        let id = FunctionId((self.first + position) as u32);
        let reference = Expression::new(ExpressionKind::Function(id), value.monotype);
        *value = reference.located(value.position);
    }

    fn make(&mut self, value: Expression, on_first_use: bool) -> usize {
        let local = SmolStr::new_static(value_word(&value));
        let mut name = format_smolstr!("{}{}", self.parent, capitalise(&local));
        let mut count = 1;
        while !self.names.insert(name.clone()) {
            count += 1;
            name = format_smolstr!("{}{}{count}", self.parent, capitalise(&local));
        }
        let spelling = FunctionSpelling::Lifted { parent: self.parent.clone(), local };
        self.monotypes.function_spellings.entry(name.clone()).or_insert(spelling);
        let function = Function {
            name,
            origin: self.origin,
            parameters: vec![],
            result: value.monotype,
            body: value.clone(),
            position: value.position,
            on_first_use,
        };
        self.lifted.push(function);
        self.lifted.len() - 1
    }
}

/// The locals a node binds itself, not those its children bind.
fn own_binders(expression: &Expression, bind: &mut impl FnMut(&Local)) {
    match &expression.kind {
        ExpressionKind::Lambda { parameters, .. } => parameters.iter().for_each(bind),
        ExpressionKind::Let { bindings, .. } => {
            bindings.iter().for_each(|binding| bind(&binding.local))
        }
        ExpressionKind::EffectBind { local, .. }
        | ExpressionKind::EffectEach { element: local, .. } => bind(local),
        ExpressionKind::Case { alternatives, .. } => {
            alternatives.iter().for_each(|alternative| alternative.for_each_local(bind))
        }
        _ => {}
    }
}

/// Whether the expression is a range or a replicated value, whose elements a loop over it counts
/// through cheaper than it would read them.
fn is_counted(expression: &Expression) -> bool {
    matches!(&expression.kind, ExpressionKind::Foreign { foreign, .. }
        if matches!(foreign, Foreign::Range) || foreign.calls(ARRAY_REPLICATE))
}

/// Whether the foreign loops over the arrays it is given.
fn iterates(foreign: Foreign) -> bool {
    match foreign {
        Foreign::Call { boundary, .. } => boundary.iteration.is_some(),
        Foreign::Operator(Operator::ArrayLength) => true,
        _ => foreign.calls(ARRAY_CONCAT) || foreign.calls(ARRAY_APPEND),
    }
}

/// The functions that run an effect in pure code with `unsafePerformEffect`, in their own code or
/// in a function they refer to.
fn functions_running_effects(functions: &[Function]) -> Vec<bool> {
    let references = reference_graph(functions);
    let mut referrers = vec![vec![]; functions.len()];
    for (referrer, referenced) in references.iter().enumerate() {
        for &callee in referenced {
            referrers[callee].push(referrer);
        }
    }
    let mut running: Vec<bool> =
        functions.iter().map(|function| runs_unsafe_effect(&function.body)).collect();
    let mut pending: Vec<usize> = (0..functions.len()).filter(|&index| running[index]).collect();
    while let Some(index) = pending.pop() {
        for &referrer in &referrers[index] {
            if !running[referrer] {
                running[referrer] = true;
                pending.push(referrer);
            }
        }
    }
    running
}

fn runs_unsafe_effect(expression: &Expression) -> bool {
    let mut runs = false;
    crate::monomorphic::traversal::visit(expression, &mut |node| {
        runs |= matches!(
            node.kind,
            ExpressionKind::Foreign { foreign: Foreign::UnsafePerformEffect, .. }
        );
    });
    runs
}

fn foreign_cost(foreign: Foreign) -> Cost {
    match foreign {
        Foreign::Operator(Operator::ArrayIndex) => Cost::Runs,
        Foreign::Operator(Operator::StringAppend) => Cost::Built,
        Foreign::Operator(_)
        | Foreign::MaybeIndex
        | Foreign::Unit
        | Foreign::Identity
        | Foreign::UnsafeCoerce
        | Foreign::ReferenceEqual => Cost::Cheap,
        Foreign::Int64 { operation, .. } if !operation.can_fail() => Cost::Cheap,
        Foreign::Int32(_) => Cost::Cheap,
        Foreign::UnsafePerformEffect | Foreign::HashMap(_) => Cost::Open,
        _ if builds_array(foreign).is_some() => Cost::Built,
        // An action is only built, not run, unless something runs it, which costs the rest.
        _ if foreign.is_effectful() => Cost::Cheap,
        _ => Cost::Runs,
    }
}

fn builds_array(foreign: Foreign) -> Option<&'static str> {
    let known =
        [(ARRAY_APPEND, "appended"), (ARRAY_CONCAT, "concatenated"), (ARRAY_REVERSE, "reversed")];
    known.into_iter().find(|(known, _)| foreign.calls(*known)).map(|(_, word)| word)
}

fn value_word(value: &Expression) -> &'static str {
    match &value.kind {
        ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::StringAppend), .. } => {
            "text"
        }
        ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::ArrayLength), .. } => {
            "length"
        }
        ExpressionKind::Foreign { foreign, .. } => builds_array(**foreign).unwrap_or("value"),
        _ => "value",
    }
}

/// Whether working out the expression does nothing but fail, as `Right (unsafeCrashWith "boom")`
/// does, which nothing gains from lifting. `failing` tells the functions whose bodies only fail.
fn only_fails(expression: &Expression, failing: &[bool]) -> bool {
    let fails = |value: &Expression| only_fails(value, failing);
    match &expression.kind {
        ExpressionKind::Fail(_) | ExpressionKind::Foreign { foreign: Foreign::Crash, .. } => true,
        ExpressionKind::Apply { function, arguments } => {
            matches!(function.kind, ExpressionKind::Function(id)
                if failing.get(id.0 as usize).copied().unwrap_or(false))
                || arguments.iter().any(fails)
        }
        ExpressionKind::Construct { arguments, .. }
        | ExpressionKind::Array(arguments)
        | ExpressionKind::Foreign { arguments, .. } => arguments.iter().any(fails),
        ExpressionKind::Record(fields) => fields.iter().any(|(_, value)| fails(value)),
        ExpressionKind::Coerce(value) => fails(value),
        _ => false,
    }
}

/// The value with its locals numbered in the order they are bound and their names dropped, so
/// that the copies inlining made of one value, which differ only in those, are lifted once.
fn canonical(value: &Expression) -> Expression {
    let mut value = value.clone();
    let mut numbering = FxHashMap::default();
    for_each_binder_mut(&mut value, &mut |local| {
        let next = LocalId(numbering.len() as u32);
        local.id = *numbering.entry(local.id).or_insert(next);
        local.name = SmolStr::default();
    });
    renumber_references(&mut value, &numbering);
    value
}

fn renumber_references(expression: &mut Expression, numbering: &FxHashMap<LocalId, LocalId>) {
    if let ExpressionKind::Local(id) = &mut expression.kind
        && let Some(&renumbered) = numbering.get(id)
    {
        *id = renumbered;
    }
    for_each_child_mut(expression, &mut |child| renumber_references(child, numbering));
}
