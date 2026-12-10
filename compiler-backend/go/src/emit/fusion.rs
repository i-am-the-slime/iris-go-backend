//! Array pipelines fused into the loop of their consumer.
//!
//! `foldl f z (map g (filter p xs))` names two arrays that exist only to be
//! read once by the next stage: an argument of a call has no other use. Rather
//! than a loop and an allocation per stage, the consumer's loop runs over `xs`
//! and each element passes through the stages on its way:
//!
//! ```go
//! for _, x := range xs {
//!     if p(x) {
//!         accumulator = f(accumulator, g(x))
//!     }
//! }
//! ```
//!
//! A `map` stage binds its result, a `filter` stage guards the rest of the
//! body, and a `concatMap` stage opens a loop over the array its callback
//! returns. A `first .. last` range needs no array at all: with literal bounds
//! that count up the loop counts from `first` to `last`, and otherwise it
//! counts through the range's positions, which a support function works out
//! from the bounds, since the range descends when `first > last`:
//!
//! ```go
//! step, count := array.RangeSteps(first, last)
//! for index := range count {
//!     x := first + index*step
//!     ...
//! }
//! ```
//!
//! The callbacks are pure, so interleaving the stages is not observable. Each
//! callback still sees its elements in their order and is called for exactly
//! the elements it was before, except where nothing reads its result: a
//! `length` ignores what a `map` computes, and a consumer that stops early
//! leaves the remaining elements alone.

use std::collections::VecDeque;

use rustc_hash::FxHashMap;

use super::aliases::{mentions, writes};
use super::conditions::negated;
use super::iteration::{Callback, Found};
use super::{
    Emitter, Mode, Sink, binary, builtin_call, call, field, identifier_expression, is_simple,
    length, lines,
};
use crate::error::GoResult;
use crate::foreign::{
    ARRAY_APPEND, ARRAY_CONCAT, ARRAY_REPLICATE, ARRAY_REVERSE, ARRAY_SCANL, ARRAY_SLICE, Boundary,
    Comparison, Foreign, GoFunction, Iteration, OBJECT_KEYS, Operator, TO_CHAR_ARRAY,
};
use crate::monomorphic::traversal::mentions_local;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Guarded, Literal, Local, LocalId, Pattern,
    PatternKind,
};
use crate::monotype::{Monotype, MonotypeId};
use crate::naming::VALUE;
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoExpression, GoPackage, GoStatement, GoType, GoUnaryOperator,
    SourceLine,
};

/// The most elements of a literal prefix stored in one assignment.
const PREFIX_ON_ONE_LINE: usize = 4;

/// The stages between an array and the consumer that reads it.
pub(super) struct Pipeline<'e> {
    source: Source<'e>,
    /// Nearest the source first.
    stages: Vec<Stage<'e>>,
    order: Order,
    /// The count of the elements a `filter` has let through so far, which stands for the
    /// position a later `mapWithIndex` reads: the position in the filtered array.
    counter: Option<String>,
    /// The source is the array under a `reverse`, read in the other order, so that the position
    /// of an element is counted from its end.
    reversed: bool,
}

enum Source<'e> {
    Array(GoExpression),
    /// `drop dropped array`, read from `array` past its first `dropped` elements without making
    /// the shorter array.
    Dropped {
        array: GoExpression,
        dropped: i64,
    },
    /// `first .. last` counting up.
    Range {
        first: i64,
        last: i64,
    },
    /// `first .. last` with bounds known when the loop starts: `count`
    /// elements from `first`, `step` apart.
    Stepping(Steps),
    Replicate {
        count: GoExpression,
        value: GoExpression,
    },
    Zip(Box<Zip<'e>>),
    Guard {
        condition: GoExpression,
        value: GoExpression,
    },
    /// An object's entries, read from `ordered`, the table of them in property order.
    Entries {
        object: GoExpression,
        ordered: GoExpression,
    },
    /// The arrays of `xs <> ys` or `concat xss`, one after the other: a loop over the parts
    /// around a loop over each.
    Parts(GoExpression),
    Sorted {
        array: GoExpression,
        steps: Steps,
    },
    /// The chars of `toCharArray text`, read from the string without making the array.
    CodeUnits(GoExpression),
}

pub(super) struct EntryLoop {
    object: GoExpression,
    key: String,
    value: String,
}

struct Zip<'e> {
    operands: Vec<Pipeline<'e>>,
    callback: Callback<'e>,
    produces: MonotypeId,
    count: GoExpression,
    /// `count` is below zero when an operand drops more elements than the array has, which a
    /// loop over the positions takes as none.
    may_be_negative: bool,
}

struct Steps {
    first: GoExpression,
    step: GoExpression,
    count: GoExpression,
}

/// What lies between a consumer and its source, nearest the consumer first.
enum Step<'e> {
    Bindings(&'e [Binding]),
    /// A `case` that only takes the value apart, such as a callback's `\(i /\ p) -> ...`.
    TakenApart(super::TakenApart<'e>),
    Stage {
        kind: StageKind,
        callback: Found<'e>,
        initial: Option<&'e Expression>,
        produces: MonotypeId,
        runs: bool,
    },
}

struct Stage<'e> {
    kind: StageKind,
    callback: Callback<'e>,
    /// The type of the elements the stage produces.
    produces: MonotypeId,
    state: Option<String>,
}

pub(super) struct Mapped<'e> {
    pub indexed: bool,
    pub function: &'e Expression,
    pub callback: Found<'e>,
    pub source: &'e Expression,
}

struct StageParts<'e> {
    kind: StageKind,
    callback: Found<'e>,
    inner: &'e Expression,
    initial: Option<&'e Expression>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StageKind {
    Map,
    MapWithIndex,
    Scan,
    Filter,
    Bind,
}

impl StageKind {
    fn keeps_positions(self) -> bool {
        matches!(self, StageKind::Map | StageKind::MapWithIndex | StageKind::Scan)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Order {
    Forward,
    Backward,
}

impl Order {
    fn flipped(self) -> Order {
        match self {
            Order::Forward => Order::Backward,
            Order::Backward => Order::Forward,
        }
    }
}

/// What a consumer asks of the elements it is given.
#[derive(Debug, Clone, Copy)]
pub(super) struct Demand {
    pub order: Order,
    /// The consumer reads each element's position in the source.
    pub positions: bool,
    /// The consumer leaves the loop with `break`, which needs a label when it nests a loop.
    pub breaks: bool,
    /// The pipeline runs inside another's loop, which counts positions only
    /// in its own source.
    pub nested: bool,
}

impl Demand {
    pub(super) const FORWARD: Demand =
        Demand { order: Order::Forward, positions: false, breaks: false, nested: false };
}

/// How a consumer reads the element its loop hands it.
#[derive(Clone, Copy)]
pub(super) enum Need<'c, 'e> {
    Nothing,
    /// As one argument of its callback.
    Argument {
        callback: &'c Callback<'e>,
        position: usize,
    },
    /// As its callback's argument and once more besides.
    Variable {
        callback: &'c Callback<'e>,
        position: usize,
    },
    /// As a value it stores, once.
    Value,
}

/// A loop being built: the source loop, then a frame for every stage that
/// guards or nests what follows it.
pub(super) struct Loop {
    frames: Vec<Frame>,
}

struct Frame {
    header: Header,
    body: Vec<GoStatement>,
}

enum Header {
    Range { index: Option<String>, element: String, iterable: GoExpression },
    Counting { variable: String, first: i64, last: i64 },
    Backward { index: Option<String>, element: String, array: GoExpression },
    Stepping { index: Option<String>, element: String, steps: Steps, order: Order },
    Positions { index: Option<String>, count: GoExpression },
    Entries { key: String, value: String, ordered: GoExpression },
    If(GoExpression, Option<SourceLine>),
}

pub(super) struct Opened {
    pub body: Loop,
    /// The consumer's element, or `_` when it needs none.
    pub element: GoExpression,
    /// The element's position in the source, when the consumer asked for it.
    pub index: Option<String>,
    /// `element` is an array whose elements are the consumer's, which a
    /// `concatMap` stage at the end of the pipeline hands over whole.
    pub spread: bool,
}

impl Need<'_, '_> {
    fn reads(self) -> bool {
        match self {
            Need::Nothing => false,
            Need::Argument { callback, position } => callback.reads(position),
            Need::Variable { .. } | Need::Value => true,
        }
    }
}

impl Loop {
    pub(super) fn body(&mut self) -> &mut Vec<GoStatement> {
        &mut self.frames.last_mut().expect("invariant violated: a loop has a frame").body
    }

    /// Adds what a nested pipeline works out before its loop, each statement in the outermost
    /// loop it does not depend on when it may move: `reverse q` for `t <- reverse q` inside
    /// `s <- segmentsOf p` runs once per `q`, not once per `s`. A statement never leaves a
    /// guard, which may be there to keep it from running.
    fn place(&mut self, mut statements: Vec<GoStatement>, movable: bool) {
        let innermost = self.frames.len() - 1;
        let changed = changed_names(&mut statements);
        let mut levels: FxHashMap<String, usize> = FxHashMap::default();
        let mut lines = vec![];
        for mut statement in statements {
            if let GoStatement::Line(_) = statement {
                lines.push(statement);
                continue;
            }
            // Only a definition of a name nothing changes afterwards moves: an array a loop
            // fills stays with the loop that fills it.
            let defines = matches!(statement, GoStatement::Define { .. });
            let kept = defined_names(&statement).iter().all(|name| !changed.contains(name));
            let level = match movable && defines && kept {
                true => self.outermost_level(&mut statement, &levels),
                false => innermost,
            };
            for name in defined_names(&statement) {
                levels.insert(name, level);
            }
            let body = &mut self.frames[level].body;
            body.append(&mut lines);
            body.push(statement);
        }
        self.frames[innermost].body.append(&mut lines);
    }

    fn outermost_level(
        &mut self,
        statement: &mut GoStatement,
        levels: &FxHashMap<String, usize>,
    ) -> usize {
        let read = read_names(statement);
        let mut level = self.frames.len() - 1;
        while level > 0 {
            let frame = &mut self.frames[level];
            let depends = read.iter().any(|name| {
                levels.get(name).is_some_and(|placed| *placed >= level) || frame.binds(name)
            });
            if depends || matches!(frame.header, Header::If(..)) {
                break;
            }
            level -= 1;
        }
        level
    }
}

impl Frame {
    /// Whether the frame's loop or the statements before its inner frames bind `name`.
    fn binds(&mut self, name: &str) -> bool {
        let header = match &self.header {
            Header::Range { index, element, .. }
            | Header::Backward { index, element, .. }
            | Header::Stepping { index, element, .. } => {
                element == name || index.as_deref() == Some(name)
            }
            Header::Counting { variable, .. } => variable == name,
            Header::Positions { index, .. } => index.as_deref() == Some(name),
            Header::Entries { key, value, .. } => key == name || value == name,
            Header::If(..) => false,
        };
        header || self.body.iter_mut().any(|statement| writes(statement, name))
    }
}

impl<'e> Pipeline<'e> {
    /// The pipeline followed by a `concatMap` stage.
    pub(super) fn then_bind(
        mut self,
        callback: Callback<'e>,
        produces: MonotypeId,
    ) -> Pipeline<'e> {
        self.stages.push(Stage { kind: StageKind::Bind, callback, produces, state: None });
        self
    }

    pub(super) fn keeps_positions(&self) -> bool {
        self.stages.iter().all(|stage| stage.kind.keeps_positions())
    }

    /// Whether the loop can hand its consumer each element's position without counting the
    /// elements itself: the parts of `xs <> ys` or `concat xss` each start again from zero
    /// unless a counter carries the position across them, and an object's entries have none.
    pub(super) fn has_positions(&self) -> bool {
        let source_has_positions = match self.source {
            Source::Parts(_) => self.counter.is_some(),
            Source::Entries { .. } => false,
            _ => true,
        };
        source_has_positions && self.keeps_positions()
    }

    /// The number of elements, when no stage changes it.
    pub(super) fn known_length(&self) -> Option<GoExpression> {
        if !self.keeps_positions() {
            return None;
        }
        source_length(&self.source)
    }

    fn count(&self) -> Option<GoExpression> {
        self.known_length()
    }
}

/// The number of elements a source hands the first stage.
fn source_length(source: &Source<'_>) -> Option<GoExpression> {
    Some(match source {
        Source::Array(array) => length(array.clone()),
        Source::Range { first, last } => GoExpression::Integer(last - first + 1),
        Source::Stepping(steps) => steps.count.clone(),
        Source::Dropped { array, dropped } => builtin_call(
            GoBuiltin::Max,
            vec![remaining(array.clone(), *dropped), GoExpression::Integer(0)],
        ),
        Source::Replicate { count, .. } => count.clone(),
        Source::Sorted { steps, .. } => steps.count.clone(),
        Source::Zip(zip) => match zip.may_be_negative {
            true => builtin_call(GoBuiltin::Max, vec![zip.count.clone(), GoExpression::Integer(0)]),
            false => zip.count.clone(),
        },
        Source::Guard { .. } | Source::Parts(_) | Source::CodeUnits(_) => return None,
        Source::Entries { object, .. } => length(field(object.clone(), "Keys")),
    })
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// Whether `array`, past any `let`, is a stage or a range that a
    /// consumer's loop can absorb.
    pub(super) fn is_fusible(&self, array: &Expression, demand: Demand) -> bool {
        let array = past_bindings(array);
        self.stage_parts(array, demand, false).is_some()
            || range_bounds(array).is_some()
            || self.unfolded_range(array).is_some()
            || (demand.order == Order::Forward && self.sorts_ints_ascending(array))
            || (demand.order == Order::Forward && self.generated(array).is_some())
    }

    /// The array `reverse` turns round, when the loop can read it from the other end instead: the
    /// consumer reads neither positions, which the loop counts from the array's end only for
    /// the elements that stay where they are, nor runs inside another loop, whose arrays are
    /// read forwards.
    fn reversed_source<'e>(&self, array: &'e Expression, demand: Demand) -> Option<&'e Expression> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
        let [reversed] = arguments.as_slice() else { return None };
        let reads_forwards = !demand.positions && !demand.nested;
        (foreign.calls(ARRAY_REVERSE) && reads_forwards).then_some(reversed)
    }

    fn guarded<'e>(&self, array: &'e Expression) -> Option<(&'e Expression, &'e Expression, bool)> {
        let (condition, then, otherwise) = choice(array)?;
        let constant = |expression: &Expression| {
            matches!(
                expression.kind,
                ExpressionKind::Unit
                    | ExpressionKind::Literal(_)
                    | ExpressionKind::Foreign { foreign: Foreign::Unit, .. }
            )
        };
        let single = |expression: &'e Expression| match &expression.kind {
            ExpressionKind::Array(elements) => match elements.as_slice() {
                [element] if constant(element) => Some(element),
                _ => None,
            },
            _ => None,
        };
        if let Some(kept) = single(then)
            && self.is_empty_array(otherwise)
        {
            return Some((condition, kept, true));
        }
        if let Some(kept) = single(otherwise)
            && self.is_empty_array(then)
        {
            return Some((condition, kept, false));
        }
        None
    }

    fn is_empty_array(&self, expression: &Expression) -> bool {
        match &expression.kind {
            ExpressionKind::Array(elements) => elements.is_empty(),
            ExpressionKind::Function(id) => {
                let function = self.program.function(*id);
                function.parameters.is_empty()
                    && !matches!(function.body.kind, ExpressionKind::Function(_))
                    && self.is_empty_array(&function.body)
            }
            _ => false,
        }
    }

    fn generated<'e>(&self, array: &'e Expression) -> Option<Generated<'e>> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
        if foreign.calls(ARRAY_REPLICATE)
            && let [count, value] = arguments.as_slice()
        {
            return Some(Generated::Replicate { count, value });
        }
        let zips = self.zips(array);
        let (callback, operands) = zips.into_iter().find_map(|(function, operands)| {
            if self.effect_after(function.monotype, operands.len()) {
                return None;
            }
            Some((self.callback(function, operands.len())?, operands))
        })?;
        Some(Generated::Zip { callback, operands })
    }

    fn zips<'e>(&self, array: &'e Expression) -> Vec<(&'e Expression, Vec<&'e Expression>)> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return vec![] };
        let Foreign::Call {
            boundary: Boundary { iteration: Some(Iteration::ZipWith), .. }, ..
        } = foreign
        else {
            return vec![];
        };
        let [function, left, right] = arguments.as_slice() else { return vec![] };
        let mut zips = vec![];
        if self.is_application(function) {
            for (partial, mut operands) in self.zips(left) {
                operands.push(right);
                zips.push((partial, operands));
            }
        }
        zips.push((function, vec![left, right]));
        zips
    }

    fn is_application(&self, function: &Expression) -> bool {
        let applies = |parameters: &[&Local], body: &Expression| {
            let ExpressionKind::Apply { function, arguments } = &body.kind else { return false };
            let ([applied, argument], [given]) = (parameters, arguments.as_slice()) else {
                return false;
            };
            matches!(function.kind, ExpressionKind::Local(id) if id == applied.id)
                && matches!(given.kind, ExpressionKind::Local(id) if id == argument.id)
        };
        match self.callback(function, 2) {
            Some(Found::Inline { parameters, body }) => applies(&parameters, body),
            Some(Found::Direct { callee, leading: [], .. }) => {
                let callee = self.program.function(callee);
                let parameters: Vec<&Local> = callee.parameters.iter().collect();
                applies(&parameters, &callee.body)
            }
            _ => false,
        }
    }

    /// The pipeline a `concatMap` callback returns, which can run as a loop
    /// nested in the caller's instead of building the array it returns.
    pub(super) fn nested_pipeline<'e>(
        &mut self,
        callback: &Callback<'e>,
    ) -> Option<&'e Expression> {
        let Callback::Inline { body, .. } = callback else { return None };
        let nested = Demand { nested: true, ..Demand::FORWARD };
        let mut inner = *body;
        loop {
            inner = past_bindings(inner);
            match self.taken_apart(inner) {
                Some(taken) => inner = taken.body,
                None => break,
            }
        }
        self.is_fusible(inner, nested).then_some(*body)
    }

    /// The one element of an array literal, past the `let`s and take-aparts around it.
    fn singleton<'e>(
        &mut self,
        mut expression: &'e Expression,
    ) -> Option<(Vec<Step<'e>>, &'e Expression)> {
        let mut steps = vec![];
        loop {
            if let ExpressionKind::Let { bindings, body } = &expression.kind {
                steps.push(Step::Bindings(bindings));
                expression = body;
            } else if let Some(taken) = self.taken_apart(expression) {
                steps.push(Step::TakenApart(taken));
                expression = taken.body;
            } else {
                break;
            }
        }
        match &expression.kind {
            ExpressionKind::Array(elements) => match elements.as_slice() {
                [element] => Some((steps, element)),
                _ => None,
            },
            _ => None,
        }
    }

    /// Evaluates what the stages and the source capture, in the order separate
    /// loops would have, and leaves the stages' callbacks to `open`. A `map`
    /// whose results nobody reads is dropped with its callback.
    pub(super) fn pipeline<'e>(
        &mut self,
        array: &'e Expression,
        demand: Demand,
        need: Need<'_, '_>,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Pipeline<'e>> {
        self.pipeline_reading(array, demand, need.reads(), out)
    }

    fn pipeline_reading<'e>(
        &mut self,
        array: &'e Expression,
        demand: Demand,
        read: bool,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Pipeline<'e>> {
        let mut demand = demand;
        let mut reversed = false;
        let mut steps = vec![];
        let mut current = array;
        let mut positional = demand.positions || demand.order == Order::Backward;
        let mut may_count = !demand.positions && demand.order == Order::Forward && !demand.nested;
        let mut counted = false;
        loop {
            if let ExpressionKind::Let { bindings, body } = &current.kind {
                steps.push(Step::Bindings(bindings));
                current = body;
                continue;
            }
            if let Some(taken) = self.taken_apart(current) {
                steps.push(Step::TakenApart(taken));
                current = taken.body;
                continue;
            }
            let parts = self.stage_parts(current, demand, positional).or_else(|| {
                let parts = self.stage_parts(current, demand, false)?;
                let counts = positional && may_count && parts.kind == StageKind::Filter;
                counted |= counts;
                counts.then_some(parts)
            });
            let parts = parts.filter(|parts| !reversed || parts.kind == StageKind::Map);
            let Some(StageParts { kind, callback, inner, initial }) = parts else {
                if !reversed
                    && !counted
                    && let Some(inner) = self.reversed_source(current, demand)
                {
                    // `map f (reverse xs)` reads `xs` from its end. Below the `reverse` only
                    // `map`s join the loop: they keep every element where it is.
                    reversed = true;
                    demand.order = demand.order.flipped();
                    positional = demand.order == Order::Backward;
                    may_count = false;
                    current = inner;
                    continue;
                }
                break;
            };
            if counted && kind == StageKind::MapWithIndex {
                break;
            }
            positional |= kind == StageKind::MapWithIndex;
            let produces = match self.monotypes.get(current.monotype) {
                Monotype::Array(element) => *element,
                _ => unreachable!("invariant violated: an array stage produces an array"),
            };
            steps.push(Step::Stage { kind, callback, initial, produces, runs: true });
            current = inner;
        }
        // Reads propagate from the consumer towards the source, the order of `steps`.
        let mut read = read;
        for step in &mut steps {
            let Step::Stage { kind, callback, runs, .. } = step else { continue };
            let reads = callback.reads(element_position(*kind));
            *runs = !kind.keeps_positions() || read;
            read = match kind {
                StageKind::Map | StageKind::MapWithIndex | StageKind::Scan => read && reads,
                StageKind::Filter => reads || read,
                StageKind::Bind => reads,
            };
        }
        let mut stages = vec![];
        for step in steps {
            match step {
                Step::Bindings(bindings) => self.bindings(bindings, out)?,
                Step::TakenApart(taken) => self.take_apart(taken, out)?,
                Step::Stage { kind, callback, initial, produces, runs: true } => {
                    let callback = self.capture(callback, out)?;
                    let state = match initial {
                        Some(initial) => Some(self.scan_state(initial, produces, out)?),
                        None => None,
                    };
                    stages.push(Stage { kind, callback, produces, state });
                }
                Step::Stage { runs: false, .. } => {}
            }
        }
        stages.reverse();
        let entries = stages.is_empty() && !positional && demand.order == Order::Forward;
        let source = match (literal_range(current), range_bounds(current)) {
            (Some((first, last)), _) if !positional => Source::Range { first, last },
            (_, Some(bounds)) => Source::Stepping(self.steps(bounds, read, out)?),
            (_, None) if let Some(unfolded) = self.unfolded_range(current) => {
                Source::Stepping(self.counted_up(unfolded, out)?)
            }
            // A reversed source is an array read by its positions, counted from its end.
            (_, None) if reversed => {
                let value = self.value(current, out)?;
                Source::Array(self.hoist(value, "array", out))
            }
            (_, None) if entries && let Some(object) = keys_of(current) => {
                let object = self.value(object, out)?;
                let object = self.hoist(object, "object", out);
                let in_order = self.qualified(GoPackage::Object, "InPropertyOrder");
                let ordered = self.hoist(call(in_order, vec![object.clone()]), "entries", out);
                Source::Entries { object, ordered }
            }
            (_, None) if demand.order == Order::Forward && self.sorts_ints_ascending(current) => {
                self.sorted_steps(current, out)?
            }
            (_, None) if may_count && !demand.breaks && self.has_parts(current) => {
                Source::Parts(self.parts(current, out)?)
            }
            (_, None) => {
                let demand = Demand { positions: positional, ..demand };
                self.source(current, demand, read, out)?
            }
        };
        let counts_parts = positional && matches!(source, Source::Parts(_));
        let counter = (counted || counts_parts).then(|| {
            let counter = self.temporary("position");
            out.push(GoStatement::Define {
                names: vec![counter.clone()],
                values: vec![GoExpression::Integer(0)],
            });
            counter
        });
        Ok(Pipeline { source, stages, order: demand.order, counter, reversed })
    }

    fn source<'e>(
        &mut self,
        array: &'e Expression,
        demand: Demand,
        read: bool,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Source<'e>> {
        let generated = (demand.order == Order::Forward).then(|| self.generated(array)).flatten();
        match generated {
            Some(Generated::Replicate { count, value }) => {
                let count = self.value(count, out)?;
                let count = match count {
                    GoExpression::Integer(count) => GoExpression::Integer(count.max(0)),
                    count if is_go_length(&count) => count,
                    count => {
                        let zero = GoExpression::Integer(0);
                        let count = builtin_call(GoBuiltin::Max, vec![count, zero]);
                        self.hoist(count, "count", out)
                    }
                };
                // A value no stage or consumer reads is not worked out: held in a variable, it
                // would be a variable Go rejects as unused.
                if !read {
                    return Ok(Source::Replicate { count, value: super::unit_value() });
                }
                let replicated = self.value(value, out)?;
                let replicated = self.typed_constant(replicated, value.monotype)?;
                let value = self.hoist(replicated, "value", out);
                Ok(Source::Replicate { count, value })
            }
            Some(Generated::Zip { callback, operands }) => {
                let callback = self.capture(callback, out)?;
                let produces = match self.monotypes.get(array.monotype) {
                    Monotype::Array(element) => *element,
                    _ => unreachable!("invariant violated: zipWith produces an array"),
                };
                let positional = Demand { positions: true, ..Demand::FORWARD };
                let mut pipelines = vec![];
                let mut lengths = vec![];
                for (position, operand) in operands.into_iter().enumerate() {
                    let reads = read && callback.reads(position);
                    let pipeline = self.pipeline_reading(operand, positional, reads, out)?;
                    let length = pipeline.count();
                    lengths.push(
                        length.expect("invariant violated: a positional pipeline has a length"),
                    );
                    pipelines.push(pipeline);
                }
                let shortest = lengths.iter().try_fold(i64::MAX, |shortest, length| match length {
                    GoExpression::Integer(length) => Some(shortest.min(*length)),
                    _ => None,
                });
                let mut may_be_negative = false;
                let count = match (shortest, common_array(&pipelines)) {
                    (Some(shortest), _) => GoExpression::Integer(shortest),
                    // `zip xs (drop 1 xs)` pairs each element with the next: `len(xs) - 1` of
                    // them, which is below zero only for an empty `xs`.
                    (None, Some((array, dropped))) => {
                        may_be_negative = dropped > 0;
                        remaining(array, dropped)
                    }
                    (None, None) => {
                        let count = builtin_call(GoBuiltin::Min, lengths);
                        self.hoist(count, "count", out)
                    }
                };
                let operands = pipelines;
                let zip = Zip { operands, callback, produces, count, may_be_negative };
                Ok(Source::Zip(Box::new(zip)))
            }
            None if demand.order == Order::Forward
                && !demand.positions
                && let ExpressionKind::Foreign { foreign, arguments } = &array.kind
                && foreign.calls(TO_CHAR_ARRAY) =>
            {
                let text = self.value(&arguments[0], out)?;
                Ok(Source::CodeUnits(self.hoist(text, "text", out)))
            }
            None => {
                if demand.order == Order::Forward
                    && !demand.positions
                    && let Some((condition, kept, holds)) = self.guarded(array)
                {
                    let condition = self.value(condition, out)?;
                    let condition = if holds { condition } else { negated(&condition) };
                    let mut ignored = vec![];
                    let value = self.value(kept, &mut ignored)?;
                    return Ok(Source::Guard { condition, value });
                }
                if demand.order == Order::Forward
                    && demand.positions
                    && let Some((dropped, whole)) = dropped_from_start(array)
                {
                    let value = self.value(whole, out)?;
                    let array = self.hoist(value, "array", out);
                    return Ok(Source::Dropped { array, dropped });
                }
                let value = self.value(array, out)?;
                Ok(Source::Array(self.hoist(value, "array", out)))
            }
        }
    }

    /// The loop over the parts and the header of the loop over each. When the consumer counts
    /// positions with `offset`, a part starts where the parts before it end, and an element's
    /// position is that start plus its index in the part, which leaves the inner loop a plain
    /// loop over an array.
    fn parts_loops(
        &mut self,
        parts: GoExpression,
        element: String,
        offset: Option<&str>,
        index: &Option<String>,
    ) -> (Frame, (Header, Vec<GoStatement>)) {
        let part = self.temporary("part");
        let mut outer_body = vec![];
        let mut prefix = vec![];
        let mut inner_index = None;
        if let Some(offset) = offset {
            let start = self.temporary("start");
            let ended = binary(
                GoBinaryOperator::Add,
                identifier_expression(offset),
                length(identifier_expression(&part)),
            );
            outer_body.push(GoStatement::Define {
                names: vec![start.clone()],
                values: vec![identifier_expression(offset)],
            });
            outer_body.push(GoStatement::Assign {
                targets: vec![identifier_expression(offset)],
                values: vec![ended],
            });
            if let Some(index) = index {
                let within = self.temporary("within");
                let position = binary(
                    GoBinaryOperator::Add,
                    identifier_expression(&start),
                    identifier_expression(&within),
                );
                prefix.push(GoStatement::Define {
                    names: vec![index.clone()],
                    values: vec![position],
                });
                inner_index = Some(within);
            }
        }
        let outer = Header::Range { index: None, element: part.clone(), iterable: parts };
        let iterable = identifier_expression(&part);
        let inner = Header::Range { index: inner_index, element, iterable };
        (Frame { header: outer, body: outer_body }, (inner, prefix))
    }

    /// Whether `array` is `xs <> ys` or `concat xss`.
    fn has_parts(&self, array: &Expression) -> bool {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return false };
        (foreign.calls(ARRAY_CONCAT) && arguments.len() == 1)
            || (foreign.calls(ARRAY_APPEND) && arguments.len() == 2)
    }

    /// The arrays `xs <> ys` or `concat xss` reads one after the other, as a slice of them.
    fn parts(&mut self, array: &Expression, out: &mut Vec<GoStatement>) -> GoResult<GoExpression> {
        let ExpressionKind::Foreign { arguments, .. } = &array.kind else {
            unreachable!("invariant violated: parts come from a foreign call")
        };
        let [left, right] = arguments.as_slice() else {
            let arrays = self.value(&arguments[0], out)?;
            return Ok(self.hoist(arrays, "parts", out));
        };
        let left = self.value(left, out)?;
        let left = self.hoist(left, "left", out);
        let right = self.value(right, out)?;
        let right = self.hoist(right, "right", out);
        let part = self.go_type(array.monotype)?;
        let type_ = GoType::Slice(Box::new(part));
        Ok(GoExpression::Composite { type_, fields: vec![(None, left), (None, right)] })
    }

    fn scan_state(
        &mut self,
        initial: &Expression,
        produces: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<String> {
        let value = self.value(initial, out)?;
        let state = self.temporary("scanned");
        out.push(self.define(state.clone(), value, produces)?);
        Ok(state)
    }

    /// Works out where a range's loop starts, which way it counts and how far.
    /// A loop that reads no element only needs to know how far.
    fn steps(
        &mut self,
        (first, last): (&Expression, &Expression),
        read: bool,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Steps> {
        if let Some((first, last)) = literal_bounds(first, last) {
            let step = GoExpression::Integer(if first > last { -1 } else { 1 });
            let count = GoExpression::Integer((last - first).abs() + 1);
            return Ok(Steps { first: GoExpression::Integer(first), step, count });
        }
        let start = self.value(first, out)?;
        let start = if is_simple(&start) {
            start
        } else {
            let start = self.typed_constant(start, first.monotype)?;
            self.hoist(start, "first", out)
        };
        let end = self.value(last, out)?;
        let function = GoFunction { package: GoPackage::Array, name: "RangeSteps" };
        let range_steps = self.go_function(function);
        let step = if read { self.temporary("step") } else { "_".into() };
        let count = self.temporary("count");
        let steps = super::call(range_steps, vec![start.clone(), end]);
        out.push(GoStatement::Define {
            names: vec![step.clone(), count.clone()],
            values: vec![steps],
        });
        let step = identifier_expression(&step);
        Ok(Steps { first: start, step, count: identifier_expression(&count) })
    }

    fn unfolded_range<'e>(&self, array: &'e Expression) -> Option<UnfoldedRange<'e>> {
        let ExpressionKind::Apply { function, arguments } = &array.kind else { return None };
        let ExpressionKind::Function(id) = function.kind else { return None };
        let looping = self.program.function(id);
        let (produced, carried) = looping.parameters.split_last()?;
        if arguments.len() != looping.parameters.len()
            || produced.monotype != array.monotype
            || !matches!(&arguments.last()?.kind, ExpressionKind::Array(elements) if elements.is_empty())
        {
            return None;
        }
        let ExpressionKind::If { condition, then, otherwise } = &looping.body.kind else {
            return None;
        };
        let is_produced = |expression: &Expression| matches!(expression.kind, ExpressionKind::Local(local) if local == produced.id);
        let (recursion, stops_when_greater) = match (is_produced(then), is_produced(otherwise)) {
            (true, false) => (otherwise.as_ref(), true),
            (false, true) => (then.as_ref(), false),
            _ => return None,
        };
        let ExpressionKind::Foreign {
            foreign: Foreign::Operator(Operator::Compare(comparison)),
            arguments: compared,
        } = &condition.kind
        else {
            return None;
        };
        let [left, right] = compared.as_slice() else { return None };
        let (state, bound) = match (comparison, stops_when_greater) {
            (Comparison::GreaterThan, true) | (Comparison::LessThanOrEqual, false) => (left, right),
            (Comparison::LessThan, true) | (Comparison::GreaterThanOrEqual, false) => (right, left),
            _ => return None,
        };
        let ExpressionKind::Local(state) = state.kind else { return None };
        let counter = carried.iter().position(|parameter| parameter.id == state)?;
        if !matches!(self.monotypes.get(carried[counter].monotype), Monotype::Int) {
            return None;
        }
        let last = match &bound.kind {
            ExpressionKind::Literal(Literal::Int(last)) => UnfoldedBound::Literal(*last),
            ExpressionKind::Local(local) => {
                let position = carried.iter().position(|parameter| parameter.id == *local)?;
                if position == counter {
                    return None;
                }
                UnfoldedBound::Argument(&arguments[position])
            }
            _ => return None,
        };
        let ExpressionKind::Apply { function: again, arguments: next } = &recursion.kind else {
            return None;
        };
        if !matches!(again.kind, ExpressionKind::Function(callee) if callee == id)
            || next.len() != arguments.len()
        {
            return None;
        }
        let is_local = |expression: &Expression, local: LocalId| matches!(expression.kind, ExpressionKind::Local(read) if read == local);
        let is_one = |expression: &Expression| {
            matches!(expression.kind, ExpressionKind::Literal(Literal::Int(1)))
        };
        let counts_up = match &next[counter].kind {
            ExpressionKind::Foreign {
                foreign: Foreign::Operator(Operator::IntAdd),
                arguments: added,
            } => match added.as_slice() {
                [left, right] => {
                    (is_local(left, state) && is_one(right))
                        || (is_one(left) && is_local(right, state))
                }
                _ => false,
            },
            _ => false,
        };
        let appends_counter = match &next[carried.len()].kind {
            ExpressionKind::Foreign { foreign: Foreign::Snoc, arguments: appended } => {
                matches!(appended.as_slice(), [onto, element] if is_local(onto, produced.id) && is_local(element, state))
            }
            _ => false,
        };
        let keeps_the_rest = carried.iter().enumerate().all(|(position, parameter)| {
            position == counter || is_local(&next[position], parameter.id)
        });
        (counts_up && appends_counter && keeps_the_rest)
            .then_some(UnfoldedRange { first: &arguments[counter], last })
    }

    fn sorted_steps(
        &mut self,
        sort: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Source<'static>> {
        let ExpressionKind::Foreign { arguments, .. } = &sort.kind else {
            unreachable!("invariant violated: a sort is a foreign call")
        };
        let values = self.value(&arguments[2], out)?;
        let values = self.hoist(values, "values", out);
        let function = GoFunction { package: GoPackage::Array, name: "SortedSteps" };
        let sorted_steps = self.go_function(function);
        let names = ["sorted", "first", "step"].map(|base| self.temporary(base));
        out.push(GoStatement::Define {
            names: names.to_vec(),
            values: vec![super::call(sorted_steps, vec![values])],
        });
        let [sorted, first, step] = names.map(|name| identifier_expression(&name));
        let count = self.temporary("count");
        out.push(GoStatement::Define {
            names: vec![count.clone()],
            values: vec![length(sorted.clone())],
        });
        let steps = Steps { first, step, count: identifier_expression(&count) };
        Ok(Source::Sorted { array: sorted, steps })
    }

    fn counted_up(
        &mut self,
        UnfoldedRange { first, last }: UnfoldedRange<'_>,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Steps> {
        let start = self.value(first, out)?;
        let start = if is_simple(&start) {
            start
        } else {
            let start = self.typed_constant(start, first.monotype)?;
            self.hoist(start, "first", out)
        };
        let end = match last {
            UnfoldedBound::Literal(last) => GoExpression::Integer(last),
            UnfoldedBound::Argument(last) => self.value(last, out)?,
        };
        let span = match (&start, &end) {
            (GoExpression::Integer(first), GoExpression::Integer(last)) => {
                GoExpression::Integer(last - first + 1)
            }
            (GoExpression::Integer(first), _) if *first <= 1 => {
                binary(GoBinaryOperator::Add, end, GoExpression::Integer(1 - first))
            }
            (GoExpression::Integer(first), _) => {
                binary(GoBinaryOperator::Subtract, end, GoExpression::Integer(first - 1))
            }
            _ => {
                let span = binary(GoBinaryOperator::Subtract, end, start.clone());
                binary(GoBinaryOperator::Add, span, GoExpression::Integer(1))
            }
        };
        let count = match span {
            GoExpression::Integer(span) => GoExpression::Integer(span.max(0)),
            span => {
                let count = self.temporary("count");
                out.push(GoStatement::Define {
                    names: vec![count.clone()],
                    values: vec![builtin_call(
                        GoBuiltin::Max,
                        vec![span, GoExpression::Integer(0)],
                    )],
                });
                identifier_expression(&count)
            }
        };
        Ok(Steps { first: start, step: GoExpression::Integer(1), count })
    }

    pub(super) fn mapped_parts<'e>(&self, array: &'e Expression) -> Option<Mapped<'e>> {
        let parts = self.stage_parts(array, Demand::FORWARD, false)?;
        let indexed = match parts.kind {
            StageKind::Map => false,
            StageKind::MapWithIndex => true,
            _ => return None,
        };
        let ExpressionKind::Foreign { arguments, .. } = &array.kind else { return None };
        let function = &arguments[0];
        Some(Mapped { indexed, function, callback: parts.callback, source: parts.inner })
    }

    fn stage_parts<'e>(
        &self,
        array: &'e Expression,
        demand: Demand,
        positional: bool,
    ) -> Option<StageParts<'e>> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
        if foreign.calls(ARRAY_SCANL) {
            let [callback, initial, inner] = arguments.as_slice() else { return None };
            if demand.order == Order::Backward || self.effect_after(callback.monotype, 2) {
                return None;
            }
            let callback = self.callback(callback, 2)?;
            let initial = Some(initial);
            return Some(StageParts { kind: StageKind::Scan, callback, inner, initial });
        }
        let Foreign::Call { boundary: Boundary { iteration: Some(iteration), .. }, .. } = foreign
        else {
            return None;
        };
        let (kind, callback, inner, arity) = match iteration {
            Iteration::Map => (StageKind::Map, &arguments[0], &arguments[1], 1),
            Iteration::MapWithIndex => (StageKind::MapWithIndex, &arguments[0], &arguments[1], 2),
            Iteration::Filter => (StageKind::Filter, &arguments[0], &arguments[1], 1),
            Iteration::Bind => (StageKind::Bind, &arguments[1], &arguments[0], 1),
            _ => return None,
        };
        if positional && !kind.keeps_positions() {
            return None;
        }
        if self.effect_after(callback.monotype, arity) {
            return None;
        }
        let callback = self.callback(callback, arity)?;
        Some(StageParts { kind, callback, inner, initial: None })
    }

    /// Starts the loop over a pipeline's source and runs every stage, leaving
    /// the consumer to add its part to the innermost body.
    pub(super) fn open(
        &mut self,
        pipeline: Pipeline<'_>,
        need: Need<'_, '_>,
        index_base: Option<&str>,
    ) -> GoResult<Opened> {
        let Pipeline { source, stages, order, counter, reversed } = pipeline;
        let needed = needed_inputs(&stages, need);
        let element = if needed[0] { self.element_name(&stages, 0, need) } else { "_".into() };
        let stage_positions = stages.iter().enumerate().any(|(position, stage)| {
            stage.kind == StageKind::MapWithIndex && needed[position + 1] && stage.callback.reads(0)
        });
        let index = match index_base {
            Some(base) => Some(self.temporary(base)),
            None if stage_positions => Some(self.temporary("index")),
            None => None,
        };
        let source_index = if counter.is_some() { None } else { index.clone() };
        // The position in the reversed array of the element at `source` in the array read.
        let mut from_end = None;
        let source_index = match (source_index, reversed) {
            (Some(index), true) => {
                let count = source_length(&source)
                    .expect("invariant violated: a reversed source is an array or a range");
                let source = self.temporary("source");
                let last = match count {
                    GoExpression::Integer(count) => GoExpression::Integer(count - 1),
                    count => binary(GoBinaryOperator::Subtract, count, GoExpression::Integer(1)),
                };
                let position =
                    binary(GoBinaryOperator::Subtract, last, identifier_expression(&source));
                from_end = Some(GoStatement::Define { names: vec![index], values: vec![position] });
                Some(source)
            }
            (index, _) => index,
        };
        let mut filters_left =
            stages.iter().filter(|stage| stage.kind == StageKind::Filter).count();
        let mut frames = vec![];
        let (header, prefix) = match source {
            Source::Parts(parts) => {
                let offset = counter.as_deref().filter(|_| filters_left == 0);
                let (outer, inner) = self.parts_loops(parts, element.clone(), offset, &index);
                frames.push(outer);
                inner
            }
            source => self.header(source, order, source_index, element.clone())?,
        };
        let mut prefix = prefix;
        prefix.extend(from_end);
        frames.push(Frame { header, body: prefix });
        let mut body = Loop { frames };
        let mut flow = identifier_expression(&element);
        let mut remaining = VecDeque::from(stages);
        // The position a `mapWithIndex` reads: in the source, or in the array of the innermost
        // `concatMap` callback's pipeline the loop has opened.
        let mut position = index.clone();
        while let Some(stage) = remaining.pop_front() {
            let downstream = needed_inputs(remaining.make_contiguous(), need)[0];
            flow = match stage.kind {
                StageKind::Map | StageKind::MapWithIndex if self.is_unit(stage.produces) => {
                    super::unit_value()
                }
                StageKind::Map | StageKind::MapWithIndex => {
                    let callback = &stage.callback;
                    let mut arguments = vec![];
                    if stage.kind == StageKind::MapWithIndex {
                        let index = position.as_deref().unwrap_or("_");
                        arguments.push(self.receive_index(callback, index, body.body()));
                    }
                    let position = arguments.len();
                    let argument = self.receive(flow, callback, position, true, body.body())?;
                    arguments.push(argument);
                    if takes_expression(remaining.make_contiguous(), need) {
                        self.callback_value(callback, arguments, body.body())?
                    } else {
                        let name = self.element_name(remaining.make_contiguous(), 0, need);
                        let sink = Sink::Define(name.clone());
                        self.apply_callback(
                            callback,
                            arguments,
                            stage.produces,
                            sink,
                            body.body(),
                        )?;
                        identifier_expression(&name)
                    }
                }
                StageKind::Filter => {
                    let callback = &stage.callback;
                    let argument = self.receive(flow, callback, 0, !downstream, body.body())?;
                    let arguments = vec![argument.clone()];
                    let condition = self.callback_value(callback, arguments, body.body())?;
                    let line = match callback {
                        Callback::Inline { body, .. } => self.branch_line(body.position)?,
                        Callback::Direct { .. } => None,
                    };
                    let header = Header::If(condition, line);
                    body.frames.push(Frame { header, body: vec![] });
                    if filters_left > 0 {
                        filters_left -= 1;
                        if filters_left == 0
                            && let Some(counter) = &counter
                        {
                            body.body().extend(counted_position(counter, index.as_deref()));
                        }
                    }
                    argument
                }
                StageKind::Bind => {
                    let callback = &stage.callback;
                    let argument = self.receive(flow, callback, 0, true, body.body())?;
                    let mut nested_index = None;
                    let source = match self.nested_pipeline(callback) {
                        Some(inner) => {
                            let demand = Demand { nested: true, ..Demand::FORWARD };
                            let mut prefix = vec![];
                            let nested =
                                self.pipeline_reading(inner, demand, downstream, &mut prefix)?;
                            // A scan's state starts afresh for each array.
                            let movable = crate::purity::is_deferrable(inner)
                                && nested.stages.iter().all(|stage| stage.kind != StageKind::Scan);
                            body.place(prefix, movable);
                            if nested.stages.iter().any(|stage| {
                                stage.kind == StageKind::MapWithIndex && stage.callback.reads(0)
                            }) {
                                nested_index = Some(self.temporary("index"));
                                position = nested_index.clone();
                            }
                            for stage in nested.stages.into_iter().rev() {
                                remaining.push_front(stage);
                            }
                            nested.source
                        }
                        None => {
                            if let Callback::Inline { body: returned, .. } = callback
                                && let Some((steps, single)) = self.singleton(returned)
                            {
                                for step in steps {
                                    match step {
                                        Step::Bindings(bound) => {
                                            self.bindings(bound, body.body())?
                                        }
                                        Step::TakenApart(taken) => {
                                            self.take_apart(taken, body.body())?
                                        }
                                        Step::Stage { .. } => {}
                                    }
                                }
                                flow = self.value(single, body.body())?;
                                continue;
                            }
                            let arguments = vec![argument];
                            let produced = self.callback_value(callback, arguments, body.body())?;
                            if remaining.is_empty() && matches!(need, Need::Value) {
                                return Ok(Opened { body, element: produced, index, spread: true });
                            }
                            Source::Array(produced)
                        }
                    };
                    let element = if needed_inputs(remaining.make_contiguous(), need)[0] {
                        self.element_name(remaining.make_contiguous(), 0, need)
                    } else {
                        "_".into()
                    };
                    let (header, prefix) =
                        self.header(source, Order::Forward, nested_index, element.clone())?;
                    body.frames.push(Frame { header, body: prefix });
                    identifier_expression(&element)
                }
                StageKind::Scan => self.scan_step(&stage, flow, body.body())?,
            };
        }
        let element = match need {
            Need::Nothing => identifier_expression("_"),
            Need::Argument { callback, position } => {
                self.receive(flow, callback, position, true, body.body())?
            }
            Need::Variable { callback, position } => {
                self.receive(flow, callback, position, false, body.body())?
            }
            Need::Value => flow,
        };
        Ok(Opened { body, element, index, spread: false })
    }

    /// The loop over a source, handing the consumer `element` and, when it
    /// asks for it, the element's position as `index`.
    fn header(
        &mut self,
        source: Source<'_>,
        order: Order,
        index: Option<String>,
        element: String,
    ) -> GoResult<(Header, Vec<GoStatement>)> {
        let header = match (source, order) {
            (Source::Array(iterable), Order::Forward) => Header::Range { index, element, iterable },
            (Source::Array(array), Order::Backward) => Header::Backward { index, element, array },
            // A consumer that stores each element at its position counts positions.
            (Source::Range { first, last }, order) if index.is_some() => {
                let steps = Steps {
                    first: GoExpression::Integer(first),
                    step: GoExpression::Integer(1),
                    count: GoExpression::Integer(last - first + 1),
                };
                Header::Stepping { index, element, steps, order }
            }
            (Source::Range { first, last }, _) => {
                let variable = if element == "_" { self.temporary(VALUE) } else { element };
                Header::Counting { variable, first, last }
            }
            (Source::Stepping(steps), order) => Header::Stepping { index, element, steps, order },
            (Source::Replicate { count, value }, Order::Forward) => {
                let mut prefix = vec![];
                if element != "_" {
                    prefix.push(GoStatement::Define { names: vec![element], values: vec![value] });
                }
                return Ok((Header::Positions { index, count }, prefix));
            }
            (Source::Sorted { array, steps }, Order::Forward) => {
                let count = steps.count.clone();
                if element == "_" {
                    return Ok((Header::Positions { index, count }, vec![]));
                }
                let index = index.unwrap_or_else(|| self.temporary("index"));
                let value = sorted_element(array, &steps, &index);
                let prefix =
                    vec![GoStatement::Define { names: vec![element], values: vec![value] }];
                return Ok((Header::Positions { index: Some(index), count }, prefix));
            }
            (Source::Dropped { array, dropped }, Order::Forward) => {
                let zero = GoExpression::Integer(0);
                let count =
                    builtin_call(GoBuiltin::Max, vec![remaining(array.clone(), dropped), zero]);
                if element == "_" {
                    return Ok((Header::Positions { index, count }, vec![]));
                }
                let index = index.unwrap_or_else(|| self.temporary("index"));
                let values = vec![past_dropped(array, dropped, &index)];
                let prefix = vec![GoStatement::Define { names: vec![element], values }];
                return Ok((Header::Positions { index: Some(index), count }, prefix));
            }
            (Source::Zip(zip), Order::Forward) => {
                if element == "_" {
                    return Ok((Header::Positions { index, count: zip.count }, vec![]));
                }
                let index = index.unwrap_or_else(|| self.temporary("index"));
                let mut prefix = vec![];
                let count = zip.count.clone();
                self.zip_element(*zip, &index, &element, &mut prefix)?;
                return Ok((Header::Positions { index: Some(index), count }, prefix));
            }
            (Source::CodeUnits(text), Order::Forward) => {
                let each = GoFunction { package: GoPackage::Prim, name: "EachCodeUnit" };
                let iterable = call(self.go_function(each), vec![text]);
                Header::Range { index, element, iterable }
            }
            (Source::Guard { condition, value }, Order::Forward) => {
                let mut prefix = vec![];
                if let Some(index) = index {
                    prefix.push(GoStatement::Define {
                        names: vec![index],
                        values: vec![GoExpression::Integer(0)],
                    });
                }
                if element != "_" {
                    prefix.push(GoStatement::Define { names: vec![element], values: vec![value] });
                }
                return Ok((Header::If(condition, None), prefix));
            }
            (Source::Entries { object, ordered }, Order::Forward) if index.is_none() => {
                let value = self.temporary(VALUE);
                let key = element;
                self.entry_loops.push(EntryLoop {
                    object: object.clone(),
                    key: key.clone(),
                    value: value.clone(),
                });
                Header::Entries { key, value, ordered }
            }
            (Source::Entries { .. }, _) => {
                unreachable!(
                    "invariant violated: an object's entries are read forwards, without positions"
                )
            }
            (
                Source::Replicate { .. }
                | Source::Zip(_)
                | Source::Dropped { .. }
                | Source::Guard { .. }
                | Source::Sorted { .. }
                | Source::CodeUnits(_),
                Order::Backward,
            ) => {
                unreachable!("invariant violated: generated arrays are read forwards")
            }
            (Source::Parts(_), _) => {
                unreachable!("invariant violated: the loop over parts opens two frames")
            }
        };
        Ok((header, vec![]))
    }

    fn zip_element(
        &mut self,
        zip: Zip<'_>,
        index: &str,
        element: &str,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let Zip { operands, callback, produces, .. } = zip;
        // A callback's Unit result defines no variable, as a `map` to Unit runs no callback.
        if self.is_unit(produces) {
            let values = vec![super::unit_value()];
            body.push(GoStatement::Define { names: vec![element.to_string()], values });
            return Ok(());
        }
        let mut arguments = vec![];
        for (position, operand) in operands.into_iter().enumerate() {
            let flow = self.element_at(operand, index, body)?;
            arguments.push(self.receive(flow, &callback, position, true, body)?);
        }
        let sink = Sink::Define(element.to_string());
        self.apply_callback(&callback, arguments, produces, sink, body)
    }

    fn element_at(
        &mut self,
        pipeline: Pipeline<'_>,
        index: &str,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let Pipeline { source, stages, .. } = pipeline;
        let mut flow = match source {
            Source::Array(array) => GoExpression::Index {
                value: Box::new(array),
                index: Box::new(identifier_expression(index)),
            },
            Source::Dropped { array, dropped } => past_dropped(array, dropped, index),
            Source::Range { first, .. } => {
                let step = GoExpression::Integer(1);
                let count = GoExpression::Integer(0);
                stepped_value(&Steps { first: GoExpression::Integer(first), step, count }, index)
            }
            Source::Stepping(steps) => stepped_value(&steps, index),
            Source::Replicate { value, .. } => value,
            Source::Sorted { array, steps } => sorted_element(array, &steps, index),
            Source::Guard { .. }
            | Source::Entries { .. }
            | Source::Parts(_)
            | Source::CodeUnits(_) => {
                unreachable!(
                    "invariant violated: a guard, an object, parts or chars are not read by position"
                )
            }
            Source::Zip(zip) if self.is_unit(zip.produces) => super::unit_value(),
            Source::Zip(zip) => {
                let element = self.temporary("element");
                self.zip_element(*zip, index, &element, body)?;
                identifier_expression(&element)
            }
        };
        for stage in stages {
            flow = match stage.kind {
                StageKind::Map | StageKind::MapWithIndex if self.is_unit(stage.produces) => {
                    super::unit_value()
                }
                StageKind::Map | StageKind::MapWithIndex => {
                    let mut arguments = vec![];
                    if stage.kind == StageKind::MapWithIndex {
                        arguments.push(self.receive_index(&stage.callback, index, body));
                    }
                    let position = arguments.len();
                    arguments.push(self.receive(flow, &stage.callback, position, true, body)?);
                    self.callback_value(&stage.callback, arguments, body)?
                }
                StageKind::Scan => self.scan_step(&stage, flow, body)?,
                StageKind::Filter | StageKind::Bind => {
                    unreachable!("invariant violated: a positional pipeline keeps positions")
                }
            };
        }
        Ok(flow)
    }

    fn scan_step(
        &mut self,
        stage: &Stage<'_>,
        flow: GoExpression,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let state = stage.state.clone().expect("invariant violated: a scan stage has a state");
        let accumulated = match &stage.callback {
            Callback::Inline { .. } => {
                let parameter = self.loop_variable(&stage.callback, 0, "accumulated");
                if parameter != "_" {
                    body.push(GoStatement::Define {
                        names: vec![parameter.clone()],
                        values: vec![identifier_expression(&state)],
                    });
                }
                identifier_expression(&parameter)
            }
            Callback::Direct { .. } => identifier_expression(&state),
        };
        let argument = self.receive(flow, &stage.callback, 1, true, body)?;
        let sink = Sink::Assign(state.clone());
        self.apply_callback(
            &stage.callback,
            vec![accumulated, argument],
            stage.produces,
            sink,
            body,
        )?;
        Ok(identifier_expression(&state))
    }

    /// Closes every frame of a loop into the statement that runs it. A consumer that leaves a
    /// loop nested in another, as an `any` over a `concatMap` does, leaves the outermost one,
    /// which it names; one whose pipeline only guards, with no loop, needs no `break`.
    pub(super) fn close(&mut self, mut body: Loop) -> GoStatement {
        let loops =
            body.frames.iter().filter(|frame| !matches!(frame.header, Header::If(..))).count();
        let label = match body.frames.last_mut() {
            // With no loop there is nothing to leave: the consumer's part is last.
            Some(innermost) if loops == 0 => {
                leave_to(&mut innermost.body, None);
                None
            }
            Some(innermost) if loops > 1 && leaves(&innermost.body) => {
                let label = self.temporary("search");
                leave_to(&mut innermost.body, Some(&label));
                Some(label)
            }
            _ => None,
        };
        let closed = self.close_frames(body);
        match label {
            Some(label) => GoStatement::LabeledLoop { label, body: vec![closed], once: true },
            None => closed,
        }
    }

    fn close_frames(&mut self, body: Loop) -> GoStatement {
        let mut inner: Vec<GoStatement> = vec![];
        for Frame { header, mut body } in body.frames.into_iter().rev() {
            body.append(&mut inner);
            let line = match &header {
                Header::If(_, line) => line.clone(),
                _ => None,
            };
            let statement = match header {
                Header::Range { index, element, iterable } => {
                    if let GoExpression::Identifier(array) = &iterable {
                        self.array_ranges.insert((element.clone(), array.clone()));
                    }
                    GoStatement::Range { index, element, iterable, body }
                }
                Header::Counting { variable, first, last } => GoStatement::Counting {
                    variable,
                    start: GoExpression::Integer(first),
                    end: GoExpression::Integer(last + 1),
                    body,
                },
                Header::Backward { index, element, array } => {
                    let index = index.unwrap_or_else(|| self.temporary("index"));
                    if element != "_" {
                        let indexed = GoExpression::Index {
                            value: Box::new(array.clone()),
                            index: Box::new(identifier_expression(&index)),
                        };
                        body.insert(
                            0,
                            GoStatement::Define { names: vec![element], values: vec![indexed] },
                        );
                    }
                    let one = GoExpression::Integer(1);
                    let last = binary(GoBinaryOperator::Subtract, length(array), one);
                    GoStatement::CountingDown { variable: index, start: last, body }
                }
                Header::Stepping { index, element, steps, order } => {
                    let counted = element != "_" || order == Order::Backward;
                    let index = index.or_else(|| counted.then(|| self.temporary("index")));
                    if let Some(index) = index.as_deref().filter(|_| element != "_") {
                        let values = vec![stepped_value(&steps, index)];
                        body.insert(0, GoStatement::Define { names: vec![element], values });
                    }
                    match (order, index) {
                        (Order::Backward, Some(variable)) => {
                            let start = match steps.count {
                                GoExpression::Integer(count) => GoExpression::Integer(count - 1),
                                count => binary(
                                    GoBinaryOperator::Subtract,
                                    count,
                                    GoExpression::Integer(1),
                                ),
                            };
                            GoStatement::CountingDown { variable, start, body }
                        }
                        (_, index) => {
                            let (element, iterable) = ("_".into(), steps.count);
                            GoStatement::Range { index, element, iterable, body }
                        }
                    }
                }
                Header::Positions { index, count } => {
                    GoStatement::Range { index, element: "_".into(), iterable: count, body }
                }
                Header::Entries { key, value, ordered } => {
                    self.entry_loops.retain(|entry| entry.key != key || entry.value != value);
                    let key_read = key != "_" && mentioned_in(&mut body, &key);
                    let value_read = mentioned_in(&mut body, &value);
                    let slot = key_read.then(|| self.temporary("slot"));
                    if let Some(slot) = &slot {
                        let read = GoExpression::Index {
                            value: Box::new(field(ordered.clone(), "Keys")),
                            index: Box::new(identifier_expression(slot)),
                        };
                        body.insert(
                            0,
                            GoStatement::Define { names: vec![key], values: vec![read] },
                        );
                    }
                    let element = if value_read { value } else { "_".into() };
                    let iterable = field(ordered, "Vals");
                    GoStatement::Range { index: slot, element, iterable, body }
                }
                Header::If(condition, _) => {
                    GoStatement::If { condition, then: body, otherwise: vec![] }
                }
            };
            lines::push_at(line, statement, &mut inner);
        }
        inner.pop().expect("invariant violated: a loop has a frame")
    }

    /// The argument a callback takes for the element in `flow`, bound to a
    /// variable unless it is already one or is read once, as an argument.
    pub(super) fn receive(
        &mut self,
        flow: GoExpression,
        callback: &Callback<'_>,
        position: usize,
        once: bool,
        body: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let parameter = match callback {
            Callback::Inline { parameters, body: callback_body } => {
                let parameter = parameters[position];
                if !mentions_local(callback_body, parameter.id) && once {
                    return Ok(flow);
                }
                Some(parameter)
            }
            Callback::Direct { .. } => None,
        };
        if is_simple(&flow) {
            if let Some(parameter) = parameter {
                self.locals.insert(parameter.id, flow.clone());
            }
            return Ok(flow);
        }
        let name = match parameter {
            Some(parameter) => self.bind_local(parameter),
            None if once => return Ok(flow),
            None => self.temporary("element"),
        };
        body.push(GoStatement::Define { names: vec![name.clone()], values: vec![flow] });
        Ok(identifier_expression(&name))
    }

    fn receive_index(
        &mut self,
        callback: &Callback<'_>,
        index: &str,
        body: &mut Vec<GoStatement>,
    ) -> GoExpression {
        let position = identifier_expression(index);
        match callback {
            Callback::Inline { parameters, body: callback_body } => {
                if !mentions_local(callback_body, parameters[0].id) {
                    return identifier_expression("_");
                }
                let name = self.bind_local(parameters[0]);
                body.push(GoStatement::Define {
                    names: vec![name.clone()],
                    values: vec![position],
                });
                identifier_expression(&name)
            }
            Callback::Direct { .. } => position,
        }
    }

    /// A name for the elements entering stage `position`: the parameter of the
    /// first callback that reads them, or a fresh `element`.
    fn element_name(
        &mut self,
        stages: &[Stage<'_>],
        position: usize,
        need: Need<'_, '_>,
    ) -> String {
        for stage in &stages[position..] {
            let Callback::Inline { parameters, body } = &stage.callback else {
                return self.temporary("element");
            };
            let parameter = parameters[element_position(stage.kind)];
            if mentions_local(body, parameter.id) {
                return self.bind_local(parameter);
            }
            if stage.kind != StageKind::Filter {
                return self.temporary("element");
            }
        }
        match need {
            Need::Argument { callback: Callback::Inline { parameters, body }, position }
                if mentions_local(body, parameters[position].id) =>
            {
                self.bind_local(parameters[position])
            }
            Need::Variable { callback: Callback::Inline { parameters, .. }, position } => {
                self.bind_local(parameters[position])
            }
            _ => self.temporary("element"),
        }
    }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn entry_value(
        &self,
        object: &Expression,
        key: &Expression,
    ) -> Option<GoExpression> {
        let (ExpressionKind::Local(object), ExpressionKind::Local(key)) = (&object.kind, &key.kind)
        else {
            return None;
        };
        let object = self.locals.get(object)?;
        let Some(GoExpression::Identifier(key)) = self.locals.get(key) else { return None };
        let entry = self
            .entry_loops
            .iter()
            .rev()
            .find(|entry| entry.object == *object && entry.key == *key)?;
        Some(identifier_expression(&entry.value))
    }

    /// A callback whose leading arguments are evaluated now, once.
    pub(super) fn capture<'e>(
        &mut self,
        found: Found<'e>,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Callback<'e>> {
        Ok(match found {
            Found::Inline { parameters, body } => Callback::Inline { parameters, body },
            Found::Direct { function, callee, leading } => {
                let mut values = vec![];
                for argument in leading {
                    let base = self.value_base(argument.monotype);
                    let value = self.value(argument, out)?;
                    values.push(self.hoist(value, &base, out));
                }
                Callback::Direct { function, callee, leading: values }
            }
        })
    }

    pub(super) fn built(
        &mut self,
        array: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        self.built_with_spare(array, 0, out)
    }

    /// The array a zip, a scan or a literal prefix of a fused pipeline builds, with room for
    /// `spare` more elements when its length is known.
    pub(super) fn built_with_spare(
        &mut self,
        array: &Expression,
        spare: usize,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return Ok(None) };
        if !matches!(self.monotypes.get(array.monotype), Monotype::Array(_)) {
            return Ok(None);
        }
        let zipped = matches!(self.generated(array), Some(Generated::Zip { .. }));
        let vectorised = if zipped {
            self.vectorised(Iteration::ZipWith, arguments, array.monotype, out)?
        } else {
            None
        };
        if let Some(vectorised) = vectorised {
            return Ok(Some(vectorised));
        }
        let calls_scanl = foreign.calls(ARRAY_SCANL);
        let scanned = calls_scanl && self.stage_parts(array, Demand::FORWARD, false).is_some();
        if zipped || scanned {
            let pipeline = self.pipeline(array, Demand::FORWARD, Need::Value, out)?;
            let parts = vec![Part::Loop(Box::new(pipeline))];
            return self.materialized(parts, None, spare, array.monotype, out).map(Some);
        }
        let Some(leaves) = self.appended_leaves(array) else { return Ok(None) };
        let mut leaves = leaves.into_iter().peekable();
        let base = match leaves.peek() {
            Some(Leaf::Array(first))
                if self.owns_operand(first) && !self.writes_in_place(first) =>
            {
                let first = *first;
                leaves.next();
                Some(self.value(first, out)?)
            }
            _ => None,
        };
        let mut parts = vec![];
        for leaf in leaves {
            let leading = parts.is_empty() && base.is_none();
            parts.push(self.part(leaf, leading, out)?);
        }
        self.materialized(parts, base, spare, array.monotype, out).map(Some)
    }

    /// The arrays `xs <> ys`, `concat [xs, ys]`, `snoc xs x` and their nestings put one after
    /// the other, when one of them is a pipeline that can write its elements straight into the
    /// array they make instead of into an array of its own.
    fn appended_leaves<'e>(&self, array: &'e Expression) -> Option<Vec<Leaf<'e>>> {
        let mut leaves = vec![];
        self.collect_leaves(array, &mut leaves);
        let fused = leaves.iter().any(|leaf| match leaf {
            Leaf::Array(array) => self.writes_in_place(array),
            Leaf::Element(_) => false,
        });
        (leaves.len() > 1 && fused).then_some(leaves)
    }

    /// Whether a part of an append is a pipeline that writes into the appended array. One a
    /// vector kernel would compute joins it too: the kernel's array would be copied again.
    fn writes_in_place(&self, array: &Expression) -> bool {
        !matches!(array.kind, ExpressionKind::Array(_)) && self.is_fusible(array, Demand::FORWARD)
    }

    fn collect_leaves<'e>(&self, array: &'e Expression, leaves: &mut Vec<Leaf<'e>>) {
        let ExpressionKind::Foreign { foreign, arguments } = &array.kind else {
            return leaves.push(Leaf::Array(array));
        };
        match arguments.as_slice() {
            [left, right] if foreign.calls(ARRAY_APPEND) => {
                self.collect_leaves(left, leaves);
                self.collect_leaves(right, leaves);
            }
            [arrays]
                if foreign.calls(ARRAY_CONCAT)
                    && let ExpressionKind::Array(arrays) = &arrays.kind =>
            {
                arrays.iter().for_each(|array| self.collect_leaves(array, leaves));
            }
            [array, element] if matches!(foreign, Foreign::Snoc) => {
                self.collect_leaves(array, leaves);
                leaves.push(Leaf::Element(element));
            }
            _ => leaves.push(Leaf::Array(array)),
        }
    }

    /// What one leaf of an append puts in the array: a literal's elements or the one `snoc`
    /// appends, a pipeline's elements, or an array's, all of them at once. The values of the leading
    /// literal are the `first` ones, the others are `appended`.
    fn part<'e>(
        &mut self,
        leaf: Leaf<'e>,
        leading: bool,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Part<'e>> {
        let name = if leading { "first" } else { "appended" };
        let elements = match leaf {
            Leaf::Element(element) => vec![element],
            Leaf::Array(array) => match &array.kind {
                ExpressionKind::Array(elements) => elements.iter().collect(),
                _ if self.writes_in_place(array) => {
                    let pipeline = self.pipeline(array, Demand::FORWARD, Need::Value, out)?;
                    return Ok(Part::Loop(Box::new(pipeline)));
                }
                _ => {
                    let value = self.value(array, out)?;
                    return Ok(Part::Whole(self.hoist(value, "array", out)));
                }
            },
        };
        let mut values = vec![];
        for element in elements {
            let value = self.value(element, out)?;
            // A slot of the built array gives a constant its type.
            let value = if is_settled(&value) {
                value
            } else {
                let value = self.typed_constant(value, element.monotype)?;
                self.hoist(value, name, out)
            };
            values.push(value);
        }
        Ok(Part::Values(values))
    }

    /// The array of the parts one after the other, built in one allocation when every part's
    /// length is known and each element written at its position, or appended otherwise. An
    /// owned `base` is appended to in place.
    fn materialized(
        &mut self,
        parts: Vec<Part<'_>>,
        base: Option<GoExpression>,
        spare: usize,
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let array_type = self.go_type(monotype)?;
        let built = self.temporary("built");
        let lengths: Vec<Option<Length>> = parts.iter().map(Part::length).collect();
        let positioned = base.is_none() && lengths.iter().all(Option::is_some);
        let known = lengths.iter().flatten().fold(Length::ZERO, |total, length| total.plus(length));
        let allocation = match base {
            Some(base) if known.is_zero() && spare == 0 => base,
            Some(base) => {
                let room = known.plus(&Length::constant(spare)).expression();
                self.slices("Grow", vec![base, room])
            }
            None if positioned => {
                let mut arguments = vec![GoExpression::Type(array_type), known.expression()];
                if spare > 0 {
                    arguments.push(known.plus(&Length::constant(spare)).expression());
                }
                builtin_call(GoBuiltin::Make, arguments)
            }
            None if known.terms.is_empty() => {
                let fields = match parts.first() {
                    Some(Part::Values(values)) => {
                        values.iter().map(|value| (None, value.clone())).collect()
                    }
                    _ => vec![],
                };
                GoExpression::Composite { type_: array_type, fields }
            }
            None => {
                let room = known.plus(&Length::constant(spare)).expression();
                let arguments =
                    vec![GoExpression::Type(array_type), GoExpression::Integer(0), room];
                builtin_call(GoBuiltin::Make, arguments)
            }
        };
        let composite = matches!(allocation, GoExpression::Composite { .. });
        out.push(GoStatement::Define { names: vec![built.clone()], values: vec![allocation] });
        let mut offset = Length::ZERO;
        for (position, (part, length)) in parts.into_iter().zip(lengths).enumerate() {
            match (positioned, part) {
                (_, Part::Values(_)) if composite && position == 0 => {}
                (true, Part::Values(values)) => {
                    let slot = |position: usize| {
                        indexed(&built, offset.plus(&Length::constant(position)).expression())
                    };
                    if values.len() <= PREFIX_ON_ONE_LINE {
                        let targets = (0..values.len()).map(slot).collect();
                        if !values.is_empty() {
                            out.push(GoStatement::Assign { targets, values });
                        }
                    } else {
                        for (position, value) in values.into_iter().enumerate() {
                            out.push(GoStatement::Assign {
                                targets: vec![slot(position)],
                                values: vec![value],
                            });
                        }
                    }
                }
                (true, Part::Whole(array)) => {
                    let rest = match offset.is_zero() {
                        true => identifier_expression(&built),
                        false => GoExpression::Slice {
                            value: Box::new(identifier_expression(&built)),
                            low: Some(Box::new(offset.expression())),
                            high: None,
                        },
                    };
                    let copied = builtin_call(GoBuiltin::Copy, vec![rest, array]);
                    out.push(GoStatement::Expression(copied));
                }
                (false, Part::Values(mut values)) => {
                    values.insert(0, identifier_expression(&built));
                    out.push(appended_to(&built, values));
                }
                (false, Part::Whole(array)) => {
                    let spread = GoExpression::Spread(Box::new(array));
                    out.push(appended_to(&built, vec![identifier_expression(&built), spread]));
                }
                (positioned, Part::Loop(pipeline)) => {
                    let saved = self.tail_loop.take();
                    let opened = self.open(*pipeline, Need::Value, positioned.then_some("index"));
                    self.tail_loop = saved;
                    let mut opened = opened?;
                    // The loop may count positions for a mapWithIndex of its own: only an array made
                    // at its full length is written by position.
                    let position = opened.index.as_ref().filter(|_| positioned);
                    let stored = match position {
                        Some(index) => {
                            let slot = Length::term(identifier_expression(index)).plus(&offset);
                            GoStatement::Assign {
                                targets: vec![indexed(&built, slot.expression())],
                                values: vec![opened.element],
                            }
                        }
                        None => {
                            let element = if opened.spread {
                                GoExpression::Spread(Box::new(opened.element))
                            } else {
                                opened.element
                            };
                            appended_to(&built, vec![identifier_expression(&built), element])
                        }
                    };
                    opened.body.body().push(stored);
                    let statement = self.close(opened.body);
                    out.push(statement);
                }
            }
            if let Some(length) = length {
                offset = offset.plus(&length);
            }
        }
        Ok(identifier_expression(&built))
    }

    /// Performs an effect for every element of a pipeline, running its stages
    /// in the loop instead of building the arrays between them. The effects
    /// run in the pipeline's order, and the stages' callbacks are pure, so
    /// interleaving them with the effects is not observable.
    pub(super) fn each_fused(
        &mut self,
        array: &Expression,
        element: &Local,
        body: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let callback = Callback::Inline { parameters: vec![element], body };
        let need = Need::Argument { callback: &callback, position: 0 };
        let pipeline = self.pipeline(array, Demand::FORWARD, need, out)?;
        let saved = self.tail_loop.take();
        let opened = self.open(pipeline, need, None).and_then(|mut opened| {
            self.sink(body, Mode::Perform, Sink::Discard, opened.body.body())?;
            Ok(opened)
        });
        self.tail_loop = saved;
        let statement = self.close(opened?.body);
        out.push(statement);
        Ok(())
    }

    /// The number of elements a pipeline produces, counted without building them.
    pub(super) fn fused_length(
        &mut self,
        array: &Expression,
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let pipeline = self.pipeline(array, Demand::FORWARD, Need::Nothing, out)?;
        if let Some(known) = pipeline.known_length() {
            return Ok(known);
        }
        let count = self.temporary("count");
        out.push(self.define(count.clone(), GoExpression::Integer(0), monotype)?);
        let saved = self.tail_loop.take();
        let opened = self.open(pipeline, Need::Nothing, None);
        self.tail_loop = saved;
        let mut opened = opened?;
        opened.body.body().push(GoStatement::Assign {
            targets: vec![identifier_expression(&count)],
            values: vec![binary(
                GoBinaryOperator::Add,
                identifier_expression(&count),
                GoExpression::Integer(1),
            )],
        });
        let statement = self.close(opened.body);
        out.push(statement);
        Ok(identifier_expression(&count))
    }
}

/// Whether the elements entering each stage, and finally the consumer, are read.
fn needed_inputs(stages: &[Stage<'_>], need: Need<'_, '_>) -> Vec<bool> {
    let mut needed = vec![false; stages.len() + 1];
    needed[stages.len()] = need.reads();
    for (position, stage) in stages.iter().enumerate().rev() {
        let reads = stage.callback.reads(element_position(stage.kind));
        needed[position] = match stage.kind {
            StageKind::Map | StageKind::MapWithIndex | StageKind::Scan => {
                needed[position + 1] && reads
            }
            StageKind::Filter => reads || needed[position + 1],
            StageKind::Bind => reads,
        };
    }
    needed
}

/// Whether what a stage produces can be handed on as an expression: its only
/// reader takes it as one argument of a call.
fn takes_expression(downstream: &[Stage<'_>], need: Need<'_, '_>) -> bool {
    match downstream.first() {
        Some(stage) => {
            stage.kind != StageKind::Filter && matches!(stage.callback, Callback::Direct { .. })
        }
        None => {
            matches!(need, Need::Argument { callback: Callback::Direct { .. }, .. } | Need::Value)
        }
    }
}

fn element_position(kind: StageKind) -> usize {
    match kind {
        StageKind::MapWithIndex | StageKind::Scan => 1,
        _ => 0,
    }
}

enum Generated<'e> {
    Replicate { count: &'e Expression, value: &'e Expression },
    Zip { callback: Found<'e>, operands: Vec<&'e Expression> },
}

fn mentioned_in(body: &mut [GoStatement], name: &str) -> bool {
    body.iter_mut().any(|statement| mentions(statement, name))
}

fn keys_of(array: &Expression) -> Option<&Expression> {
    let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
    match arguments.as_slice() {
        [object] if foreign.calls(OBJECT_KEYS) => Some(object),
        _ => None,
    }
}

fn indexed(array: &str, slot: GoExpression) -> GoExpression {
    GoExpression::Index { value: Box::new(identifier_expression(array)), index: Box::new(slot) }
}

fn past_bindings(mut expression: &Expression) -> &Expression {
    while let ExpressionKind::Let { body, .. } = &expression.kind {
        expression = body;
    }
    expression
}

/// The element at `index` of a range: `first + index*step`, which wraps like the range's own
/// arithmetic.
fn sorted_element(array: GoExpression, steps: &Steps, index: &str) -> GoExpression {
    GoExpression::Index { value: Box::new(array), index: Box::new(stepped_value(steps, index)) }
}

fn stepped_value(steps: &Steps, index: &str) -> GoExpression {
    let position = identifier_expression(index);
    let offset = match steps.step {
        GoExpression::Integer(1) => position,
        GoExpression::Integer(-1) => {
            return binary(GoBinaryOperator::Subtract, steps.first.clone(), position);
        }
        _ => binary(GoBinaryOperator::Multiply, position, steps.step.clone()),
    };
    match steps.first {
        GoExpression::Integer(0) => offset,
        _ => binary(GoBinaryOperator::Add, steps.first.clone(), offset),
    }
}

/// Whether the value is Go's `len` of something, converted or not, which is never negative.
fn is_go_length(value: &GoExpression) -> bool {
    match value {
        GoExpression::Conversion { value, .. } => is_go_length(value),
        GoExpression::Call { function, .. } => function.is_builtin(GoBuiltin::Len),
        _ => false,
    }
}

/// Whether the value is a constant, a local, or a composite of them, which reads the same
/// wherever it is written.
fn is_settled(value: &GoExpression) -> bool {
    match value {
        GoExpression::Identifier(_)
        | GoExpression::Qualified { .. }
        | GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::String(_)
        | GoExpression::Rune(_)
        | GoExpression::Boolean(_) => true,
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => is_settled(operand),
        GoExpression::Composite { fields, .. } => fields.iter().all(|(_, field)| is_settled(field)),
        _ => false,
    }
}

/// The bounds of `first .. last`.
fn range_bounds(array: &Expression) -> Option<(&Expression, &Expression)> {
    let ExpressionKind::Foreign { foreign: Foreign::Range, arguments } = &array.kind else {
        return None;
    };
    let [first, last] = arguments.as_slice() else { return None };
    Some((first, last))
}

/// `first .. last` with literal bounds that count up.
fn literal_range(array: &Expression) -> Option<(i64, i64)> {
    let (first, last) = range_bounds(array)?;
    let (first, last) = literal_bounds(first, last)?;
    (first <= last && last < i64::from(i32::MAX)).then_some((first, last))
}

fn literal_bounds(first: &Expression, last: &Expression) -> Option<(i64, i64)> {
    let ExpressionKind::Literal(Literal::Int(first)) = &first.kind else { return None };
    let ExpressionKind::Literal(Literal::Int(last)) = &last.kind else { return None };
    Some((*first, *last))
}

fn body(alternative: &Alternative) -> Option<&Expression> {
    match &alternative.body {
        Guarded::Unconditional(body) => Some(body),
        Guarded::Guards(_) => None,
    }
}

fn choice(expression: &Expression) -> Option<(&Expression, &Expression, &Expression)> {
    match &expression.kind {
        ExpressionKind::If { condition, then, otherwise } => Some((condition, then, otherwise)),
        ExpressionKind::Case { scrutinees, alternatives } => {
            let ([scrutinee], [first, second]) = (scrutinees.as_slice(), alternatives.as_slice())
            else {
                return None;
            };
            let truth = |alternative: &Alternative| match alternative.patterns.as_slice() {
                [Pattern { kind: PatternKind::Literal(Literal::Boolean(truth)), .. }] => {
                    Some(Some(*truth))
                }
                [Pattern { kind: PatternKind::Wildcard, .. }] => Some(None),
                _ => None,
            };
            match (truth(first)?, truth(second)?) {
                (Some(true), Some(false) | None) => Some((scrutinee, body(first)?, body(second)?)),
                (Some(false), Some(true) | None) => Some((scrutinee, body(second)?, body(first)?)),
                _ => None,
            }
        }
        _ => None,
    }
}

/// What the last `filter` of a pipeline whose positions are counted does with an element it lets
/// through: it takes the count so far as the element's position, `index`, and counts the element.
fn counted_position(counter: &str, index: Option<&str>) -> Vec<GoStatement> {
    let count = identifier_expression(counter);
    let mut statements = vec![];
    if let Some(index) = index {
        statements.push(GoStatement::Define {
            names: vec![index.to_string()],
            values: vec![count.clone()],
        });
    }
    let next = binary(GoBinaryOperator::Add, count.clone(), GoExpression::Integer(1));
    statements.push(GoStatement::Assign { targets: vec![count], values: vec![next] });
    statements
}

struct UnfoldedRange<'e> {
    first: &'e Expression,
    last: UnfoldedBound<'e>,
}

enum UnfoldedBound<'e> {
    Literal(i64),
    Argument(&'e Expression),
}

/// Whether a consumer's statements leave its loop, with a `break` outside any loop or `switch`
/// of their own.
fn leaves(statements: &[GoStatement]) -> bool {
    statements.iter().any(|statement| match statement {
        GoStatement::Break => true,
        GoStatement::If { then, otherwise, .. } => leaves(then) || leaves(otherwise),
        GoStatement::IfAssert { then, .. } => leaves(then),
        _ => false,
    })
}

/// Makes each `break` that leaves the consumer's loop leave the loop named `label`, or drops
/// it when there is no loop.
fn leave_to(statements: &mut Vec<GoStatement>, label: Option<&str>) {
    statements.retain(|statement| label.is_some() || !matches!(statement, GoStatement::Break));
    for statement in statements {
        match statement {
            GoStatement::Break => {
                let label = label.expect("invariant violated: only a labelled break is kept");
                *statement = GoStatement::BreakTo(label.into());
            }
            GoStatement::If { then, otherwise, .. } => {
                leave_to(then, label);
                leave_to(otherwise, label);
            }
            GoStatement::IfAssert { then, .. } => leave_to(then, label),
            _ => {}
        }
    }
}

/// `slice k (length xs) xs`, which `drop k xs` is for a literal `k` above zero: `xs` past its
/// first `k` elements.
fn dropped_from_start(array: &Expression) -> Option<(i64, &Expression)> {
    let ExpressionKind::Foreign { foreign, arguments } = &array.kind else { return None };
    if !foreign.calls(ARRAY_SLICE) {
        return None;
    }
    let [start, end, whole] = arguments.as_slice() else { return None };
    let ExpressionKind::Literal(Literal::Int(dropped)) = start.kind else { return None };
    let ExpressionKind::Foreign {
        foreign: Foreign::Operator(Operator::ArrayLength),
        arguments: measured,
    } = &end.kind
    else {
        return None;
    };
    (dropped >= 0 && same_place(&measured[0], whole)).then_some((dropped, whole))
}

/// Whether two expressions read the same local, or the same field of it.
fn same_place(left: &Expression, right: &Expression) -> bool {
    match (&left.kind, &right.kind) {
        (ExpressionKind::Local(left), ExpressionKind::Local(right)) => left == right,
        (
            ExpressionKind::Access { record: left, label: left_label },
            ExpressionKind::Access { record: right, label: right_label },
        ) => left_label == right_label && same_place(left, right),
        _ => false,
    }
}

/// The one array every operand of a zip reads by position, with the most elements any of them
/// drops from its start, when they all read one.
fn common_array(operands: &[Pipeline<'_>]) -> Option<(GoExpression, i64)> {
    let mut common: Option<(&GoExpression, i64)> = None;
    for operand in operands {
        if !operand.keeps_positions() {
            return None;
        }
        let (array, dropped) = match &operand.source {
            Source::Array(array) => (array, 0),
            Source::Dropped { array, dropped } => (array, *dropped),
            _ => return None,
        };
        common = match common {
            None => Some((array, dropped)),
            Some((seen, most)) if seen == array => Some((seen, most.max(dropped))),
            Some(_) => return None,
        };
    }
    common.map(|(array, dropped)| (array.clone(), dropped))
}

/// `len(array) - dropped`, which is below zero when `array` is shorter.
fn remaining(array: GoExpression, dropped: i64) -> GoExpression {
    match dropped {
        0 => length(array),
        dropped => {
            binary(GoBinaryOperator::Subtract, length(array), GoExpression::Integer(dropped))
        }
    }
}

/// `array[index + dropped]`.
fn past_dropped(array: GoExpression, dropped: i64, index: &str) -> GoExpression {
    let position = match dropped {
        0 => identifier_expression(index),
        dropped => binary(
            GoBinaryOperator::Add,
            identifier_expression(index),
            GoExpression::Integer(dropped),
        ),
    };
    GoExpression::Index { value: Box::new(array), index: Box::new(position) }
}

/// The names a statement defines.
fn defined_names(statement: &GoStatement) -> Vec<String> {
    match statement {
        GoStatement::Define { names, .. } => names.clone(),
        GoStatement::Variable { name, .. } => vec![name.clone()],
        _ => vec![],
    }
}

/// The names a statement reads or writes.
fn read_names(statement: &mut GoStatement) -> Vec<String> {
    let mut names = vec![];
    crate::go_traversal::each_expression_in_statement(statement, |expression| {
        if let GoExpression::Identifier(name) = expression {
            names.push(name.clone());
        }
    });
    if let GoStatement::Assign { targets, .. } = statement {
        for target in targets {
            if let GoExpression::Identifier(name) = target {
                names.push(name.clone());
            }
        }
    }
    names
}

/// The names the statements assign to after defining them, anywhere inside them.
fn changed_names(statements: &mut [GoStatement]) -> rustc_hash::FxHashSet<String> {
    struct Assigned(rustc_hash::FxHashSet<String>);
    impl crate::go_traversal::Walk for Assigned {
        fn statement(&mut self, statement: &mut GoStatement) {
            if let GoStatement::Assign { targets, .. } = statement {
                for target in targets.iter() {
                    if let Some(root) = super::aliases::target_root(target) {
                        self.0.insert(root.to_string());
                    }
                }
            }
            crate::go_traversal::statement(self, statement);
        }
    }
    let mut assigned = Assigned(rustc_hash::FxHashSet::default());
    for statement in statements {
        crate::go_traversal::Walk::statement(&mut assigned, statement);
    }
    assigned.0
}

/// One leaf of an append, before its part is worked out.
#[derive(Clone, Copy)]
enum Leaf<'e> {
    Array(&'e Expression),
    /// The element `snoc` appends.
    Element(&'e Expression),
}

/// What one leaf of an append writes into the array it makes.
enum Part<'e> {
    Values(Vec<GoExpression>),
    /// An array, copied whole.
    Whole(GoExpression),
    Loop(Box<Pipeline<'e>>),
}

impl Part<'_> {
    fn length(&self) -> Option<Length> {
        match self {
            Part::Values(values) => Some(Length::constant(values.len())),
            Part::Whole(array) => Some(Length::term(length(array.clone()))),
            Part::Loop(pipeline) => pipeline.count().map(|count| match count {
                GoExpression::Integer(count) => Length { terms: vec![], constant: count },
                count => Length::term(count),
            }),
        }
    }
}

/// A sum of lengths, its constants added up: `len(xs) + len(ys) + 2`.
#[derive(Clone)]
struct Length {
    terms: Vec<GoExpression>,
    constant: i64,
}

impl Length {
    const ZERO: Length = Length { terms: vec![], constant: 0 };

    fn constant(count: usize) -> Length {
        Length { terms: vec![], constant: count as i64 }
    }

    fn term(count: GoExpression) -> Length {
        Length { terms: vec![count], constant: 0 }
    }

    fn plus(&self, other: &Length) -> Length {
        let mut terms = self.terms.clone();
        terms.extend(other.terms.iter().cloned());
        Length { terms, constant: self.constant + other.constant }
    }

    fn is_zero(&self) -> bool {
        self.terms.is_empty() && self.constant == 0
    }

    fn expression(&self) -> GoExpression {
        let mut terms = self.terms.iter().cloned();
        let Some(first) = terms.next() else { return GoExpression::Integer(self.constant) };
        let sum = terms.fold(first, |sum, term| binary(GoBinaryOperator::Add, sum, term));
        match self.constant {
            0 => sum,
            constant => binary(GoBinaryOperator::Add, sum, GoExpression::Integer(constant)),
        }
    }
}

/// `built = append(arguments...)`, the first argument being `built`.
fn appended_to(built: &str, arguments: Vec<GoExpression>) -> GoStatement {
    let appended = builtin_call(GoBuiltin::Append, arguments);
    GoStatement::Assign { targets: vec![identifier_expression(built)], values: vec![appended] }
}
