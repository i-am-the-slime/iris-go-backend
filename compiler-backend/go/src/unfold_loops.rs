//! `unfoldr` into an array whose state holds a `Data.Map`, as a local loop that appends what
//! each step produces:
//!
//! ```text
//! unfoldr step seed = loop seed []
//!   where loop state produced = case step state of
//!           Just (Tuple value next) -> loop next (snoc produced value)
//!           Nothing -> produced
//! ```
//!
//! The simplifier inlines a known step into the loop and case-of-case removes the `Maybe` and the
//! `Tuple`, so that the state is a parameter of a self tail call: a value the map webs follow
//! from one step to the next, whose maps may be Go maps or B-trees changed in place
//! ([`crate::emit::hash_maps`]). Behind the foreign's closures the state would be a value of a
//! `Maybe` the webs cannot give a native map. The array grows in place, which a persistent
//! program does not do, so it keeps the foreign.

use smol_str::SmolStr;

use crate::context::Context;
use crate::foreign::Foreign;
use crate::modules::Modules;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, FunctionSpelling, Guarded, Local, Pattern,
    PatternKind, Program, SourcePosition,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};

const UNFOLDABLE_MODULE: &str = "Data.Unfoldable";

const MAP_MODULE: &str = "Data.Map.Internal";

/// How deep into records and products a state's map is looked for.
const DEPTH_LIMIT: usize = 3;

pub fn loop_unfolds<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    modules: &Modules,
    context: &mut Context<'_, Q>,
    next_local: &mut u32,
) where
    Q: checking::ExternalQueries,
{
    let Some(unfoldable) = file_of(modules, UNFOLDABLE_MODULE) else { return };
    let Some(map_file) = file_of(modules, MAP_MODULE) else { return };
    for index in 0..program.functions.len() {
        let function = &program.functions[index];
        let spelling = monotypes.function_spellings.get(&function.name);
        let is_unfoldr = matches!(spelling, Some(FunctionSpelling::Specialized { name, .. })
            if name == "unfoldr");
        if function.origin != Some(unfoldable) || !is_unfoldr || !function.parameters.is_empty() {
            continue;
        }
        let Some(unfold) = Unfold::of(function.result, monotypes, context) else { continue };
        let mut maps = Maps { monotypes, context, map_file };
        if !maps.holds_map(unfold.state, 0) {
            continue;
        }
        let position = function.position;
        let mut loops = Loops { unfold, monotypes, next_local, position };
        program.functions[index].body = loops.looped();
    }
}

fn file_of(modules: &Modules, name: &str) -> Option<files::FileId> {
    let module = modules.indices().find(|&module| modules.name(module) == name)?;
    Some(modules.file(module))
}

/// The types of `unfoldr :: (state -> Maybe (Tuple value state)) -> state -> Array value`.
struct Unfold {
    unfoldr: MonotypeId,
    step: MonotypeId,
    state: MonotypeId,
    array: MonotypeId,
    produced: MonotypeId,
    maybe: DataType,
    just: usize,
    nothing: usize,
    pair: MonotypeId,
    tuple: DataType,
    value: MonotypeId,
}

impl Unfold {
    fn of<Q>(
        unfoldr: MonotypeId,
        monotypes: &mut Monotypes,
        context: &mut Context<'_, Q>,
    ) -> Option<Unfold>
    where
        Q: checking::ExternalQueries,
    {
        let (step, rest) = monotypes.function_parts(unfoldr)?;
        let (state, array) = monotypes.function_parts(rest)?;
        let Monotype::Array(_) = monotypes.get(array) else { return None };
        let (stepped, produced) = monotypes.function_parts(step)?;
        if stepped != state {
            return None;
        }
        let Monotype::Data(maybe) = monotypes.get(produced).clone() else { return None };
        let constructors = monotypes.constructors(context, &maybe).ok()?;
        let just = constructors.iter().position(|constructor| constructor.name == "Just")?;
        let nothing = constructors.iter().position(|constructor| constructor.name == "Nothing")?;
        let [pair] = constructors[just].fields[..] else { return None };
        let Monotype::Data(tuple) = monotypes.get(pair).clone() else { return None };
        let constructors = monotypes.constructors(context, &tuple).ok()?;
        let [constructor] = &constructors[..] else { return None };
        let [value, next] = constructor.fields[..] else { return None };
        let fits = constructor.name == "Tuple"
            && next == state
            && matches!(monotypes.get(array), Monotype::Array(element) if *element == value);
        fits.then_some(Unfold {
            unfoldr,
            step,
            state,
            array,
            produced,
            maybe,
            just,
            nothing,
            pair,
            tuple,
            value,
        })
    }
}

/// Which types hold a `Data.Map`, themselves or in a field of a record or a product.
struct Maps<'m, 'c, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    monotypes: &'m mut Monotypes,
    context: &'c mut Context<'q, Q>,
    map_file: files::FileId,
}

impl<Q> Maps<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    fn holds_map(&mut self, monotype: MonotypeId, depth: usize) -> bool {
        if depth > DEPTH_LIMIT {
            return false;
        }
        match self.monotypes.get(monotype).clone() {
            Monotype::Record(fields) => {
                fields.iter().any(|field| self.holds_map(field.monotype, depth + 1))
            }
            Monotype::Data(data) => {
                let named_map =
                    self.context.type_name(data.file_id, data.item).is_ok_and(|name| name == "Map");
                if data.file_id == self.map_file && named_map {
                    return true;
                }
                let Ok(constructors) = self.monotypes.constructors(self.context, &data) else {
                    return false;
                };
                let [constructor] = &constructors[..] else { return false };
                constructor.fields.iter().any(|&field| self.holds_map(field, depth + 1))
            }
            _ => false,
        }
    }
}

struct Loops<'m> {
    unfold: Unfold,
    monotypes: &'m mut Monotypes,
    next_local: &'m mut u32,
    position: Option<SourcePosition>,
}

impl Loops<'_> {
    /// `\step seed -> let loop = \state produced -> … in loop seed []`.
    fn looped(&mut self) -> Expression {
        let Unfold { step: step_type, state: state_type, array, .. } = self.unfold;
        let loop_type = self.monotypes.function(array, array);
        let loop_type = self.monotypes.function(state_type, loop_type);
        let looping = self.local("loop", loop_type);
        let step = self.local("step", step_type);
        let seed = self.local("seed", state_type);
        let state = self.local("state", state_type);
        let produced = self.local("produced", array);
        let body = self.stepped(&looping, &step, &state, &produced);
        let lambda =
            ExpressionKind::Lambda { parameters: vec![state, produced], body: Box::new(body) };
        let lambda = self.located(lambda, loop_type);
        let empty = self.located(ExpressionKind::Array(vec![]), array);
        let start = self.apply(looping.expression(), vec![seed.expression(), empty], array);
        let bindings = vec![Binding { local: looping, value: lambda }];
        let started = self.located(ExpressionKind::Let { bindings, body: Box::new(start) }, array);
        let unfoldr =
            ExpressionKind::Lambda { parameters: vec![step, seed], body: Box::new(started) };
        self.located(unfoldr, self.unfold.unfoldr)
    }

    /// `case step state of Just pair -> case pair of Tuple value next -> loop next (snoc produced
    /// value); Nothing -> produced`. The `Tuple` is taken apart by a case of its own, which a
    /// known `Tuple` resolves where a nested pattern would not.
    fn stepped(
        &mut self,
        looping: &Local,
        step: &Local,
        state: &Local,
        produced: &Local,
    ) -> Expression {
        let array = self.unfold.array;
        let value = self.local("value", self.unfold.value);
        let next = self.local("next", self.unfold.state);
        let pair = self.local("pair", self.unfold.pair);
        let snoc = ExpressionKind::Foreign {
            foreign: &Foreign::Snoc,
            arguments: vec![produced.expression(), value.expression()],
        };
        let appended = self.located(snoc, array);
        let onward = self.apply(looping.expression(), vec![next.expression(), appended], array);
        let tuple =
            self.constructor(&self.unfold.tuple, 0, vec![variable(&value), variable(&next)]);
        let tuple = Pattern { monotype: self.unfold.pair, ..tuple };
        let taken = self.case(pair.expression(), vec![self.alternative(tuple, onward)]);
        let just = self.constructor(&self.unfold.maybe, self.unfold.just, vec![variable(&pair)]);
        let nothing = self.constructor(&self.unfold.maybe, self.unfold.nothing, vec![]);
        let stepped = self.apply(step.expression(), vec![state.expression()], self.unfold.produced);
        let alternatives =
            vec![self.alternative(just, taken), self.alternative(nothing, produced.expression())];
        self.case(stepped, alternatives)
    }

    fn constructor(&self, data: &DataType, constructor: usize, arguments: Vec<Pattern>) -> Pattern {
        let kind = PatternKind::Constructor { data: data.clone(), constructor, arguments };
        Pattern { kind, monotype: self.unfold.produced }
    }

    fn alternative(&self, pattern: Pattern, body: Expression) -> Alternative {
        Alternative {
            patterns: vec![pattern],
            body: Guarded::Unconditional(body),
            position: self.position,
        }
    }

    fn case(&self, scrutinee: Expression, alternatives: Vec<Alternative>) -> Expression {
        let case = ExpressionKind::Case { scrutinees: vec![scrutinee], alternatives };
        self.located(case, self.unfold.array)
    }

    fn apply(
        &mut self,
        function: Expression,
        arguments: Vec<Expression>,
        result: MonotypeId,
    ) -> Expression {
        let apply = ExpressionKind::Apply { function: Box::new(function), arguments };
        self.located(apply, result)
    }

    fn local(&mut self, name: &'static str, monotype: MonotypeId) -> Local {
        Local::fresh(self.next_local, SmolStr::new_static(name), monotype)
    }

    fn located(&self, kind: ExpressionKind, monotype: MonotypeId) -> Expression {
        Expression::new(kind, monotype).located(self.position)
    }
}

fn variable(local: &Local) -> Pattern {
    Pattern { kind: PatternKind::Variable(local.clone()), monotype: local.monotype }
}
