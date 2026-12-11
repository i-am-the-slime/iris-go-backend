//! Borrow summaries: what each function does with each place of each of its parameters.
//!
//! A function *borrows* a place of a parameter when it only peeks at it: nothing of it reaches
//! the function's result, a construction, a closure, a cell or a place of a callee that does more
//! than borrow, directly or through the locals patterns bind to it. A caller that holds the only
//! reference to what it passes there still does after the call, so the call is a read of it. A
//! function that consumes a place at most once on every path, peeking only before, uses it
//! linearly; anything else shares it.
//!
//! The summaries are found bottom-up over the call graph's strongly connected components. The
//! members of a component start from the optimistic `Unused` and are analysed again with what
//! the others were found to do until nothing rises, each analysis the linearity framework's
//! ([`uniqueness::usage`]) with [`SummaryShapes`] answering for the calls.
//!
//! The facts are kept by the name of the function they describe, which outlives the program they
//! were found in: `choose_hash_maps` replaces the program by one with variants of its functions,
//! which `callers::specialise` analyses again, and a variant borrows what its function does.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use super::places::{Layout, Place, Step};
use crate::emit::hash_maps::HASHED;
use crate::emit::uniqueness::{self, Scope, Shapes, Usage};
use crate::foreign::{self, Foreign, HandsBack, Operator};
use crate::maps::{HashMapOperation, MapOperation, ObjectOperation};
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{Expression, ExpressionKind, Function, FunctionId, LocalId, Program};
use crate::monotype::{Monotype, MonotypeId, Monotypes};

/// What a function does with a place of a parameter, from least to most.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum Use {
    Unused,
    Borrowed,
    Linear,
    Shared,
}

impl Use {
    fn of(usage: Usage) -> Use {
        match usage {
            Usage::Untouched => Use::Unused,
            Usage::Peeked => Use::Borrowed,
            Usage::Linear => Use::Linear,
            Usage::Shared => Use::Shared,
        }
    }

    pub(crate) fn borrows(self) -> bool {
        self <= Use::Borrowed
    }
}

/// What a function does with one parameter.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Parameter {
    /// It holds no container.
    Untracked,
    /// It holds more than ownership follows, all shared.
    Overflowing,
    Places(Vec<(Place, Use)>),
}

impl Parameter {
    fn new(layout: Layout) -> Parameter {
        match layout {
            Layout::Untracked => Parameter::Untracked,
            Layout::Overflowing => Parameter::Overflowing,
            Layout::Tracked(places) => {
                Parameter::Places(places.into_iter().map(|place| (place, Use::Unused)).collect())
            }
        }
    }

    /// The most the function does with any place inside `place`, or with the place that holds
    /// it.
    fn use_of(&self, place: &Place) -> Use {
        match self {
            Parameter::Untracked => Use::Unused,
            Parameter::Overflowing => Use::Shared,
            Parameter::Places(places) => places
                .iter()
                .filter(|(held, _)| held.within(place) || place.within(held))
                .map(|&(_, used)| used)
                .max()
                .unwrap_or(Use::Unused),
        }
    }
}

/// What one function does with its parameters.
#[derive(Clone, Debug)]
struct Summary {
    parameters: Vec<Parameter>,
    /// The constructors of the result, by parameter, on whose ways the function only peeks at
    /// the parameter.
    answering: Vec<Vec<usize>>,
}

/// Every function's summary, by its name, and by its first parameter for the functions whose
/// names say nothing.
#[derive(Default)]
pub(crate) struct Summaries {
    by_name: FxHashMap<SmolStr, Summary>,
    /// The summaries of the functions that share a name, by the local of their first parameter:
    /// it is no other function's, and a copy of the function keeps it.
    by_first_parameter: FxHashMap<LocalId, Summary>,
    /// Names that more than one function of the analysed program has, which say nothing.
    ambiguous: FxHashSet<SmolStr>,
}

impl Summaries {
    /// The summaries of every function of the program; `operations` are the map operations kept
    /// as calls, which borrow the maps they read.
    pub(crate) fn analyse(
        program: &Program,
        monotypes: &Monotypes,
        operations: &FxHashMap<FunctionId, MapOperation>,
    ) -> Summaries {
        let analysis = Analysis::new(program, monotypes, operations);
        analysis.settle().into_summaries(program)
    }

    /// What `function` of `program` does with the place of its parameter at `position`; shared
    /// for a function the summaries do not know.
    pub(crate) fn parameter_use(
        &self,
        program: &Program,
        function: FunctionId,
        position: usize,
        place: &Place,
    ) -> Use {
        let Some(summary) = self.summary(program, function) else { return Use::Shared };
        summary.parameters.get(position).map_or(Use::Shared, |parameter| parameter.use_of(place))
    }

    /// Whether `function` only peeks at every place of its parameter at `position`.
    pub(crate) fn borrows(&self, program: &Program, function: FunctionId, position: usize) -> bool {
        self.parameter_use(program, function, position, &Place::whole()).borrows()
    }

    /// Whether `function` of `program` consumes its parameter at `position` at most once and
    /// keeps nothing of it but what it hands on there, as a function that writes it does.
    pub(crate) fn uses_linearly(
        &self,
        program: &Program,
        function: FunctionId,
        position: usize,
    ) -> bool {
        self.parameter_use(program, function, position, &Place::whole()) == Use::Linear
    }

    /// Whether `call`, a call of a function of `program` with all its arguments, only peeks at
    /// `argument`, one of them.
    pub(crate) fn borrowed_by(
        &self,
        program: &Program,
        call: &Expression,
        argument: &Expression,
    ) -> bool {
        let ExpressionKind::Apply { function, arguments } = &call.kind else { return false };
        let ExpressionKind::Function(id) = function.kind else { return false };
        let position = arguments.iter().position(|other| std::ptr::eq(other, argument));
        let Some(position) = position else { return false };
        let callee = program.function(id);
        callee.parameters.len() == arguments.len()
            && !callee.parameters.is_empty()
            && self.borrows(program, id, position)
    }

    /// The constructors of the result of `function` of `program` on whose ways it only peeks at
    /// its parameter at `position`; none for a function the summaries do not know.
    pub(crate) fn answering(
        &self,
        program: &Program,
        function: FunctionId,
        position: usize,
    ) -> &[usize] {
        let Some(summary) = self.summary(program, function) else { return &[] };
        summary.answering.get(position).map_or(&[], Vec::as_slice)
    }

    /// The summary of a function, found by its name, or for a variant `callers::specialise` made
    /// of it, by the name of the function it copies. A function whose name the analysed program
    /// gives to another as well is found by its first parameter; a name that a variant and a
    /// function of the analysed program share says nothing.
    fn summary(&self, program: &Program, function: FunctionId) -> Option<&Summary> {
        let function = program.function(function);
        let by_parameter =
            function.parameters.first().and_then(|first| self.by_first_parameter.get(&first.id));
        let summary = by_parameter.or_else(|| self.named(&function.name))?;
        (summary.parameters.len() == function.parameters.len()).then_some(summary)
    }

    fn named(&self, name: &str) -> Option<&Summary> {
        if self.ambiguous.contains(name) {
            return None;
        }
        match name.strip_suffix(HASHED) {
            Some(base) if self.knows(base) && self.knows(name) => None,
            Some(base) if self.knows(base) => self.named(base),
            _ => self.by_name.get(name),
        }
    }

    fn knows(&self, name: &str) -> bool {
        self.by_name.contains_key(name) || self.ambiguous.contains(name)
    }
}

/// The summaries as they rise while they are found, by function.
struct Analysis<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    operations: &'p FxHashMap<FunctionId, MapOperation>,
    parameters: Vec<Vec<Parameter>>,
    /// The constructors of each function's result on whose ways it only peeks at each
    /// parameter, as they narrow while they are found.
    answering: Vec<Vec<Vec<usize>>>,
    /// The bodies seen through the lets that name a field of a local ([`see_through_paths`]),
    /// which are what is analysed.
    seen_through: Vec<Expression>,
}

impl<'p> Analysis<'p> {
    fn new(
        program: &'p Program,
        monotypes: &'p Monotypes,
        operations: &'p FxHashMap<FunctionId, MapOperation>,
    ) -> Analysis<'p> {
        let mut parameters: Vec<Vec<Parameter>> = program
            .functions
            .iter()
            .map(|function| {
                let layouts = function.parameters.iter();
                layouts.map(|parameter| Parameter::new(Layout::of(monotypes, parameter.monotype)))
            })
            .map(Iterator::collect)
            .collect();
        // A map operation kept as a call does what the table says, by name too.
        for (&id, &operation) in operations {
            let arity = program.function(id).parameters.len();
            for (position, parameter) in parameters[id.0 as usize].iter_mut().enumerate() {
                if let Parameter::Places(places) = parameter {
                    let used = map_operation_use(operation, arity, position);
                    places.iter_mut().for_each(|(_, place_use)| *place_use = used);
                }
            }
        }
        let seen_through =
            program.functions.par_iter().map(|function| see_through_paths(&function.body));
        let seen_through = seen_through.collect();
        let answering = program.functions.iter().zip(&parameters).enumerate();
        let answering = answering.map(|(index, (function, parameters))| {
            let constructors = match operations.contains_key(&FunctionId(index as u32)) {
                true => vec![],
                false => result_constructors(monotypes, function.result),
            };
            let answering = parameters.iter().map(|parameter| match parameter {
                Parameter::Places(_) => constructors.clone(),
                Parameter::Untracked | Parameter::Overflowing => vec![],
            });
            answering.collect()
        });
        let answering = answering.collect();
        Analysis { program, monotypes, operations, parameters, answering, seen_through }
    }

    /// Every component's members analysed until their summaries stop rising, callees first. The
    /// components whose callees have all settled settle side by side, each seeing no summary but
    /// its own members' and its callees', as it would one after another.
    fn settle(mut self) -> Analysis<'p> {
        let edges: Vec<Vec<usize>> = self.program.functions.iter().map(callees).collect();
        for level in levels(&edges) {
            let components = level.into_iter().map(|component| {
                let members = component.into_iter().map(|index| FunctionId(index as u32));
                members.filter(|&id| self.is_analysed(id)).collect::<Vec<FunctionId>>()
            });
            let components: Vec<Vec<FunctionId>> =
                components.filter(|members| !members.is_empty()).collect();
            let settled = components.into_par_iter().map(|members| self.settled(members));
            let settled: Vec<Rising> = settled.collect();
            settled.into_iter().for_each(|rising| self.adopt(rising));
        }
        self
    }

    /// One component's members analysed until their summaries stop rising.
    fn settled(&self, members: Vec<FunctionId>) -> Rising {
        let mut rising = Rising::of(self, members);
        loop {
            let mut rose = false;
            for index in 0..rising.members.len() {
                let member = rising.members[index];
                rose |= self.analyse(member, &mut rising);
                rose |= self.narrow(member, &mut rising);
            }
            if !rose {
                return rising;
            }
        }
    }

    /// Takes a settled component's summaries as its members'.
    fn adopt(&mut self, rising: Rising) {
        let Rising { members, parameters, answering, .. } = rising;
        let settled = members.into_iter().zip(parameters).zip(answering);
        for ((member, parameters), answering) in settled {
            self.parameters[member.0 as usize] = parameters;
            self.answering[member.0 as usize] = answering;
        }
    }

    /// A function with a parameter that holds a container, other than a map operation kept as a
    /// call, which the table answers for.
    fn is_analysed(&self, id: FunctionId) -> bool {
        !self.operations.contains_key(&id)
            && self.parameters[id.0 as usize]
                .iter()
                .any(|parameter| matches!(parameter, Parameter::Places(_)))
    }

    /// Analyses the function's body once more, raising what it does with each place; whether
    /// anything rose.
    fn analyse(&self, id: FunctionId, rising: &mut Rising) -> bool {
        let function = self.program.function(id);
        let slot = rising.slots[&id];
        let mut rose = false;
        for (position, parameter) in function.parameters.iter().enumerate() {
            let Parameter::Places(places) = &rising.parameters[slot][position] else {
                continue;
            };
            let body = &self.seen_through[id.0 as usize];
            let found = self.parameter_uses(body, parameter.id, places, rising);
            let Parameter::Places(places) = &mut rising.parameters[slot][position] else {
                unreachable!("invariant violated: a parameter's places went away")
            };
            for ((_, used), found) in places.iter_mut().zip(found) {
                if found > *used {
                    *used = found;
                    rose = true;
                }
            }
        }
        rose
    }

    /// What the body does with each place of a parameter. A place that only records lead to
    /// is followed on its own; the places of a product are followed together, as the parameter
    /// and every local a pattern binds of it.
    fn parameter_uses(
        &self,
        body: &Expression,
        parameter: LocalId,
        places: &[(Place, Use)],
        rising: &Rising,
    ) -> Vec<Use> {
        let scope = Scope::Expression(body);
        let labelled: Option<Vec<Vec<SmolStr>>> =
            places.iter().map(|(place, _)| place.labels()).collect();
        let Some(labelled) = labelled else {
            if let Some(uses) = self.destructured_uses(body, parameter, places, rising) {
                return uses;
            }
            let relatives = pattern_aliases(self.monotypes, body, parameter);
            let mut shapes = self.shapes(parameter, None, rising);
            let used = Use::of(uniqueness::usage(&mut shapes, parameter, None, &relatives, scope));
            return vec![used; places.len()];
        };
        let uses = labelled.into_iter().map(|labels| {
            let mut shapes = self.shapes(parameter, Some(labels.clone()), rising);
            let usage = match labels.is_empty() {
                true => {
                    let relatives = uniqueness::relatives(&mut shapes, parameter, &[], scope);
                    uniqueness::usage(&mut shapes, parameter, None, &relatives, scope)
                }
                false => {
                    let none = FxHashSet::default();
                    uniqueness::usage(&mut shapes, parameter, Some(&labels), &none, scope)
                }
            };
            Use::of(usage)
        });
        uses.collect()
    }

    /// Analyses the function's body once more for the constructors of its result on whose ways
    /// it only peeks at each parameter, dropping the others; whether any was dropped. A
    /// parameter it borrows anyway keeps them all.
    fn narrow(&self, id: FunctionId, rising: &mut Rising) -> bool {
        let function = self.program.function(id);
        let slot = rising.slots[&id];
        let mut narrowed = false;
        for (position, parameter) in function.parameters.iter().enumerate() {
            let constructors = &rising.answering[slot][position];
            if constructors.is_empty() {
                continue;
            }
            let parameter_use = &rising.parameters[slot][position];
            let Parameter::Places(places) = parameter_use else {
                continue;
            };
            if parameter_use.use_of(&Place::whole()).borrows() {
                continue;
            }
            let body = &self.seen_through[id.0 as usize];
            let kept: Vec<usize> = constructors
                .iter()
                .copied()
                .filter(|&constructor| {
                    self.peeks_answering(body, parameter.id, places, constructor, rising)
                })
                .collect();
            if kept.len() < constructors.len() {
                rising.answering[slot][position] = kept;
                narrowed = true;
            }
        }
        narrowed
    }

    /// Whether the body only peeks at every place of a parameter on its ways to a value of the
    /// constructor `constructor`, each place followed as [`Analysis::parameter_uses`] does.
    fn peeks_answering(
        &self,
        body: &Expression,
        parameter: LocalId,
        places: &[(Place, Use)],
        constructor: usize,
        rising: &Rising,
    ) -> bool {
        let labelled: Option<Vec<Vec<SmolStr>>> =
            places.iter().map(|(place, _)| place.labels()).collect();
        let Some(labelled) = labelled else {
            let relatives = pattern_aliases(self.monotypes, body, parameter);
            let mut shapes = self.shapes(parameter, None, rising);
            return uniqueness::only_peeks_answering(
                &mut shapes,
                parameter,
                None,
                &relatives,
                body,
                constructor,
            );
        };
        labelled.into_iter().all(|labels| {
            let mut shapes = self.shapes(parameter, Some(labels.clone()), rising);
            match labels.is_empty() {
                true => {
                    let scope = Scope::Expression(body);
                    let relatives = uniqueness::relatives(&mut shapes, parameter, &[], scope);
                    uniqueness::only_peeks_answering(
                        &mut shapes,
                        parameter,
                        None,
                        &relatives,
                        body,
                        constructor,
                    )
                }
                false => {
                    let none = FxHashSet::default();
                    uniqueness::only_peeks_answering(
                        &mut shapes,
                        parameter,
                        Some(&labels),
                        &none,
                        body,
                        constructor,
                    )
                }
            }
        })
    }

    fn shapes<'s>(
        &'s self,
        target: LocalId,
        followed: Option<Vec<SmolStr>>,
        rising: &'s Rising,
    ) -> SummaryShapes<'s> {
        let known = Known { parameters: &self.parameters, answering: &self.answering, rising };
        SummaryShapes {
            program: self.program,
            monotypes: self.monotypes,
            operations: self.operations,
            known,
            target,
            followed,
        }
    }

    fn into_summaries(self, program: &Program) -> Summaries {
        let mut summaries = Summaries::default();
        let mut named: FxHashMap<SmolStr, usize> = FxHashMap::default();
        for function in &program.functions {
            *named.entry(function.name.clone()).or_default() += 1;
        }
        let functions = program.functions.iter().zip(self.parameters).zip(self.answering);
        for ((function, parameters), answering) in functions {
            let summary = Summary { parameters, answering };
            if named[&function.name] == 1 {
                summaries.by_name.insert(function.name.clone(), summary);
                continue;
            }
            summaries.ambiguous.insert(function.name.clone());
            if let Some(first) = function.parameters.first() {
                summaries.by_first_parameter.insert(first.id, summary);
            }
        }
        summaries
    }
}

/// The constructors of a result of a sum type, by their index: the ways a function may answer
/// that a caller's `case` tells apart.
fn result_constructors(monotypes: &Monotypes, result: MonotypeId) -> Vec<usize> {
    let (Monotype::Data(data) | Monotype::Recursive(data)) = monotypes.get(result) else {
        return vec![];
    };
    match monotypes.known_constructors(data) {
        Some(constructors) if constructors.len() > 1 => (0..constructors.len()).collect(),
        _ => vec![],
    }
}

/// The summaries of one component's members as they rise while it settles.
#[derive(Default)]
struct Rising {
    members: Vec<FunctionId>,
    /// Each member's place among them.
    slots: FxHashMap<FunctionId, usize>,
    parameters: Vec<Vec<Parameter>>,
    answering: Vec<Vec<Vec<usize>>>,
}

impl Rising {
    /// The members' summaries as the analysis starts them.
    fn of(analysis: &Analysis<'_>, members: Vec<FunctionId>) -> Rising {
        let slots = members.iter().enumerate().map(|(slot, &member)| (member, slot)).collect();
        let parameters =
            members.iter().map(|member| analysis.parameters[member.0 as usize].clone());
        let answering = members.iter().map(|member| analysis.answering[member.0 as usize].clone());
        let (parameters, answering) = (parameters.collect(), answering.collect());
        Rising { members, slots, parameters, answering }
    }
}

/// The summaries found so far: those of the component settling as they rise, and the others'.
#[derive(Clone, Copy)]
struct Known<'s> {
    parameters: &'s [Vec<Parameter>],
    answering: &'s [Vec<Vec<usize>>],
    rising: &'s Rising,
}

impl<'s> Known<'s> {
    fn parameters(self, id: FunctionId) -> &'s [Parameter] {
        match self.rising.slots.get(&id) {
            Some(&slot) => &self.rising.parameters[slot],
            None => &self.parameters[id.0 as usize],
        }
    }

    fn answering(self, id: FunctionId) -> &'s [Vec<usize>] {
        match self.rising.slots.get(&id) {
            Some(&slot) => &self.rising.answering[slot],
            None => &self.answering[id.0 as usize],
        }
    }
}

/// The call graph's strongly connected components by level, a component's callees all in
/// earlier levels than its own.
fn levels(edges: &[Vec<usize>]) -> Vec<Vec<Vec<usize>>> {
    let components = crate::graph::strongly_connected(edges);
    let mut component_of = vec![0; edges.len()];
    for (component, members) in components.iter().enumerate() {
        members.iter().for_each(|&member| component_of[member] = component);
    }
    // Each component comes after every component it calls.
    let mut level_of = vec![0; components.len()];
    let mut levels: Vec<Vec<Vec<usize>>> = vec![];
    for (component, members) in components.into_iter().enumerate() {
        let called = members.iter().flat_map(|&member| &edges[member]);
        let called = called.map(|&callee| component_of[callee]).filter(|&other| other != component);
        let level = called.map(|other| level_of[other] + 1).max().unwrap_or(0);
        level_of[component] = level;
        if levels.len() <= level {
            levels.resize_with(level + 1, Vec::new);
        }
        levels[level].push(members);
    }
    levels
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

/// The locals that patterns bind of the parameter, or of such a local, where they hold
/// containers: the parameter's places as they are taken apart.
fn pattern_aliases(
    monotypes: &Monotypes,
    body: &Expression,
    parameter: LocalId,
) -> FxHashSet<LocalId> {
    let mut family = FxHashSet::from_iter([parameter]);
    loop {
        let known = family.len();
        visit(body, &mut |expression| {
            let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind else {
                return;
            };
            for (position, scrutinee) in scrutinees.iter().enumerate() {
                if !is_family(&family, scrutinee) {
                    continue;
                }
                for alternative in alternatives {
                    alternative.patterns[position].for_each_local(&mut |local| {
                        if Layout::of(monotypes, local.monotype).is_tracked() {
                            family.insert(local.id);
                        }
                    });
                }
            }
            for alternative in alternatives {
                let crate::monomorphic::Guarded::Guards(branches) = &alternative.body else {
                    continue;
                };
                for guard in branches.iter().flat_map(|branch| &branch.guards) {
                    let crate::monomorphic::Guard::Pattern { pattern, value } = guard else {
                        continue;
                    };
                    if is_family(&family, value) {
                        pattern.for_each_local(&mut |local| {
                            if Layout::of(monotypes, local.monotype).is_tracked() {
                                family.insert(local.id);
                            }
                        });
                    }
                }
            }
        });
        if family.len() == known {
            family.remove(&parameter);
            return family;
        }
    }
}

fn is_family(family: &FxHashSet<LocalId>, expression: &Expression) -> bool {
    match &expression.kind {
        ExpressionKind::Local(id) => family.contains(id),
        ExpressionKind::Access { record, .. } | ExpressionKind::Coerce(record) => {
            is_family(family, record)
        }
        _ => false,
    }
}

/// The linearity framework's view of calls, with what each callee does with the places it is
/// passed. A container is the followed value, or the field of it that `followed` leads to.
pub(crate) struct SummaryShapes<'s> {
    program: &'s Program,
    monotypes: &'s Monotypes,
    operations: &'s FxHashMap<FunctionId, MapOperation>,
    /// What each function does with its parameters so far, and the constructors of its result
    /// on whose ways it only peeks at each.
    known: Known<'s>,
    /// The local followed, and the labels of its field followed instead of all of it.
    target: LocalId,
    followed: Option<Vec<SmolStr>>,
}

impl SummaryShapes<'_> {
    /// What a call does with an argument that is the followed value, a field of it or a local
    /// that shares its cells.
    fn passing(&self, call: &Expression, argument: &Expression) -> Use {
        let (arguments, callee) = match &call.kind {
            ExpressionKind::Apply { function, arguments } => (arguments, Some(function)),
            ExpressionKind::Foreign { arguments, .. } => (arguments, None),
            _ => return Use::Shared,
        };
        let position = arguments.iter().position(|other| std::ptr::eq(other, argument));
        let Some(position) = position else { return Use::Shared };
        match (&call.kind, callee) {
            (ExpressionKind::Foreign { foreign, .. }, _) => {
                foreign_use(foreign, arguments, position)
            }
            (_, Some(function)) => match function.kind {
                ExpressionKind::Function(id) => {
                    self.function_use(id, arguments, position, &self.passed_place(argument))
                }
                _ => Use::Shared,
            },
            _ => Use::Shared,
        }
    }

    /// What a call of a program function does with the place of its argument at `position`.
    fn function_use(
        &self,
        id: FunctionId,
        arguments: &[Expression],
        position: usize,
        place: &Place,
    ) -> Use {
        if let Some(&operation) = self.operations.get(&id) {
            return map_operation_use(operation, arguments.len(), position);
        }
        let callee = self.program.function(id);
        // A constant is shared by whoever reads it, and a call of the wrong arity, or one whose
        // result runs later, keeps what it is passed.
        if callee.parameters.is_empty()
            || callee.parameters.len() != arguments.len()
            || self.is_suspended(callee.result)
        {
            return Use::Shared;
        }
        let parameters = self.known.parameters(id);
        parameters.get(position).map_or(Use::Shared, |parameter| parameter.use_of(place))
    }

    /// Whether values of the type run later: an effect or a function.
    fn is_suspended(&self, monotype: MonotypeId) -> bool {
        matches!(
            self.monotypes.get(monotype),
            Monotype::Effect(_) | Monotype::Function(..) | Monotype::Lazy(_)
        )
    }

    /// The place inside the argument that holds the followed one: the rest of the followed
    /// path past the fields the argument reads, or the whole argument for anything else.
    fn passed_place(&self, argument: &Expression) -> Place {
        let Some(followed) = &self.followed else { return Place::whole() };
        let mut read = 0;
        let mut inner = argument;
        loop {
            match &inner.kind {
                ExpressionKind::Access { record, .. } => {
                    read += 1;
                    inner = record;
                }
                ExpressionKind::Coerce(coerced) => inner = coerced,
                _ => break,
            }
        }
        match matches!(inner.kind, ExpressionKind::Local(id) if id == self.target)
            && read <= followed.len()
        {
            true => Place(followed[read..].iter().cloned().map(Step::Field).collect()),
            false => Place::whole(),
        }
    }
}

impl Shapes for SummaryShapes<'_> {
    fn inspects(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.passing(call, argument).borrows()
    }

    fn is_spine(&mut self, cell: MonotypeId, field: MonotypeId) -> bool {
        cell == field || same_data(self.monotypes, cell, field)
    }

    /// Go evaluates every argument before the call hands any of them on.
    fn passes_locals_last(&self) -> bool {
        true
    }

    /// A callee that never touches the place it is passed cannot see it changed.
    fn ignores(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.passing(call, argument) == Use::Unused
    }

    fn runs_now(&mut self, call: &Expression, callback: &Expression) -> bool {
        if !matches!(callback.kind, ExpressionKind::Lambda { .. }) {
            return false;
        }
        match &call.kind {
            ExpressionKind::Foreign { foreign: Foreign::Call { boundary, .. }, .. } => {
                boundary.iteration.is_some()
            }
            ExpressionKind::Foreign { foreign: Foreign::HashMap(operation), arguments } => {
                runs_callback(*operation)
                    && arguments.first().is_some_and(|first| std::ptr::eq(first, callback))
            }
            _ => false,
        }
    }

    fn holds_cells(&mut self, monotype: MonotypeId) -> bool {
        Layout::of(self.monotypes, monotype).is_tracked()
    }

    fn only_reads(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.passing(call, argument).borrows()
    }

    fn shares(&mut self, call: &Expression, argument: &Expression) -> bool {
        self.passing(call, argument) == Use::Shared
    }

    fn relatives_may_be_inspected(&self) -> bool {
        true
    }

    fn coercion_keeps_places(&mut self, coercion: &Expression) -> Option<bool> {
        let ExpressionKind::Coerce(inner) = &coercion.kind else { return Some(false) };
        let layout = |monotype| Layout::of(self.monotypes, monotype);
        Some(layout(coercion.monotype) == layout(inner.monotype))
    }

    fn borrows_answering(
        &mut self,
        call: &Expression,
        argument: &Expression,
        constructor: usize,
    ) -> bool {
        let Some((id, position)) = self.full_call(call, argument) else { return false };
        let answering = self.known.answering(id);
        answering.get(position).is_some_and(|kept| kept.contains(&constructor))
    }
}

impl SummaryShapes<'_> {
    /// The program function a call of all its parameters calls, other than a map operation or
    /// one whose result runs later, and the position of `argument` among them.
    fn full_call(&self, call: &Expression, argument: &Expression) -> Option<(FunctionId, usize)> {
        let ExpressionKind::Apply { function, arguments } = &call.kind else { return None };
        let ExpressionKind::Function(id) = function.kind else { return None };
        let callee = self.program.function(id);
        if self.operations.contains_key(&id)
            || callee.parameters.len() != arguments.len()
            || self.is_suspended(callee.result)
        {
            return None;
        }
        let position = arguments.iter().position(|other| std::ptr::eq(other, argument))?;
        Some((id, position))
    }
}

fn same_data(monotypes: &Monotypes, left: MonotypeId, right: MonotypeId) -> bool {
    let data = |monotype| match monotypes.get(monotype) {
        Monotype::Data(data) | Monotype::Recursive(data) => Some(data),
        _ => None,
    };
    data(left).is_some_and(|left| data(right) == Some(left))
}

/// What a map operation kept as a call does with its argument at `position`: one that reads
/// borrows its map and its key; a write consumes the map and keeps the key and the value.
fn map_operation_use(operation: MapOperation, arguments: usize, position: usize) -> Use {
    if arguments != operation.arity() {
        return Use::Shared;
    }
    let map = operation.map_position();
    match operation {
        _ if operation.other_position() == Some(position) => Use::Borrowed,
        MapOperation::Difference => Use::Linear,
        // A fold hands its seed to the step, and on to its result.
        MapOperation::FoldLeft
        | MapOperation::FoldRight
        | MapOperation::FoldLeftWithKey
        | MapOperation::FoldRightWithKey
        | MapOperation::SetFoldLeft
        | MapOperation::SetFoldRight
            if position == 1 =>
        {
            Use::Linear
        }
        _ if operation.reads() => Use::Borrowed,
        _ if map == Some(position) => Use::Linear,
        _ => Use::Shared,
    }
}

/// What a foreign does with its argument at `position`: one that reads it and answers a
/// scalar, a position or an element borrows it; a write consumes the container it writes, and
/// a foreign that answers its argument hands it on. Anything else may keep it.
fn foreign_use(foreign: &Foreign, arguments: &[Expression], position: usize) -> Use {
    match foreign {
        Foreign::Operator(Operator::StringAppend) => match position {
            0 => Use::Linear,
            _ => Use::Borrowed,
        },
        Foreign::Operator(_) | Foreign::MaybeIndex => Use::Borrowed,
        Foreign::Identity | Foreign::UnsafeCoerce => Use::Linear,
        // A fold hands its seed to the step, and on to its result; an unfold its state.
        Foreign::Call { boundary, .. }
            if matches!(
                boundary.iteration,
                Some(foreign::Iteration::FoldLeft | foreign::Iteration::FoldRight)
            ) && position == 1 =>
        {
            Use::Linear
        }
        Foreign::Unfoldr if position == 5 => Use::Linear,
        // A cell hands what it is given on to its reads, which share it unless nothing but a
        // loop's state goes through the cell ([`super::owned`]).
        Foreign::ReferenceNew if position == 0 => Use::Linear,
        Foreign::ReferenceWrite | Foreign::ReferenceWriteThrough if position == 0 => Use::Linear,
        Foreign::Snoc if position == 0 => Use::Linear,
        // A Go map keeps the value it stores.
        Foreign::HashMap(HashMapOperation::Insert | HashMapOperation::Singleton)
            if position == 1 =>
        {
            Use::Linear
        }
        Foreign::ArrayUpdated | Foreign::ArrayInserted if position == 2 => Use::Linear,
        Foreign::ArrayDeleted if position == 1 => Use::Linear,
        Foreign::PopStack | Foreign::TurnRound => Use::Linear,
        Foreign::Project { hands_back: Some(HandsBack::Argument(handed)), .. }
            if *handed == position =>
        {
            Use::Linear
        }
        _ if borrows_every_argument(foreign) => Use::Borrowed,
        _ if foreign.calls(foreign::ARRAY_APPEND) && position == 0 => Use::Linear,
        _ if foreign::hash_map_write_position(foreign) == Some(position) => Use::Linear,
        _ if foreign.calls(foreign::OBJECT_INSERT) && position == 2 => Use::Linear,
        _ if foreign.calls(foreign::OBJECT_DELETE) && position == 1 => Use::Linear,
        _ => match ObjectOperation::of(foreign, arguments) {
            Some(operation) if operation.reads() && operation.map_position() == Some(position) => {
                Use::Borrowed
            }
            _ => Use::Shared,
        },
    }
}

/// A foreign that reads the containers it is passed and keeps none of them: a length, an
/// element, a lookup, or a search of an array, which reads its elements to answer with one of
/// them, a position or a Boolean: `findLastIndex (_ < x) xs` before an insertion.
pub(crate) fn borrows_every_argument(foreign: &Foreign) -> bool {
    let searches = match foreign {
        Foreign::Call { boundary, .. } => matches!(
            boundary.iteration,
            Some(
                foreign::Iteration::FindIndex
                    | foreign::Iteration::FindLastIndex
                    | foreign::Iteration::Find
                    | foreign::Iteration::Any
                    | foreign::Iteration::All
            )
        ),
        _ => false,
    };
    searches
        || matches!(foreign, Foreign::Operator(Operator::ArrayLength | Operator::ArrayIndex))
        || matches!(foreign, Foreign::MaybeIndex)
        || foreign.calls(foreign::OBJECT_LOOKUP)
        || foreign.calls(foreign::OBJECT_SIZE)
        || foreign.calls(foreign::OBJECT_INDEX)
        || foreign::borrows_hash_map(foreign)
}

/// What every function of one program does with its parameters, with the view of calls they
/// were found with: phase A for the analysis that follows values from caller to callee.
pub(crate) struct Uses<'p> {
    analysis: Analysis<'p>,
}

impl<'p> Uses<'p> {
    pub(crate) fn analyse(
        program: &'p Program,
        monotypes: &'p Monotypes,
        operations: &'p FxHashMap<FunctionId, MapOperation>,
    ) -> Uses<'p> {
        let analysis = Analysis::new(program, monotypes, operations);
        Uses { analysis: analysis.settle() }
    }

    /// What `function` does with the place of its parameter at `position`.
    pub(crate) fn parameter_use(
        &self,
        function: FunctionId,
        position: usize,
        place: &Place,
    ) -> Use {
        let parameters = &self.analysis.parameters[function.0 as usize];
        parameters.get(position).map_or(Use::Shared, |parameter| parameter.use_of(place))
    }

    /// How `scope` uses the place of a local bound in it: a place only records lead to is
    /// followed on its own, any other as the local whole.
    pub(crate) fn local_use(&self, local: LocalId, place: &Place, scope: &Expression) -> Use {
        self.use_in(local, place, scope, false)
    }

    /// How `scope`, an effect performed once, uses the place of a local bound in it: its binds
    /// run one after another, so a use in one and a use in a later one are used in that order.
    pub(crate) fn performed_use(&self, local: LocalId, place: &Place, scope: &Expression) -> Use {
        self.use_in(local, place, scope, true)
    }

    fn use_in(&self, local: LocalId, place: &Place, scope: &Expression, performed: bool) -> Use {
        let seen = see_through_paths(scope);
        let scope = &seen;
        let scope_of = match performed {
            true => Scope::Run(scope),
            false => Scope::Expression(scope),
        };
        let settled = Rising::default();
        let Some(labels) = place.labels() else {
            let relatives = pattern_aliases(self.analysis.monotypes, scope, local);
            let mut shapes = self.analysis.shapes(local, None, &settled);
            return Use::of(uniqueness::usage(&mut shapes, local, None, &relatives, scope_of));
        };
        let mut shapes = self.analysis.shapes(local, Some(labels.clone()), &settled);
        let usage = match labels.is_empty() {
            true => {
                let relatives = uniqueness::relatives(&mut shapes, local, &[], scope_of);
                uniqueness::usage(&mut shapes, local, None, &relatives, scope_of)
            }
            false => {
                let none = FxHashSet::default();
                uniqueness::usage(&mut shapes, local, Some(&labels), &none, scope_of)
            }
        };
        Use::of(usage)
    }
}

/// The expression with every let that names a field of a local, or a local, `elements =
/// machine.locals`, dropped and its uses reading the field itself: a read of the name is a read
/// of the field where the name is read, not where it is bound, so a peek through the name
/// before the record is passed on is a peek.
fn see_through_paths(expression: &Expression) -> Expression {
    let mut seen = expression.clone();
    substitute_paths(&mut seen, &mut FxHashMap::default());
    seen
}

fn substitute_paths(expression: &mut Expression, paths: &mut FxHashMap<LocalId, Expression>) {
    match &mut expression.kind {
        ExpressionKind::Local(id) => {
            if let Some(path) = paths.get(id) {
                *expression = path.clone();
            }
        }
        ExpressionKind::Let { bindings, body } => {
            let mut kept = vec![];
            for mut binding in std::mem::take(bindings) {
                substitute_paths(&mut binding.value, paths);
                match is_path(&binding.value) {
                    true => {
                        paths.insert(binding.local.id, binding.value);
                    }
                    false => kept.push(binding),
                }
            }
            substitute_paths(body, paths);
            match kept.is_empty() {
                true => {
                    let placeholder = Expression::new(ExpressionKind::Unit, body.monotype);
                    *expression = std::mem::replace(body.as_mut(), placeholder);
                }
                false => *bindings = kept,
            }
        }
        _ => crate::monomorphic::traversal::for_each_child_mut(expression, &mut |child| {
            substitute_paths(child, paths)
        }),
    }
}

fn is_path(expression: &Expression) -> bool {
    match &expression.kind {
        ExpressionKind::Local(_) => true,
        ExpressionKind::Access { record, .. } => is_path(record),
        _ => false,
    }
}

impl Analysis<'_> {
    /// What the body does with each place of a product parameter that it only takes apart, in
    /// one `case` whose alternatives bind its places: each place is used as the locals bound to
    /// it are, which no two alternatives both run. None when the parameter is used otherwise.
    fn destructured_uses(
        &self,
        body: &Expression,
        parameter: LocalId,
        places: &[(Place, Use)],
        rising: &Rising,
    ) -> Option<Vec<Use>> {
        let mut cases = vec![];
        let mut mentions = 0;
        destructurings(body, parameter, &mut cases, &mut mentions);
        let [(case, position)] = cases.as_slice() else { return None };
        if mentions != 1 {
            return None;
        }
        let ExpressionKind::Case { alternatives, .. } = &case.kind else { return None };
        let mut bound: Vec<(LocalId, Vec<Step>)> = vec![];
        for alternative in alternatives {
            if !product_aliases(
                self.monotypes,
                &alternative.patterns[*position],
                &mut vec![],
                &mut bound,
            ) {
                return None;
            }
        }
        let uses = places.iter().map(|(place, _)| {
            let mut used = Use::Unused;
            for (alias, steps) in &bound {
                if !place.0.starts_with(steps) {
                    continue;
                }
                let rest = Place(place.0[steps.len()..].to_vec());
                let Some(labels) = rest.labels() else { return Use::Shared };
                let mut shapes = self.shapes(*alias, Some(labels.clone()), rising);
                let scope = Scope::Expression(case);
                let usage = match labels.is_empty() {
                    true => {
                        let relatives = uniqueness::relatives(&mut shapes, *alias, &[], scope);
                        uniqueness::usage(&mut shapes, *alias, None, &relatives, scope)
                    }
                    false => {
                        let none = FxHashSet::default();
                        uniqueness::usage(&mut shapes, *alias, Some(&labels), &none, scope)
                    }
                };
                used = used.max(Use::of(usage));
            }
            used
        });
        Some(uses.collect())
    }
}

/// The locals a pattern binds of a product's places, with the steps to each; false for a
/// pattern that tests more than the product's own constructor.
fn product_aliases(
    monotypes: &Monotypes,
    pattern: &crate::monomorphic::Pattern,
    steps: &mut Vec<Step>,
    bound: &mut Vec<(LocalId, Vec<Step>)>,
) -> bool {
    use crate::monomorphic::PatternKind;
    match &pattern.kind {
        PatternKind::Wildcard => true,
        PatternKind::Variable(local) => {
            bound.push((local.id, steps.clone()));
            true
        }
        PatternKind::Record(fields) => fields.iter().all(|(label, field)| {
            steps.push(Step::Field(label.clone()));
            let taken = product_aliases(monotypes, field, steps, bound);
            steps.pop();
            taken
        }),
        PatternKind::Constructor { data, constructor, arguments } => {
            if monotypes.known_constructors(data).is_none_or(|all| all.len() != 1) {
                return false;
            }
            arguments.iter().enumerate().all(|(field, argument)| {
                steps.push(Step::Constructor { constructor: *constructor, field });
                let taken = product_aliases(monotypes, argument, steps, bound);
                steps.pop();
                taken
            })
        }
        _ => false,
    }
}

/// The `case`s that take the parameter apart, with its position among their scrutinees, and how
/// often the body mentions it.
fn destructurings<'e>(
    expression: &'e Expression,
    parameter: LocalId,
    cases: &mut Vec<(&'e Expression, usize)>,
    mentions: &mut usize,
) {
    match &expression.kind {
        ExpressionKind::Local(id) if *id == parameter => *mentions += 1,
        ExpressionKind::Case { scrutinees, .. } => {
            for (position, scrutinee) in scrutinees.iter().enumerate() {
                if matches!(scrutinee.kind, ExpressionKind::Local(id) if id == parameter) {
                    cases.push((expression, position));
                }
            }
        }
        _ => {}
    }
    crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
        destructurings(child, parameter, cases, mentions)
    });
}

fn runs_callback(operation: HashMapOperation) -> bool {
    matches!(
        operation,
        HashMapOperation::Filtered
            | HashMapOperation::Mapped
            | HashMapOperation::Retained
            | HashMapOperation::Overwritten
            | HashMapOperation::FoldedLeft { .. }
            | HashMapOperation::FoldedRight { .. }
            | HashMapOperation::FoldedAnyOrder
            | HashMapOperation::Searched { .. }
    )
}
