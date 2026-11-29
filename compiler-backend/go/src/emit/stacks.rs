//! Arrays the program only uses as stacks, kept newest last.
//!
//! `Array.cons x stack` copies the whole stack to put one element in front of it, and a program
//! that pushes with `cons` and pops with `uncons` copies its stack at every push. Such an array
//! is kept the other way round: its newest element last, where Go's `append` puts it. A push
//! appends, which an owned stack does in place ([`crate::ownership`]), a pop drops the last
//! element and keeps the capacity, so that the push after it writes into the slot it freed, and
//! a read at index `i` reads at `length - 1 - i`:
//!
//! ```go
//! stack = append(stack[:len(stack)-1], stack[len(stack)-2]+stack[len(stack)-1])
//! ```
//!
//! An array value goes through the program as a *web*: the locals, parameters and results it is
//! bound to, the record and constructor fields that hold it, the branches that choose between
//! versions of it and the folds that carry it ([`Slot`]). A web is kept newest last when it is
//! pushed to, and everything else it meets is one of
//!
//! - a push, a pop, a read at an index, its length;
//! - an array literal, written the other way round;
//! - a walk of the whole array, a fold, a `map`, a `show` or an append, which gets it turned
//!   round first, at no more than the walk costs already.
//!
//! Anything else, a value the program cannot follow, such as a lambda's parameter or a field of
//! a record that a foreign is passed, keeps its web in order.
//!
//! The array a fold carries is a web of its own, met by its seed and its result each once: a fold
//! that only prepends, `foldl (flip Array.cons) [] xs`, appends in place and turns the array
//! round once where it ends, however the array it answers is used.

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use crate::foreign::{self, Comparison, Foreign, Iteration, Operator};
use crate::monomorphic::traversal::for_each_child_mut;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, FunctionId, Guard, Guarded, Literal, Local,
    LocalId, Pattern, PatternKind, Program, RecordUpdate,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};

/// Keeps every array the program only uses as a stack newest last.
pub(super) fn keep_stacks_newest_last(program: &mut Program, monotypes: &Monotypes) {
    let webs = Webs::find(program, monotypes);
    if webs.actions.is_empty() {
        return;
    }
    let mut next_local = super::reuse::first_unused_local(program);
    for (index, function) in program.functions.iter_mut().enumerate() {
        let function_id = FunctionId(index as u32);
        let mut rewrite =
            Rewrite { webs: &webs, monotypes, function: function_id, next_local: &mut next_local };
        rewrite.expression(&mut function.body);
    }
}

/// A place an array value is held at: every value held there belongs to one web.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Slot {
    Local(FunctionId, LocalId),
    Result(FunctionId),
    /// The field of every record of a type.
    Field(MonotypeId, SmolStr),
    /// The field of a constructor of every value of a data type.
    Constructor(DataType, usize, usize),
}

/// What an expression does to the web of the array it is about, the operand's or its own.
#[derive(Clone, Copy, Debug)]
enum Action {
    /// `[x, …] <> stack`.
    Push,
    /// The tail of a stack known not to be empty.
    Pop,
    /// A read at an index: the position of the array among the arguments, and of the index.
    Index { array: usize, index: usize },
    /// An array literal.
    Literal,
    /// A value that enters or leaves the web, turned round where it does.
    TurnRound,
}

/// The webs of the program's array values, and which are kept newest last.
struct Webs {
    /// The expressions acting on a web kept newest last, each with its actions in order.
    actions: FxHashMap<*const Expression, Vec<Action>>,
    /// The locals bound to an array kept newest last.
    stacked: FxHashSet<(FunctionId, LocalId)>,
}

impl Webs {
    fn find(program: &Program, monotypes: &Monotypes) -> Webs {
        let mut finder = Finder::new(program, monotypes);
        finder.walk_program();
        finder.into_webs()
    }
}

struct Finder<'p> {
    program: &'p Program,
    monotypes: &'p Monotypes,
    parents: Vec<usize>,
    /// Whether the web of a root meets something it cannot be turned round for.
    poisoned: Vec<bool>,
    pushes: Vec<usize>,
    slots: FxHashMap<Slot, usize>,
    actions: Vec<(*const Expression, Action, usize)>,
    /// Where a value goes from one web to another, turned round where one is kept newest last
    /// and the other is not: into and out of a fold.
    edges: Vec<(*const Expression, usize, usize)>,
    /// The functions referred to other than by a call with all their arguments.
    escaping: FxHashSet<FunctionId>,
    /// The types whose values the program cannot follow everywhere.
    poisoned_types: FxHashSet<MonotypeId>,
}

impl<'p> Finder<'p> {
    fn new(program: &'p Program, monotypes: &'p Monotypes) -> Finder<'p> {
        Finder {
            program,
            monotypes,
            parents: vec![],
            poisoned: vec![],
            pushes: vec![],
            slots: FxHashMap::default(),
            actions: vec![],
            edges: vec![],
            escaping: FxHashSet::default(),
            poisoned_types: FxHashSet::default(),
        }
    }

    fn walk_program(&mut self) {
        self.escaping.insert(self.program.entry);
        for (index, function) in self.program.functions.iter().enumerate() {
            let id = FunctionId(index as u32);
            if let Some(body) = self.flow(id, &function.body) {
                let result = self.slot(Slot::Result(id));
                self.union(body, result);
            }
        }
        // What callers the program does not see pass and get is not followed.
        for id in self.escaping.clone() {
            let function = self.program.function(id);
            for parameter in &function.parameters {
                self.unfollowed_local(id, parameter);
            }
            self.unfollowed_type(function.result);
            if self.is_array(function.result) {
                let result = self.slot(Slot::Result(id));
                self.poison(result);
            }
        }
        for monotype in self.poisoned_types.clone() {
            self.poison_fields_of(monotype);
        }
    }

    fn into_webs(mut self) -> Webs {
        let mut actions: FxHashMap<*const Expression, Vec<Action>> = FxHashMap::default();
        for (expression, action, node) in std::mem::take(&mut self.actions) {
            if self.is_stacked(node) {
                actions.entry(expression).or_default().push(action);
            }
        }
        for (expression, left, right) in std::mem::take(&mut self.edges) {
            if self.is_stacked(left) != self.is_stacked(right) {
                actions.entry(expression).or_default().push(Action::TurnRound);
            }
        }
        let mut stacked = FxHashSet::default();
        for (slot, node) in self.slots.clone() {
            if let Slot::Local(function, local) = slot
                && self.is_stacked(node)
            {
                stacked.insert((function, local));
            }
        }
        Webs { actions, stacked }
    }

    fn is_stacked(&mut self, node: usize) -> bool {
        let root = self.find(node);
        !self.poisoned[root] && self.pushes[root] > 0
    }

    // The webs, as sets of nodes.

    fn node(&mut self) -> usize {
        let node = self.parents.len();
        self.parents.push(node);
        self.poisoned.push(false);
        self.pushes.push(0);
        node
    }

    fn slot(&mut self, slot: Slot) -> usize {
        if let Some(&node) = self.slots.get(&slot) {
            return node;
        }
        let node = self.node();
        self.slots.insert(slot, node);
        node
    }

    fn find(&mut self, node: usize) -> usize {
        let parent = self.parents[node];
        if parent == node {
            return node;
        }
        let root = self.find(parent);
        self.parents[node] = root;
        root
    }

    fn union(&mut self, left: usize, right: usize) {
        let (left, right) = (self.find(left), self.find(right));
        if left == right {
            return;
        }
        self.parents[right] = left;
        self.poisoned[left] |= self.poisoned[right];
        self.pushes[left] += self.pushes[right];
    }

    fn poison(&mut self, node: usize) {
        let root = self.find(node);
        self.poisoned[root] = true;
    }

    fn act(&mut self, expression: &Expression, action: Action, node: usize) {
        if let Action::Push = action {
            let root = self.find(node);
            self.pushes[root] += 1;
        }
        self.actions.push((std::ptr::from_ref(expression), action, node));
    }

    // Types.

    fn is_array(&self, monotype: MonotypeId) -> bool {
        matches!(self.monotypes.get(monotype), Monotype::Array(_))
    }

    /// A value the program does not follow: an array's web, or every field of a record or data
    /// type, which it may hold arrays in.
    fn unfollowed(&mut self, node: Option<usize>, monotype: MonotypeId) {
        if let Some(node) = node {
            self.poison(node);
        }
        self.unfollowed_type(monotype);
    }

    fn unfollowed_type(&mut self, monotype: MonotypeId) {
        if !self.is_array(monotype) {
            self.poisoned_types.insert(monotype);
        }
    }

    fn unfollowed_local(&mut self, function: FunctionId, local: &Local) {
        if self.is_array(local.monotype) {
            let node = self.slot(Slot::Local(function, local.id));
            self.poison(node);
        }
        self.unfollowed_type(local.monotype);
    }

    /// Poisons every slot a value of the type holds arrays at, through its records, products and
    /// arrays.
    fn poison_fields_of(&mut self, monotype: MonotypeId) {
        let mut pending = vec![monotype];
        let mut seen = FxHashSet::default();
        while let Some(monotype) = pending.pop() {
            if !seen.insert(monotype) {
                continue;
            }
            match self.monotypes.get(monotype) {
                Monotype::Array(element) => pending.push(*element),
                Monotype::Record(fields) => {
                    for field in fields.iter() {
                        if self.is_array(field.monotype) {
                            let node = self.slot(Slot::Field(monotype, field.label.clone()));
                            self.poison(node);
                        }
                        pending.push(field.monotype);
                    }
                }
                Monotype::Data(data) | Monotype::Recursive(data) => {
                    let Some(constructors) = self.monotypes.known_constructors(data) else {
                        continue;
                    };
                    for (index, constructor) in constructors.iter().enumerate() {
                        for (field, &field_type) in constructor.fields.iter().enumerate() {
                            if self.is_array(field_type) {
                                let slot = Slot::Constructor(data.clone(), index, field);
                                let node = self.slot(slot);
                                self.poison(node);
                            }
                            pending.push(field_type);
                        }
                    }
                }
                _ => {}
            }
        }
    }

    fn record_field(&self, record: MonotypeId, label: &str) -> Option<MonotypeId> {
        let Monotype::Record(fields) = self.monotypes.get(record) else { return None };
        fields.iter().find(|field| field.label == label).map(|field| field.monotype)
    }

    // Flows.

    /// Follows an expression's values, and answers the node of its own value if it is an array.
    fn flow(&mut self, function: FunctionId, expression: &'p Expression) -> Option<usize> {
        let array = self.is_array(expression.monotype);
        match &expression.kind {
            ExpressionKind::Local(local) => array.then(|| self.slot(Slot::Local(function, *local))),
            ExpressionKind::Access { record, label } => {
                self.flow(function, record);
                array.then(|| self.slot(Slot::Field(record.monotype, label.clone())))
            }
            ExpressionKind::Record(fields) => {
                for (label, value) in fields {
                    if let Some(node) = self.flow(function, value) {
                        let field = self.slot(Slot::Field(expression.monotype, label.clone()));
                        self.union(node, field);
                    }
                }
                None
            }
            ExpressionKind::Update { record, updates } => {
                self.flow(function, record);
                if record.monotype != expression.monotype {
                    self.unfollowed_type(record.monotype);
                    self.unfollowed_type(expression.monotype);
                }
                self.updates(function, expression.monotype, updates);
                None
            }
            ExpressionKind::Construct { data, constructor, arguments } => {
                for (field, argument) in arguments.iter().enumerate() {
                    if let Some(node) = self.flow(function, argument) {
                        let slot = Slot::Constructor(data.clone(), *constructor, field);
                        let slot = self.slot(slot);
                        self.union(node, slot);
                    }
                }
                None
            }
            ExpressionKind::Array(elements) => {
                for element in elements {
                    let node = self.flow(function, element);
                    self.turned_round_or_unfollowed(element, node);
                }
                let node = self.node();
                self.act(expression, Action::Literal, node);
                Some(node)
            }
            ExpressionKind::Let { bindings, body } => {
                for binding in bindings {
                    if let Some(node) = self.flow(function, &binding.value) {
                        let local = self.slot(Slot::Local(function, binding.local.id));
                        self.union(node, local);
                    }
                }
                self.flow(function, body)
            }
            ExpressionKind::If { condition, then, otherwise } => {
                self.flow(function, condition);
                let then = self.flow(function, then);
                let otherwise = self.flow(function, otherwise);
                self.joined(then, otherwise)
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                self.case(function, scrutinees, alternatives)
            }
            ExpressionKind::Apply { function: head, arguments } => {
                self.application(function, expression, head, arguments)
            }
            ExpressionKind::Function(id) => {
                self.escaping.insert(*id);
                self.unfollowed_here(expression)
            }
            ExpressionKind::Foreign { foreign, arguments } => {
                self.foreign(function, expression, foreign, arguments)
            }
            ExpressionKind::Lambda { parameters, body } => {
                for parameter in parameters {
                    self.unfollowed_local(function, parameter);
                }
                let node = self.flow(function, body);
                self.unfollowed(node, body.monotype);
                None
            }
            ExpressionKind::Coerce(inner) => {
                let node = self.flow(function, inner);
                if inner.monotype == expression.monotype {
                    return node;
                }
                self.unfollowed(node, inner.monotype);
                self.unfollowed_here(expression)
            }
            ExpressionKind::EffectPure(value) => {
                let node = self.flow(function, value);
                self.unfollowed(node, value.monotype);
                None
            }
            ExpressionKind::EffectBind { action, local, body } => {
                self.flow(function, action);
                self.unfollowed_local(function, local);
                self.flow(function, body);
                None
            }
            ExpressionKind::EffectEach { array, element, body, .. } => {
                let node = self.flow(function, array);
                self.turned_round_or_unfollowed(array, node);
                self.unfollowed_local(function, element);
                self.flow(function, body);
                None
            }
            ExpressionKind::Literal(_) | ExpressionKind::Unit | ExpressionKind::Fail(_) => {
                array.then(|| self.node())
            }
            ExpressionKind::Closure { .. }
            | ExpressionKind::Reuse { .. }
            | ExpressionKind::UniqueEdge { .. }
            | ExpressionKind::UniqueEdges { .. } => {
                crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
                    let node = self.flow(function, child);
                    self.unfollowed(node, child.monotype);
                });
                self.unfollowed_here(expression)
            }
        }
    }

    /// A value of the expression's type that comes from where the program does not follow it.
    fn unfollowed_here(&mut self, expression: &Expression) -> Option<usize> {
        self.unfollowed_type(expression.monotype);
        let array = self.is_array(expression.monotype);
        array.then(|| {
            let node = self.node();
            self.poison(node);
            node
        })
    }

    /// A value handed to a walk of the whole array, which takes it in order.
    fn turned_round_or_unfollowed(&mut self, value: &Expression, node: Option<usize>) {
        match node {
            Some(node) => self.act(value, Action::TurnRound, node),
            None => self.unfollowed_type(value.monotype),
        }
    }

    fn joined(&mut self, left: Option<usize>, right: Option<usize>) -> Option<usize> {
        match (left, right) {
            (Some(left), Some(right)) => {
                self.union(left, right);
                Some(left)
            }
            (left, right) => left.or(right),
        }
    }

    fn updates(&mut self, function: FunctionId, record: MonotypeId, updates: &'p [RecordUpdate]) {
        for update in updates {
            match update {
                RecordUpdate::Leaf { label, value } => {
                    if let Some(node) = self.flow(function, value) {
                        let field = self.slot(Slot::Field(record, label.clone()));
                        self.union(node, field);
                    }
                }
                RecordUpdate::Branch { label, updates } => match self.record_field(record, label) {
                    Some(inner) => self.updates(function, inner, updates),
                    None => self.unfollowed_type(record),
                },
            }
        }
    }

    fn case(
        &mut self,
        function: FunctionId,
        scrutinees: &'p [Expression],
        alternatives: &'p [Alternative],
    ) -> Option<usize> {
        let scrutinised: Vec<Option<usize>> =
            scrutinees.iter().map(|scrutinee| self.flow(function, scrutinee)).collect();
        let mut result = None;
        for alternative in alternatives {
            for (pattern, &node) in alternative.patterns.iter().zip(&scrutinised) {
                self.pattern(function, pattern, node);
            }
            let bodies: Vec<&'p Expression> = match &alternative.body {
                Guarded::Unconditional(body) => vec![body],
                Guarded::Guards(branches) => {
                    for guard in branches.iter().flat_map(|branch| &branch.guards) {
                        match guard {
                            Guard::Boolean(condition) => {
                                self.flow(function, condition);
                            }
                            Guard::Pattern { pattern, value } => {
                                let node = self.flow(function, value);
                                self.pattern(function, pattern, node);
                            }
                        }
                    }
                    branches.iter().map(|branch| &branch.body).collect()
                }
            };
            for body in bodies {
                let node = self.flow(function, body);
                result = self.joined(result, node);
            }
        }
        result
    }

    /// Binds a pattern's locals to the slots of the value it matches, whose node is `node` if it
    /// is an array.
    fn pattern(&mut self, function: FunctionId, pattern: &Pattern, node: Option<usize>) {
        match &pattern.kind {
            PatternKind::Variable(local) => self.bound(function, local, node),
            PatternKind::Named { local, pattern: inner } => {
                self.bound(function, local, node);
                self.pattern(function, inner, node);
            }
            PatternKind::Wildcard | PatternKind::Literal(_) => {}
            PatternKind::Array(elements) => {
                if let Some(node) = node {
                    self.poison(node);
                }
                for element in elements {
                    let inner = self.is_array(element.monotype).then(|| {
                        let inner = self.node();
                        self.poison(inner);
                        inner
                    });
                    self.pattern(function, element, inner);
                }
            }
            PatternKind::Record(fields) => {
                for (label, field) in fields {
                    let slot = Slot::Field(pattern.monotype, label.clone());
                    let inner = self.is_array(field.monotype).then(|| self.slot(slot));
                    self.pattern(function, field, inner);
                }
            }
            PatternKind::Constructor { data, constructor, arguments } => {
                for (field, argument) in arguments.iter().enumerate() {
                    let slot = Slot::Constructor(data.clone(), *constructor, field);
                    let inner = self.is_array(argument.monotype).then(|| self.slot(slot));
                    self.pattern(function, argument, inner);
                }
            }
            PatternKind::Closure { captures, .. } => {
                for capture in captures {
                    self.unfollowed_type(capture.monotype);
                    let inner = self.is_array(capture.monotype).then(|| {
                        let inner = self.node();
                        self.poison(inner);
                        inner
                    });
                    self.pattern(function, capture, inner);
                }
            }
        }
    }

    fn bound(&mut self, function: FunctionId, local: &Local, node: Option<usize>) {
        if let Some(node) = node {
            let slot = self.slot(Slot::Local(function, local.id));
            self.union(node, slot);
        }
    }

    fn application(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        head: &'p Expression,
        arguments: &'p [Expression],
    ) -> Option<usize> {
        let ExpressionKind::Function(callee) = head.kind else {
            self.flow(function, head);
            for argument in arguments {
                let node = self.flow(function, argument);
                self.unfollowed(node, argument.monotype);
            }
            return self.unfollowed_here(expression);
        };
        let parameters = &self.program.function(callee).parameters;
        if parameters.len() != arguments.len() {
            self.escaping.insert(callee);
            for argument in arguments {
                let node = self.flow(function, argument);
                self.unfollowed(node, argument.monotype);
            }
            return self.unfollowed_here(expression);
        }
        for (parameter, argument) in parameters.iter().zip(arguments) {
            if let Some(node) = self.flow(function, argument) {
                let slot = self.slot(Slot::Local(callee, parameter.id));
                self.union(node, slot);
            }
        }
        self.is_array(expression.monotype).then(|| self.slot(Slot::Result(callee)))
    }

    fn foreign(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        foreign: &Foreign,
        arguments: &'p [Expression],
    ) -> Option<usize> {
        if let Some(node) = self.stack_operation(function, expression, foreign, arguments) {
            return node;
        }
        if let Some(node) = self.fold(function, expression, foreign, arguments) {
            return node;
        }
        let walks = walks_whole_arrays(foreign);
        for argument in arguments {
            let node = self.flow(function, argument);
            match walks {
                true => self.turned_round_or_unfollowed(argument, node),
                false => self.unfollowed(node, argument.monotype),
            }
        }
        // An array a walk makes stays in order: turning it round to push onto it costs a walk
        // more, for a stack that is not built by its pushes.
        self.unfollowed_here(expression)
    }

    /// A push, a pop, a read or a length of an array: none when the foreign is none of them.
    fn stack_operation(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        foreign: &Foreign,
        arguments: &'p [Expression],
    ) -> Option<Option<usize>> {
        let (operand, action) = match (foreign, arguments) {
            (_, [prefix, _]) if pushed(foreign, prefix).is_some() => (1, Some(Action::Push)),
            (_, [_]) if foreign.calls(foreign::ARRAY_TAIL) => (0, Some(Action::Pop)),
            (Foreign::Operator(Operator::ArrayLength), [_]) => (0, None),
            (Foreign::Operator(Operator::ArrayIndex), [_, _]) => {
                (0, Some(Action::Index { array: 0, index: 1 }))
            }
            (Foreign::MaybeIndex, [_, _, _, _]) => (2, Some(Action::Index { array: 2, index: 3 })),
            _ => return None,
        };
        let mut operand_node = None;
        for (position, argument) in arguments.iter().enumerate() {
            let node = self.flow(function, argument);
            match position == operand {
                true => operand_node = node,
                false => self.unfollowed(node, argument.monotype),
            }
        }
        let node = operand_node?;
        if let Some(action) = action {
            self.act(expression, action, node);
        }
        let hands_on = matches!(action, Some(Action::Push | Action::Pop));
        match hands_on {
            true => Some(Some(node)),
            false => Some(self.unfollowed_here(expression)),
        }
    }

    /// A fold, whose seed, step and result carry one value: none when the foreign is no fold.
    fn fold(
        &mut self,
        function: FunctionId,
        expression: &'p Expression,
        foreign: &Foreign,
        arguments: &'p [Expression],
    ) -> Option<Option<usize>> {
        let Foreign::Call { boundary, .. } = foreign else { return None };
        let accumulator = match boundary.iteration? {
            Iteration::FoldLeft => 0,
            Iteration::FoldRight => 1,
            _ => return None,
        };
        let [step, seed, folded] = arguments else { return None };
        let element = 1 - accumulator;
        let folded_node = self.flow(function, folded);
        self.turned_round_or_unfollowed(folded, folded_node);
        // The array a fold carries is a web of its own, its seed and its result turned round
        // where they meet it, once each: a fold that only prepends is kept newest last however
        // the array it answers is used.
        let seeded = self.flow(function, seed);
        let carried = self.is_array(expression.monotype).then(|| self.node());
        if let (Some(seeded), Some(carried)) = (seeded, carried) {
            match seed.kind {
                ExpressionKind::Array(_) => self.union(seeded, carried),
                _ => self.edges.push((std::ptr::from_ref(seed), seeded, carried)),
            }
        }
        match &step.kind {
            ExpressionKind::Lambda { .. } => match lambda_parameters(step) {
                Some((parameters, body)) => {
                    if let Some(carried) = carried {
                        let local = self.slot(Slot::Local(function, parameters[accumulator].id));
                        self.union(carried, local);
                    }
                    self.unfollowed_local(function, parameters[element]);
                    let answered = self.flow(function, body);
                    self.joined(carried, answered);
                }
                None => {
                    let node = self.flow(function, step);
                    self.unfollowed(node, step.monotype);
                    self.unfollowed(carried, seed.monotype);
                }
            },
            ExpressionKind::Function(callee)
                if self.program.function(*callee).parameters.len() == 2 =>
            {
                self.stepped_by(*callee, &[], accumulator, carried);
            }
            ExpressionKind::Apply { function: head, arguments: leading }
                if matches!(head.kind, ExpressionKind::Function(callee)
                    if self.program.function(callee).parameters.len() == leading.len() + 2) =>
            {
                let ExpressionKind::Function(callee) = head.kind else { unreachable!() };
                let parameters = &self.program.function(callee).parameters;
                for (parameter, argument) in parameters.iter().zip(leading) {
                    if let Some(node) = self.flow(function, argument) {
                        let slot = self.slot(Slot::Local(callee, parameter.id));
                        self.union(node, slot);
                    }
                }
                self.stepped_by(callee, leading, accumulator, carried);
            }
            _ => {
                let node = self.flow(function, step);
                self.unfollowed(node, step.monotype);
                self.unfollowed(carried, seed.monotype);
            }
        }
        let Some(carried) = carried else { return Some(None) };
        let answered = self.node();
        self.edges.push((std::ptr::from_ref(expression), carried, answered));
        Some(Some(answered))
    }

    /// A function as a fold's step, after its first arguments `leading`.
    fn stepped_by(
        &mut self,
        callee: FunctionId,
        leading: &[Expression],
        accumulator: usize,
        carried: Option<usize>,
    ) {
        let parameters = &self.program.function(callee).parameters;
        let element = &parameters[leading.len() + 1 - accumulator];
        self.unfollowed_local(callee, element);
        if let Some(carried) = carried {
            let local = self.slot(Slot::Local(callee, parameters[leading.len() + accumulator].id));
            let result = self.slot(Slot::Result(callee));
            self.union(carried, local);
            self.union(carried, result);
        }
    }
}

/// The elements `[x, …] <> stack` puts in front of the stack.
fn pushed<'e>(foreign: &Foreign, prefix: &'e Expression) -> Option<&'e [Expression]> {
    if !foreign.calls(foreign::ARRAY_APPEND) {
        return None;
    }
    let ExpressionKind::Array(elements) = &prefix.kind else { return None };
    (!elements.is_empty()).then_some(elements.as_slice())
}

/// A foreign that walks every element of the arrays it takes: turning one round first costs no
/// more.
fn walks_whole_arrays(foreign: &Foreign) -> bool {
    let Foreign::Call { function, boundary, .. } = foreign else { return false };
    let walks = matches!(
        boundary.iteration,
        Some(Iteration::FoldLeft | Iteration::FoldRight | Iteration::Map | Iteration::Filter)
    );
    walks
        || foreign.calls(foreign::ARRAY_APPEND)
        || foreign.calls(foreign::ARRAY_REVERSE)
        || matches!(function.name, "ShowArray" | "Eq" | "CompareArray")
}

/// The parameters of a fold's step, a lambda of two or lambdas of one each, and its body.
fn lambda_parameters(step: &Expression) -> Option<([&Local; 2], &Expression)> {
    let ExpressionKind::Lambda { parameters, body } = &step.kind else { return None };
    match parameters.as_slice() {
        [first, second] => Some(([first, second], body)),
        [first] => {
            let ExpressionKind::Lambda { parameters, body } = &body.kind else { return None };
            let [second] = parameters.as_slice() else { return None };
            Some(([first, second], body))
        }
        _ => None,
    }
}

/// Rewrites the actions on the webs kept newest last, children first, so that each expression
/// is still where the webs found it when its turn comes.
struct Rewrite<'w> {
    webs: &'w Webs,
    monotypes: &'w Monotypes,
    function: FunctionId,
    next_local: &'w mut u32,
}

impl Rewrite<'_> {
    fn expression(&mut self, expression: &mut Expression) {
        for_each_child_mut(expression, &mut |child| self.expression(child));
        let key = std::ptr::from_ref::<Expression>(expression);
        if let Some(actions) = self.webs.actions.get(&key) {
            for action in actions.clone() {
                self.act(expression, action);
            }
        }
        self.read_newest_once(expression);
        self.pop_where_used(expression);
    }

    /// `let rest = pop stack in if length rest == 0 then … else …` with the pop in the second
    /// branch, and the test reading the stack it pops: the first branch, which does not see the
    /// popped stack, may then still hand on the stack whole.
    fn pop_where_used(&mut self, expression: &mut Expression) {
        let ExpressionKind::Let { bindings, body } = &mut expression.kind else { return };
        let [binding] = bindings.as_slice() else { return };
        let ExpressionKind::Foreign { foreign: Foreign::PopStack, arguments } = &binding.value.kind
        else {
            return;
        };
        let [stack] = arguments.as_slice() else { return };
        if !matches!(stack.kind, ExpressionKind::Local(_)) {
            return;
        }
        let ExpressionKind::If { condition, then, .. } = &body.kind else { return };
        let Some(length) = self.tested_for_emptiness(condition) else { return };
        let ExpressionKind::Foreign { arguments: measured, .. } = &length.kind else { return };
        let popped = binding.local.id;
        if !matches!(measured[0].kind, ExpressionKind::Local(id) if id == popped)
            || mentions(then, popped)
        {
            return;
        }
        let stack = stack.clone();
        let placeholder = Expression::new(ExpressionKind::Unit, expression.monotype);
        let ExpressionKind::Let { mut bindings, body } =
            std::mem::replace(&mut expression.kind, ExpressionKind::Unit)
        else {
            unreachable!()
        };
        let mut body = *body;
        let ExpressionKind::If { condition, otherwise, .. } = &mut body.kind else {
            unreachable!()
        };
        let ExpressionKind::Foreign { arguments, .. } = &mut condition.kind else { unreachable!() };
        let ExpressionKind::Foreign { arguments: measured, .. } = &mut arguments[0].kind else {
            unreachable!()
        };
        measured[0] = stack;
        arguments[1] = literal(1, arguments[1].monotype);
        let branch = std::mem::replace(&mut **otherwise, placeholder);
        let monotype = branch.monotype;
        let position = branch.position;
        let bound =
            ExpressionKind::Let { bindings: vec![bindings.remove(0)], body: Box::new(branch) };
        **otherwise = Expression::new(bound, monotype).replacing(position);
        expression.kind = body.kind;
    }

    fn act(&mut self, expression: &mut Expression, action: Action) {
        match action {
            Action::Push => self.push(expression),
            Action::Pop => {
                let ExpressionKind::Foreign { foreign, .. } = &mut expression.kind else {
                    unreachable!("invariant violated: a pop is a foreign")
                };
                *foreign = &Foreign::PopStack;
            }
            Action::Index { array, index } => {
                let position = expression.position;
                let monotype = expression.monotype;
                let ExpressionKind::Foreign { foreign, arguments } =
                    std::mem::replace(&mut expression.kind, ExpressionKind::Unit)
                else {
                    unreachable!("invariant violated: a read is a foreign")
                };
                *expression = self.read_from_the_end(foreign, arguments, array, index, monotype);
                expression.position = position;
            }
            Action::Literal => {
                let ExpressionKind::Array(elements) = &mut expression.kind else {
                    unreachable!("invariant violated: a literal is an array")
                };
                elements.reverse();
            }
            Action::TurnRound => {
                let position = expression.position;
                let monotype = expression.monotype;
                let inner =
                    std::mem::replace(expression, Expression::new(ExpressionKind::Unit, monotype));
                let arguments = vec![inner];
                let turned = ExpressionKind::Foreign { foreign: &Foreign::TurnRound, arguments };
                *expression = Expression::new(turned, monotype).replacing(position);
            }
        }
    }

    /// `[x, y] <> stack` as `stack <> [y, x]`.
    fn push(&mut self, expression: &mut Expression) {
        let ExpressionKind::Foreign { arguments, .. } = &mut expression.kind else {
            unreachable!("invariant violated: a push is an append")
        };
        let ExpressionKind::Array(elements) = &mut arguments[0].kind else {
            unreachable!("invariant violated: a push appends a literal")
        };
        elements.reverse();
        arguments.swap(0, 1);
    }

    /// The read of `foreign` at index `i` of the array as one at `length - 1 - i`, the array
    /// bound to a local first where it is not one.
    fn read_from_the_end(
        &mut self,
        foreign: &'static Foreign,
        mut arguments: Vec<Expression>,
        array: usize,
        index: usize,
        monotype: MonotypeId,
    ) -> Expression {
        let operand = std::mem::replace(
            &mut arguments[array],
            Expression::new(ExpressionKind::Unit, monotype),
        );
        let (local, binding) = match operand.kind {
            ExpressionKind::Local(_) => (operand, None),
            _ => {
                let local =
                    Local::fresh(self.next_local, SmolStr::new_static("stack"), operand.monotype);
                (local.expression(), Some(Binding { local, value: operand }))
            }
        };
        let integer = arguments[index].monotype;
        let length = ExpressionKind::Foreign {
            foreign: &Foreign::Operator(Operator::ArrayLength),
            arguments: vec![local.clone()],
        };
        let length = Expression::new(length, integer);
        let from_the_end = match arguments[index].kind {
            ExpressionKind::Literal(Literal::Int(at)) => subtract(length, literal(at + 1, integer)),
            _ => {
                let at = std::mem::replace(&mut arguments[index], literal(0, integer));
                subtract(subtract(length, literal(1, integer)), at)
            }
        };
        arguments[array] = local;
        arguments[index] = from_the_end;
        let read = Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype);
        match binding {
            Some(binding) => {
                let body = Box::new(read);
                Expression::new(ExpressionKind::Let { bindings: vec![binding], body }, monotype)
            }
            None => read,
        }
    }

    /// In `if length stack == 0 then … else …`, the reads of the newest element of a stack in
    /// the second branch as one read at its top, before anything pops it: a pop then hands the
    /// stack on with nothing left to read, so that a push after it may write in place.
    fn read_newest_once(&mut self, expression: &mut Expression) {
        let ExpressionKind::If { condition, otherwise, .. } = &mut expression.kind else { return };
        let Some(length) = self.tested_for_emptiness(condition) else { return };
        let ExpressionKind::Foreign { arguments: measured, .. } = &length.kind else { return };
        let Monotype::Array(element) = *self.monotypes.get(measured[0].monotype) else { return };
        let newest = newest_of(length, element);
        let mut reads = 0;
        let local = Local::fresh(self.next_local, SmolStr::new_static("newest"), newest.monotype);
        replace_equal(otherwise, &newest, &local.expression(), &mut reads);
        if reads == 0 {
            return;
        }
        let body = std::mem::replace(
            &mut **otherwise,
            Expression::new(ExpressionKind::Unit, newest.monotype),
        );
        let monotype = body.monotype;
        let position = body.position;
        let bindings = vec![Binding { local, value: newest }];
        let bound = ExpressionKind::Let { bindings, body: Box::new(body) };
        **otherwise = Expression::new(bound, monotype).replacing(position);
    }

    /// The length of a local stack that `length stack == 0` tests.
    fn tested_for_emptiness<'e>(&self, condition: &'e Expression) -> Option<&'e Expression> {
        let ExpressionKind::Foreign {
            foreign: Foreign::Operator(Operator::Compare(Comparison::Equal)),
            arguments,
        } = &condition.kind
        else {
            return None;
        };
        let [length, zero] = arguments.as_slice() else { return None };
        let ExpressionKind::Literal(Literal::Int(0)) = zero.kind else { return None };
        let ExpressionKind::Foreign {
            foreign: Foreign::Operator(Operator::ArrayLength),
            arguments,
        } = &length.kind
        else {
            return None;
        };
        let [measured] = arguments.as_slice() else { return None };
        let ExpressionKind::Local(stack) = measured.kind else { return None };
        self.webs.stacked.contains(&(self.function, stack)).then_some(length)
    }
}

/// `stack[length stack - 1]`, as a read at index 0 is rewritten, of the stack that the length
/// measures.
fn newest_of(length: &Expression, element: MonotypeId) -> Expression {
    let ExpressionKind::Foreign { arguments: measured, .. } = &length.kind else {
        unreachable!("invariant violated: a length is a foreign")
    };
    let top = subtract(length.clone(), literal(1, length.monotype));
    let arguments = vec![measured[0].clone(), top];
    let read =
        ExpressionKind::Foreign { foreign: &Foreign::Operator(Operator::ArrayIndex), arguments };
    Expression::new(read, element)
}

fn replace_equal(
    expression: &mut Expression,
    wanted: &Expression,
    by: &Expression,
    count: &mut usize,
) {
    if expression == wanted {
        *expression = by.clone().replacing(expression.position);
        *count += 1;
        return;
    }
    for_each_child_mut(expression, &mut |child| replace_equal(child, wanted, by, count));
}

fn literal(value: i64, integer: MonotypeId) -> Expression {
    Expression::new(ExpressionKind::Literal(Literal::Int(value)), integer)
}

fn subtract(left: Expression, right: Expression) -> Expression {
    let monotype = left.monotype;
    let arguments = vec![left, right];
    Expression::new(
        ExpressionKind::Foreign { foreign: &Foreign::Operator(Operator::IntSubtract), arguments },
        monotype,
    )
}

fn mentions(expression: &Expression, local: LocalId) -> bool {
    let mut found = false;
    crate::monomorphic::traversal::visit(expression, &mut |node| {
        found |= matches!(node.kind, ExpressionKind::Local(id) if id == local);
    });
    found
}

#[cfg(test)]
mod tests;
