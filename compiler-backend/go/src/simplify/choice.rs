//! Case of case. A case whose scrutinee chooses between constructors or
//! literals, through ifs, lets and other cases, is distributed into the
//! choice: each chosen value meets its own copy of the case, which it
//! resolves. The value is then never built, and its tag never tested.

use crate::syntax::GoPackage;
use rustc_hash::FxHashMap;

use super::coverage::{alternatives_size, planned_outcomes};
use super::{INLINE_SIZE, Simplifier, substitute};
use crate::foreign::{
    ARRAY_DELETE_AT, ARRAY_INSERT_AT, Comparison, Foreign, GoFunction, MUTABLE_PEEK_UNSAFE,
    MUTABLE_WITHIN, Operator,
};
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, FunctionId, Guarded, Literal, Local, LocalId,
    Pattern, PatternKind,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};
use crate::purity::{is_trivial, is_within_size, mentions_any};

/// How many more nodes distributing may copy than the case has: alternatives
/// that several chosen values select are copied once for each.
const DUPLICATION: usize = INLINE_SIZE;

/// Alternatives larger than this that several chosen values select become
/// join points rather than copies, when they bind a variable to pass.
const JOIN_SIZE: usize = 10;

/// How many more nodes distributing may copy of the calls of recursive functions that several
/// chosen values reach.
const LOOP_DUPLICATION: usize = 4 * INLINE_SIZE;

impl Simplifier<'_> {
    /// The case distributed into its scrutinee's choice, unless the choice is
    /// not between values the alternatives resolve, or would copy too much;
    /// the scrutinee is taken only when distributed.
    pub(super) fn distribute_columns(
        &mut self,
        scrutinees: &mut [Expression],
        alternatives: &[Alternative],
        monotype: MonotypeId,
    ) -> Option<Expression> {
        if let [scrutinee] = scrutinees {
            return self.distribute(scrutinee, alternatives, monotype, Column::alone());
        }
        if scrutinees.len() > MULTIPLE_COLUMNS {
            return None;
        }
        for column in 0..scrutinees.len() {
            if !is_choice(&scrutinees[column]) {
                continue;
            }
            let mut bindings = vec![];
            let mut others = Vec::with_capacity(scrutinees.len());
            for (position, other) in scrutinees.iter().enumerate() {
                if position == column || is_within_size(other, COPIED_COLUMN) {
                    others.push(other.clone());
                    continue;
                }
                let template =
                    Local { id: LocalId(0), name: "scrutinee".into(), monotype: other.monotype };
                let local = self.fresh(&template);
                others.push(local.expression());
                bindings.push(Binding { local, value: other.clone() });
            }
            let column = Column { position: column, scrutinees: &others };
            let mut chosen = scrutinees[column.position].clone();
            if let Some(distributed) = self.distribute(&mut chosen, alternatives, monotype, column)
            {
                return Some(self.let_bindings(bindings, distributed));
            }
        }
        None
    }

    fn distribute(
        &mut self,
        scrutinee: &mut Expression,
        alternatives: &[Alternative],
        monotype: MonotypeId,
        column: Column<'_>,
    ) -> Option<Expression> {
        let (scrutinee, placements) = match &scrutinee.kind {
            ExpressionKind::Foreign { foreign: Foreign::MaybeIndex, arguments } => {
                let choice = self.index_choice(arguments.clone(), scrutinee.monotype)?;
                let placements =
                    plan(&choice, alternatives, column.position, self.monotypes, &|id| {
                        self.functions.recursive(id)
                    })?;
                (choice, placements)
            }
            ExpressionKind::Foreign { foreign: Foreign::UpdateAt, arguments } => {
                let choice = self.update_choice(arguments.clone(), scrutinee.monotype)?;
                let placements =
                    plan(&choice, alternatives, column.position, self.monotypes, &|id| {
                        self.functions.recursive(id)
                    })?;
                (choice, placements)
            }
            ExpressionKind::Foreign { foreign, arguments } if is_positioned_write(foreign) => {
                let choice =
                    self.positioned_write_choice(foreign, arguments.clone(), scrutinee.monotype)?;
                let placements =
                    plan(&choice, alternatives, column.position, self.monotypes, &|id| {
                        self.functions.recursive(id)
                    })?;
                (choice, placements)
            }
            ExpressionKind::If { .. }
            | ExpressionKind::Let { .. }
            | ExpressionKind::Case { .. } => {
                if let Some(placements) =
                    plan(scrutinee, alternatives, column.position, self.monotypes, &|id| {
                        self.functions.recursive(id)
                    })
                {
                    if self.joins_closures(&placements, monotype) {
                        return None;
                    }
                    let unit = Expression::new(ExpressionKind::Unit, scrutinee.monotype);
                    (std::mem::replace(scrutinee, unit), placements)
                } else {
                    let exposed = self
                        .constructions_exposed(scrutinee)
                        .or_else(|| self.foreign_choices_exposed(scrutinee))?;
                    let placements =
                        plan(&exposed, alternatives, column.position, self.monotypes, &|id| {
                            self.functions.recursive(id)
                        })?;
                    (exposed, placements)
                }
            }
            _ => return None,
        };
        if self.joins_closures(&placements, monotype) {
            return None;
        }
        if let Some(bound) = self.bind_only_field(&scrutinee, alternatives, &placements) {
            return Some(bound);
        }
        let (joins, alternatives) = self.join_points(alternatives, &placements, monotype);
        let distributed = self.map_choices(scrutinee, monotype, &mut |simplifier, chosen| {
            // Each copy of the case is written where the choice it continues is.
            let position = chosen.position;
            let case = ExpressionKind::Case {
                scrutinees: column.with(chosen),
                alternatives: alternatives.to_vec(),
            };
            let mut case = Expression::new(case, monotype);
            simplifier.rename(&mut case, &mut FxHashMap::default());
            simplifier.expression(case).replacing(position)
        });
        Some(self.let_bindings(joins, distributed))
    }

    /// The choice with each constructor its lets bind written where the local is used, its fields
    /// bound to locals instead, `let problem = Left (f n) in if c then problem else Right n` as
    /// `let field = f n in if c then Left field else Right n`: the constructors are then what the
    /// choice chooses between. `None` when the choice binds no constructor.
    fn constructions_exposed(&mut self, choice: &Expression) -> Option<Expression> {
        let ExpressionKind::Let { bindings, body } = &choice.kind else { return None };
        if bindings.iter().any(|binding| mentions_any(&binding.value, bindings)) {
            return None;
        }
        let mut kept = vec![];
        let mut constructions: Vec<(LocalId, Expression)> = vec![];
        for binding in bindings {
            let mut value = binding.value.clone();
            for (local, construction) in &constructions {
                value = substitute(value, *local, construction, self.monotypes);
            }
            let ExpressionKind::Construct { data, constructor, arguments } = value.kind else {
                kept.push(Binding { local: binding.local.clone(), value });
                continue;
            };
            let mut fields = Vec::with_capacity(arguments.len());
            for argument in arguments {
                if is_trivial(&argument) {
                    fields.push(argument);
                    continue;
                }
                let monotype = argument.monotype;
                let template = Local { id: LocalId(0), name: "field".into(), monotype };
                let field = self.fresh(&template);
                fields.push(field.expression());
                kept.push(Binding { local: field, value: argument });
            }
            let kind = ExpressionKind::Construct { data, constructor, arguments: fields };
            constructions.push((binding.local.id, Expression::new(kind, value.monotype)));
        }
        if constructions.is_empty() {
            return None;
        }
        let mut body = (**body).clone();
        for (local, construction) in &constructions {
            body = substitute(body, *local, construction, self.monotypes);
        }
        let kind = ExpressionKind::Let { bindings: kept, body: Box::new(body) };
        Some(Expression::new(kind, choice.monotype))
    }

    fn foreign_choices_exposed(&mut self, choice: &Expression) -> Option<Expression> {
        let mut exposed = false;
        let monotype = choice.monotype;
        let choice = self.map_choices(choice.clone(), monotype, &mut |simplifier, chosen| {
            let foreign_choice = match &chosen.kind {
                ExpressionKind::Foreign { foreign: Foreign::MaybeIndex, arguments } => {
                    simplifier.index_choice(arguments.clone(), chosen.monotype)
                }
                ExpressionKind::Foreign { foreign: Foreign::UpdateAt, arguments } => {
                    simplifier.update_choice(arguments.clone(), chosen.monotype)
                }
                ExpressionKind::Foreign { foreign, arguments } if is_positioned_write(foreign) => {
                    simplifier.positioned_write_choice(foreign, arguments.clone(), chosen.monotype)
                }
                _ => None,
            };
            match foreign_choice {
                Some(foreign_choice) => {
                    exposed = true;
                    foreign_choice
                }
                None => chosen,
            }
        });
        exposed.then_some(choice)
    }

    fn bind_only_field(
        &mut self,
        choice: &Expression,
        alternatives: &[Alternative],
        placements: &[Placement],
    ) -> Option<Expression> {
        let ([alternative], [Placement::Joined]) = (alternatives, placements) else { return None };
        let [pattern] = &alternative.patterns[..] else { return None };
        let Guarded::Unconditional(body) = &alternative.body else { return None };
        let PatternKind::Constructor { arguments, .. } = &pattern.kind else { return None };
        let [Pattern { kind: PatternKind::Variable(field), .. }] = &arguments[..] else {
            return None;
        };
        let monotype = field.monotype;
        let mut only_construction = |_: &mut Simplifier<'_>, chosen: Expression| match chosen.kind {
            ExpressionKind::Construct { mut arguments, .. } if arguments.len() == 1 => {
                arguments.remove(0)
            }
            _ => Expression::new(ExpressionKind::Fail("not a construction".into()), monotype),
        };
        let only_constructions = self.map_choices(choice.clone(), monotype, &mut only_construction);
        let mut all_constructions = true;
        visit(&only_constructions, &mut |node| {
            if matches!(node.kind, ExpressionKind::Fail(_)) {
                all_constructions = false;
            }
        });
        if !all_constructions {
            return None;
        }
        let binding = Binding { local: field.clone(), value: only_constructions };
        Some(self.let_bindings(vec![binding], body.clone()))
    }

    /// Whether a join point would return a closure: a case whose alternatives build a function,
    /// such as the `Builder` a record decoder composes field by field, keeps its scrutinee
    /// whole, since a join point would build the closure on each call and hide it from the
    /// application that follows.
    fn joins_closures(&self, placements: &[Placement], monotype: MonotypeId) -> bool {
        placements.iter().any(|placement| matches!(placement, Placement::Joined))
            && self.builds_functions(monotype, 2)
    }

    /// Each joined alternative's body as a local function of the alternative's
    /// variables, which the alternative calls instead: once lifted, a join
    /// point that several chosen values reach is one Go function.
    fn join_points(
        &mut self,
        alternatives: &[Alternative],
        placements: &[Placement],
        monotype: MonotypeId,
    ) -> (Vec<Binding>, Vec<Alternative>) {
        let mut joins = vec![];
        let mut joined = Vec::with_capacity(alternatives.len());
        for (alternative, placement) in alternatives.iter().zip(placements) {
            let (Placement::Joined, Guarded::Unconditional(body)) = (placement, &alternative.body)
            else {
                joined.push(alternative.clone());
                continue;
            };
            let parameters = binders(&alternative.patterns);
            let mut function = monotype;
            for parameter in parameters.iter().rev() {
                function = self.monotypes.function_shared(parameter.monotype, function);
            }
            let template = Local { id: LocalId(0), name: "join".into(), monotype: function };
            let join = self.fresh(&template);
            let lambda = ExpressionKind::Lambda {
                parameters: parameters.clone(),
                body: Box::new(body.clone()),
            };
            let mut lambda = Expression::new(lambda, function);
            self.rename(&mut lambda, &mut FxHashMap::default());
            let lambda = self.expression(lambda);
            let call = ExpressionKind::Apply {
                function: Box::new(join.expression()),
                arguments: parameters.iter().map(Local::expression).collect(),
            };
            let body = Guarded::Unconditional(Expression::new(call, monotype));
            let patterns = alternative.patterns.clone();
            joined.push(Alternative { patterns, body, position: alternative.position });
            joins.push(Binding { local: join, value: lambda });
        }
        (joins, joined)
    }

    /// `index xs i` as the choice the foreign makes: `Just xs[i]` when `i` is
    /// within the array and `Nothing` otherwise. The `Just` and `Nothing` the
    /// caller passed tell which constructors those are; like the foreign, the
    /// choice builds them at its own result type.
    fn index_choice(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Option<Expression> {
        let [just, nothing, elements, index] = <[Expression; 4]>::try_from(arguments)
            .expect("invariant violated: index has four arguments");
        let Monotype::Data(data) = self.monotypes.get(monotype).clone() else { return None };
        let Monotype::Array(element) = *self.monotypes.get(elements.monotype) else {
            unreachable!("invariant violated: index takes an array")
        };
        // Applied to a placeholder, `just` shows the constructor it builds.
        let placeholder = Expression::new(ExpressionKind::Unit, element);
        let just = constructor(&self.apply(just, vec![placeholder], monotype))?;
        let nothing = constructor(&nothing)?;
        let maybe = MaybeChoice { data, just, nothing, monotype, reaches_end: false };
        Some(self.bounds_choice(maybe, elements, index, |elements, index| {
            operation(Operator::ArrayIndex, vec![elements, index], element)
        }))
    }

    /// `updateAt i x xs` as the choice the foreign makes: `Just` a copy of
    /// `xs` with `x` at `i` when `i` is within the array, and `Nothing`
    /// otherwise.
    pub(super) fn update_choice(
        &mut self,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Option<Expression> {
        let [just, nothing, index, value, elements] = <[Expression; 5]>::try_from(arguments)
            .expect("invariant violated: updateAt has five arguments");
        let Monotype::Data(data) = self.monotypes.get(monotype).clone() else { return None };
        let placeholder = Expression::new(ExpressionKind::Unit, elements.monotype);
        let just = constructor(&self.apply(just, vec![placeholder], monotype))?;
        let nothing = constructor(&nothing)?;
        let maybe = MaybeChoice { data, just, nothing, monotype, reaches_end: false };
        let mut bindings = vec![];
        let value = self.shared_operand(value, "value", &mut bindings);
        let array = elements.monotype;
        let choice = self.bounds_choice(maybe, elements, index, |elements, index| {
            let kind = ExpressionKind::Foreign {
                foreign: &Foreign::ArrayUpdated,
                arguments: vec![index, value, elements],
            };
            Expression::new(kind, array)
        });
        if bindings.is_empty() {
            return Some(choice);
        }
        Some(Expression::new(ExpressionKind::Let { bindings, body: Box::new(choice) }, monotype))
    }

    /// `insertAt i x xs` and `deleteAt i xs` as the choice their foreigns make:
    /// `Just` the array with `x` inserted before position `i`, or with the element at
    /// `i` removed, when `i` is a position they accept, and `Nothing` otherwise. The
    /// write then names the array it starts from, which an owned array takes in place.
    pub(super) fn positioned_write_choice(
        &mut self,
        foreign: &Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Option<Expression> {
        let inserts = foreign.calls(ARRAY_INSERT_AT);
        let mut arguments = arguments.into_iter();
        let (just, nothing) = (arguments.next()?, arguments.next()?);
        let index = arguments.next()?;
        let value = if inserts { Some(arguments.next()?) } else { None };
        let elements = arguments.next()?;
        let Monotype::Data(data) = self.monotypes.get(monotype).clone() else { return None };
        let placeholder = Expression::new(ExpressionKind::Unit, elements.monotype);
        let just = constructor(&self.apply(just, vec![placeholder], monotype))?;
        let nothing = constructor(&nothing)?;
        let maybe = MaybeChoice { data, just, nothing, monotype, reaches_end: inserts };
        let mut bindings = vec![];
        let value = value.map(|value| self.shared_operand(value, "value", &mut bindings));
        let array = elements.monotype;
        let choice = self.bounds_choice(maybe, elements, index, |elements, index| {
            let (foreign, arguments) = match value {
                Some(value) => (&Foreign::ArrayInserted, vec![index, value, elements]),
                None => (&Foreign::ArrayDeleted, vec![index, elements]),
            };
            Expression::new(ExpressionKind::Foreign { foreign, arguments }, array)
        });
        if bindings.is_empty() {
            return Some(choice);
        }
        Some(Expression::new(ExpressionKind::Let { bindings, body: Box::new(choice) }, monotype))
    }

    /// `Just (found elements index)` when `index` is within `elements`, or at its end
    /// when the choice reaches it, and `Nothing` otherwise.
    fn bounds_choice(
        &mut self,
        maybe: MaybeChoice,
        elements: Expression,
        index: Expression,
        found: impl FnOnce(Expression, Expression) -> Expression,
    ) -> Expression {
        let MaybeChoice { data, just, nothing, monotype, reaches_end } = maybe;
        let mut bindings = vec![];
        let elements = self.shared_operand(elements, "elements", &mut bindings);
        let index = self.shared_operand(index, "index", &mut bindings);
        let boolean = self.monotypes.intern_shared(Monotype::Boolean);
        let int = self.monotypes.intern_shared(Monotype::Int);
        let zero = Expression::new(ExpressionKind::Literal(Literal::Int(0)), int);
        let length = operation(Operator::ArrayLength, vec![elements.clone()], int);
        let non_negative = self.operator(
            &Foreign::Operator(Operator::Compare(Comparison::GreaterThanOrEqual)),
            vec![index.clone(), zero],
            boolean,
        );
        let upper: &'static Foreign = match reaches_end {
            true => &Foreign::Operator(Operator::Compare(Comparison::LessThanOrEqual)),
            false => &Foreign::Operator(Operator::Compare(Comparison::LessThan)),
        };
        let below_length = self.operator(upper, vec![index.clone(), length], boolean);
        let within = self.operator(
            &Foreign::Operator(Operator::BooleanAnd),
            vec![non_negative, below_length],
            boolean,
        );
        let found = found(elements, index);
        let construct = |constructor, arguments| {
            let kind = ExpressionKind::Construct { data: data.clone(), constructor, arguments };
            Expression::new(kind, monotype)
        };
        let kind = ExpressionKind::If {
            condition: Box::new(within),
            then: Box::new(construct(just, vec![found])),
            otherwise: Box::new(construct(nothing, vec![])),
        };
        let choice = Expression::new(kind, monotype);
        if bindings.is_empty() {
            return choice;
        }
        Expression::new(ExpressionKind::Let { bindings, body: Box::new(choice) }, monotype)
    }
}

/// The Maybe a bounds test chooses between.
struct MaybeChoice {
    data: DataType,
    just: usize,
    nothing: usize,
    monotype: MonotypeId,
    /// Whether the index may also be the array's length, as an insertion's may.
    reaches_end: bool,
}

/// `insertAt` and `deleteAt`, which answer with `Nothing` outside the positions they accept.
fn is_positioned_write(foreign: &Foreign) -> bool {
    foreign.calls(ARRAY_INSERT_AT) || foreign.calls(ARRAY_DELETE_AT)
}

impl Simplifier<'_> {
    /// `peek i array` whose `Maybe` is matched at once, purely (`map
    /// (fromMaybe 0) (peek i array)`) or by the actions that follow (`modify`),
    /// as the bounds test the foreign makes: the alternatives for `Just
    /// array[i]` when `i` is within the array, those for `Nothing` otherwise.
    /// The `Maybe` is then never built nor tested, and what the `Just`
    /// alternative does to `array[i]` sits inside the test that guards it.
    pub(super) fn peek_choice(
        &mut self,
        action: &Expression,
        local: &Local,
        body: &Expression,
        monotype: MonotypeId,
    ) -> Option<Expression> {
        let ExpressionKind::Foreign { foreign, arguments } = &action.kind else { return None };
        if !is_mutable_peek(foreign) {
            return None;
        }
        let (matched, pure) = match &body.kind {
            ExpressionKind::EffectPure(matched) => (matched.as_ref(), true),
            _ => (body, false),
        };
        let ExpressionKind::Case { scrutinees, alternatives } = &matched.kind else { return None };
        let [scrutinee] = scrutinees.as_slice() else { return None };
        let scrutinised = matches!(scrutinee.kind, ExpressionKind::Local(id) if id == local.id);
        if !scrutinised
            || crate::purity::occurrences(matched, local.id).total != 1
            || alternatives_size(alternatives) > DUPLICATION
        {
            return None;
        }
        let [just, nothing, index, array] = arguments.as_slice() else {
            unreachable!("invariant violated: peek has four arguments")
        };
        let Monotype::MutableArray(element) = *self.monotypes.get(array.monotype) else {
            unreachable!("invariant violated: peek reads a mutable array")
        };
        let template = Local { id: LocalId(0), name: "element".into(), monotype: element };
        let peeked = self.fresh(&template);
        let found = self.apply(just.clone(), vec![peeked.expression()], local.monotype);
        constructor(&found)?;
        constructor(nothing)?;
        let result = matched.monotype;
        let chosen = |simplifier: &mut Simplifier<'_>, value: Expression| {
            let resolved = simplifier.resolve(value, alternatives, result);
            if !pure {
                return resolved;
            }
            Expression::new(ExpressionKind::EffectPure(Box::new(resolved)), monotype)
        };
        // Go rejects a constant negative index even in a branch that cannot run.
        if let ExpressionKind::Literal(Literal::Int(constant)) = index.kind
            && constant < 0
        {
            return Some(chosen(self, nothing.clone()));
        }
        let missing = chosen(self, nothing.clone());
        let found = chosen(self, found);
        let mut bindings = vec![];
        let array = self.shared_operand(array.clone(), "array", &mut bindings);
        let index = self.shared_operand(index.clone(), "index", &mut bindings);
        let boolean = self.monotypes.intern_shared(Monotype::Boolean);
        let template = Local { id: LocalId(0), name: "within".into(), monotype: boolean };
        let within = self.fresh(&template);
        let read = Expression::new(
            ExpressionKind::Foreign {
                foreign: &MUTABLE_PEEK_UNSAFE,
                arguments: vec![index.clone(), array.clone()],
            },
            self.monotypes.intern_shared(Monotype::Effect(element)),
        );
        let read = ExpressionKind::EffectBind {
            action: Box::new(read),
            local: peeked,
            body: Box::new(found),
        };
        let choice = ExpressionKind::If {
            condition: Box::new(within.expression()),
            then: Box::new(Expression::new(read, monotype)),
            otherwise: Box::new(missing),
        };
        let test = Expression::new(
            ExpressionKind::Foreign { foreign: &MUTABLE_WITHIN, arguments: vec![index, array] },
            self.monotypes.intern_shared(Monotype::Effect(boolean)),
        );
        let tested = ExpressionKind::EffectBind {
            action: Box::new(test),
            local: within,
            body: Box::new(Expression::new(choice, monotype)),
        };
        Some(self.let_bindings(bindings, Expression::new(tested, monotype)))
    }

    /// The alternatives matched against one chosen value, resolved.
    fn resolve(
        &mut self,
        chosen: Expression,
        alternatives: &[Alternative],
        monotype: MonotypeId,
    ) -> Expression {
        let scrutinees = vec![chosen];
        let case = ExpressionKind::Case { scrutinees, alternatives: alternatives.to_vec() };
        let mut case = Expression::new(case, monotype);
        self.rename(&mut case, &mut FxHashMap::default());
        self.expression(case)
    }
}

/// The bounds test of a peek whose index turned out to be a constant below
/// zero once its binding was substituted: false, so that the read it guards,
/// whose constant negative index Go rejects even where it cannot run, goes.
pub(super) fn negative_within(
    foreign: &Foreign,
    arguments: &[Expression],
    monotype: MonotypeId,
    monotypes: &Monotypes,
) -> Option<Expression> {
    let Foreign::Perform { function: GoFunction { package: GoPackage::Array, name }, .. } = foreign
    else {
        return None;
    };
    let ExpressionKind::Literal(Literal::Int(index)) = arguments.first()?.kind else {
        return None;
    };
    if *name != "Within" || index >= 0 {
        return None;
    }
    let outside = Expression::new(
        ExpressionKind::Literal(Literal::Boolean(false)),
        monotypes.intern_shared(Monotype::Boolean),
    );
    Some(Expression::new(ExpressionKind::EffectPure(Box::new(outside)), monotype))
}

/// The copy that an `updateAt` whose index turned out to be a constant below zero
/// makes where its bounds test passes, which it never does: the array itself, as
/// Go rejects the constant negative index even where it cannot run.
pub(super) fn negative_update(foreign: &Foreign, arguments: &[Expression]) -> Option<Expression> {
    let (Foreign::ArrayUpdated, [index, _, elements]) = (foreign, arguments) else { return None };
    let ExpressionKind::Literal(Literal::Int(index)) = index.kind else { return None };
    (index < 0).then(|| elements.clone())
}

/// Data.Array.ST's peek.
fn is_mutable_peek(foreign: &Foreign) -> bool {
    matches!(
        foreign,
        Foreign::Perform { function: GoFunction { package: GoPackage::Array, name: "Peek" }, .. }
    )
}

const MULTIPLE_COLUMNS: usize = 4;

const COPIED_COLUMN: usize = DUPLICATION / 2;

#[derive(Clone, Copy)]
pub(super) struct Column<'s> {
    position: usize,
    scrutinees: &'s [Expression],
}

impl Column<'_> {
    fn alone() -> Column<'static> {
        Column { position: 0, scrutinees: &[] }
    }

    fn with(self, chosen: Expression) -> Vec<Expression> {
        if self.scrutinees.is_empty() {
            return vec![chosen];
        }
        let mut scrutinees = self.scrutinees.to_vec();
        scrutinees[self.position] = chosen;
        scrutinees
    }
}

fn is_choice(expression: &Expression) -> bool {
    matches!(
        expression.kind,
        ExpressionKind::If { .. }
            | ExpressionKind::Let { .. }
            | ExpressionKind::Case { .. }
            | ExpressionKind::Foreign { .. }
    )
}

struct Leaves {
    resolved: usize,
    opaque: usize,
}

enum Placement {
    /// Copied into every chosen value that reaches it.
    Copied,
    /// A join point that every chosen value reaching it calls.
    Joined,
}

/// Where each alternative goes when the case is distributed into the choice,
/// if every value the choice makes resolves the alternatives and the copies
/// stay within the budget. A call of a recursive function that several chosen
/// values reach has a budget of its own: a join point would hide a loop's tail
/// call, and a copy in each chosen value lets the version each one makes be the
/// only one the loop is handed.
fn plan(
    choice: &Expression,
    alternatives: &[Alternative],
    column: usize,
    monotypes: &Monotypes,
    recursive: &dyn Fn(FunctionId) -> bool,
) -> Option<Vec<Placement>> {
    let mut selections = vec![0usize; alternatives.len()];
    let mut leaves = Leaves { resolved: 0, opaque: 0 };
    let selected = select(
        choice,
        (column, choice.monotype),
        alternatives,
        &mut selections,
        &mut leaves,
        monotypes,
    );
    let opaque_allowed = leaves.opaque == 0
        || (leaves.opaque == 1 && matches!(monotypes.get(choice.monotype), Monotype::Data(_)));
    if !selected || leaves.resolved == 0 || !opaque_allowed {
        return None;
    }
    let mut copied = 0;
    let mut looped = 0;
    let mut placements = Vec::with_capacity(alternatives.len());
    for (alternative, &count) in alternatives.iter().zip(&selections) {
        if count <= 1 {
            placements.push(Placement::Copied);
            continue;
        }
        // Each copy of an erased value, and each join point's signature,
        // would repeat its boxing.
        if mentions_erased(alternative, monotypes) {
            return None;
        }
        let size = alternative_size(alternative);
        let joinable = match &alternative.body {
            Guarded::Unconditional(body) => !is_call(body),
            Guarded::Guards(_) => false,
        } && !binders(&alternative.patterns).is_empty();
        if joinable && size > JOIN_SIZE {
            placements.push(Placement::Joined);
        } else if calls_recursive(alternative, recursive) {
            looped += (count - 1) * size;
            placements.push(Placement::Copied);
        } else {
            copied += (count - 1) * size;
            placements.push(Placement::Copied);
        }
    }
    (copied <= DUPLICATION && looped <= LOOP_DUPLICATION).then_some(placements)
}

/// Whether the alternative is a call of a recursive function, with all it passes.
fn calls_recursive(alternative: &Alternative, recursive: &dyn Fn(FunctionId) -> bool) -> bool {
    let Guarded::Unconditional(body) = &alternative.body else { return false };
    let ExpressionKind::Apply { function, .. } = &body.kind else { return false };
    matches!(function.kind, ExpressionKind::Function(id) if recursive(id))
}

/// Counts, for each alternative, the chosen values that may reach it. A value
/// of another representation than the scrutinee's, such as a constructor whose
/// type arguments were erased, would carry it into the alternatives.
fn select(
    choice: &Expression,
    (column, monotype): (usize, MonotypeId),
    alternatives: &[Alternative],
    selections: &mut [usize],
    leaves: &mut Leaves,
    monotypes: &Monotypes,
) -> bool {
    match &choice.kind {
        ExpressionKind::If { then, otherwise, .. } => {
            select(then, (column, monotype), alternatives, selections, leaves, monotypes)
                && select(
                    otherwise,
                    (column, monotype),
                    alternatives,
                    selections,
                    leaves,
                    monotypes,
                )
        }
        ExpressionKind::Let { body, .. } => {
            select(body, (column, monotype), alternatives, selections, leaves, monotypes)
        }
        ExpressionKind::Case { alternatives: inner, .. } => {
            inner.iter().all(|alternative| match &alternative.body {
                Guarded::Unconditional(body) => {
                    select(body, (column, monotype), alternatives, selections, leaves, monotypes)
                }
                Guarded::Guards(branches) => branches.iter().all(|branch| {
                    select(
                        &branch.body,
                        (column, monotype),
                        alternatives,
                        selections,
                        leaves,
                        monotypes,
                    )
                }),
            })
        }
        ExpressionKind::Fail(_) => true,
        ExpressionKind::Construct { .. } | ExpressionKind::Literal(_)
            if monotypes.same_without_causes(choice.monotype, monotype) =>
        {
            let Some(outcomes) = planned_outcomes(choice, alternatives, column) else {
                return false;
            };
            leaves.resolved += 1;
            // A guarded alternative may fall through to the ones after it.
            for (position, outcome) in outcomes.iter().enumerate() {
                if let super::coverage::ColumnOutcome::Matches = outcome {
                    selections[position] += 1;
                    if let Guarded::Unconditional(_) = alternatives[position].body {
                        break;
                    }
                }
            }
            true
        }
        _ if monotypes.same_without_causes(choice.monotype, monotype) => {
            leaves.opaque += 1;
            for selection in selections.iter_mut() {
                *selection += 1;
            }
            true
        }
        _ => false,
    }
}

fn is_call(body: &Expression) -> bool {
    let ExpressionKind::Apply { function, .. } = &body.kind else { return false };
    matches!(function.kind, ExpressionKind::Function(_))
}

fn alternative_size(alternative: &Alternative) -> usize {
    alternatives_size(std::slice::from_ref(alternative)) + 1
}

fn mentions_erased(alternative: &Alternative, monotypes: &Monotypes) -> bool {
    let mut erased = false;
    crate::monomorphic::traversal::for_each_alternative_child(
        std::slice::from_ref(alternative),
        &mut |child| {
            crate::monomorphic::traversal::visit(child, &mut |node| {
                erased = erased || crate::lift::erases(monotypes, node.monotype)
            })
        },
    );
    erased
}

pub(super) fn operation(
    operator: Operator,
    arguments: Vec<Expression>,
    monotype: MonotypeId,
) -> Expression {
    let foreign = Foreign::Operator(operator).interned();
    Expression::new(ExpressionKind::Foreign { foreign, arguments }, monotype)
}

fn constructor(expression: &Expression) -> Option<usize> {
    match expression.kind {
        ExpressionKind::Construct { constructor, .. } => Some(constructor),
        _ => None,
    }
}

/// The variables that patterns bind, in order.
fn binders(patterns: &[Pattern]) -> Vec<Local> {
    let mut collected = vec![];
    for pattern in patterns {
        pattern.for_each_local(&mut |local| collected.push(local.clone()));
    }
    collected
}
