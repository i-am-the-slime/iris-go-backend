use std::cmp::max;

use rustc_hash::FxHashSet;
use smol_str::{SmolStr, format_smolstr};

use crate::foreign::{ARRAY_APPEND, ARRAY_CONCAT, ARRAY_REVERSE, Foreign, Operator};
use crate::monomorphic::traversal::for_each_child_mut;
use crate::monomorphic::{Expression, ExpressionKind, Function, FunctionId, FunctionSpelling};
use crate::monotype::Monotypes;
use crate::naming::capitalise;

pub(super) fn lift_closed_values(functions: &mut Vec<Function>, monotypes: &mut Monotypes) {
    let mut lifter = Lifter {
        lifted: vec![],
        first: functions.len(),
        names: functions.iter().map(|function| function.name.clone()).collect(),
        parent: SmolStr::default(),
        origin: None,
        monotypes,
    };
    for function in functions.iter_mut() {
        if is_constant(function, lifter.monotypes) {
            continue;
        }
        lifter.parent = function.name.clone();
        lifter.origin = function.origin;
        if lifter.closed(&mut function.body) == Closed::Built {
            lifter.lift(&mut function.body);
        }
    }
    functions.extend(lifter.lifted.into_iter().map(|lifted| lifted.function));
}

fn is_constant(function: &Function, monotypes: &Monotypes) -> bool {
    function.parameters.is_empty() && monotypes.effect_result(function.result).is_none()
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Closed {
    Open,
    Cheap,
    Built,
}

struct Lifted {
    value: Expression,
    function: Function,
}

struct Lifter<'m> {
    lifted: Vec<Lifted>,
    first: usize,
    names: FxHashSet<SmolStr>,
    parent: SmolStr,
    origin: Option<files::FileId>,
    monotypes: &'m mut Monotypes,
}

impl Lifter<'_> {
    fn closed(&mut self, expression: &mut Expression) -> Closed {
        let own = own_cost(expression);
        let mut children = vec![];
        for_each_child_mut(expression, &mut |child| children.push(self.closed(child)));
        let all_closed = children.iter().all(|&child| child != Closed::Open);
        if own != Closed::Open && all_closed {
            return children.into_iter().fold(own, max);
        }
        let mut position = 0;
        for_each_child_mut(expression, &mut |child| {
            if children[position] == Closed::Built {
                self.lift(child);
            }
            position += 1;
        });
        Closed::Open
    }

    fn lift(&mut self, value: &mut Expression) {
        for_each_child_mut(value, &mut |child| {
            if self.closed(child) == Closed::Built {
                self.lift(child);
            }
        });
        let known = self.lifted.iter().position(|lifted| lifted.value == *value);
        let position = match known {
            Some(position) => position,
            None => self.make(value.clone()),
        };
        let id = FunctionId((self.first + position) as u32);
        let reference = Expression::new(ExpressionKind::Function(id), value.monotype);
        *value = reference.located(value.position);
    }

    fn make(&mut self, value: Expression) -> usize {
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
        };
        self.lifted.push(Lifted { value, function });
        self.lifted.len() - 1
    }
}

fn own_cost(expression: &Expression) -> Closed {
    match &expression.kind {
        ExpressionKind::Literal(_)
        | ExpressionKind::Unit
        | ExpressionKind::Function(_)
        | ExpressionKind::Array(_)
        | ExpressionKind::Record(_)
        | ExpressionKind::Construct { .. }
        | ExpressionKind::Access { .. }
        | ExpressionKind::Coerce(_) => Closed::Cheap,
        ExpressionKind::Foreign { foreign, .. } => foreign_cost(**foreign),
        _ => Closed::Open,
    }
}

fn foreign_cost(foreign: Foreign) -> Closed {
    match foreign {
        Foreign::Operator(Operator::ArrayIndex) => Closed::Open,
        Foreign::Operator(Operator::StringAppend) => Closed::Built,
        Foreign::Operator(_) | Foreign::MaybeIndex => Closed::Cheap,
        Foreign::Int64 { operation, .. } if !operation.can_fail() => Closed::Cheap,
        _ if builds_array(foreign).is_some() => Closed::Built,
        _ => Closed::Open,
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
