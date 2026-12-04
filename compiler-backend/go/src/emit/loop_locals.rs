//! What the passes over counted loops (fill-counted-appends, reserve-counted-appends,
//! walk-indices-in-chunks and the range steps) read off a loop's locals: the types they are bound
//! to, a counter's step, and whether an expression stays the same at every iteration.

use rustc_hash::{FxHashMap, FxHashSet};

use super::scalars::Structs;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoDeclaration, GoExpression, GoPackage, GoQualifier, GoStatement, GoType,
    GoUnaryOperator,
};

/// The counter's step: `counter - 1`, `counter + 1` or `1 + counter`.
pub(super) fn counter_step(counter: &str, update: &GoExpression) -> Option<i64> {
    let GoExpression::Binary { operator, left, right } = strip(update) else { return None };
    let one = |side: &GoExpression| matches!(strip(side), GoExpression::Integer(1));
    match operator {
        GoBinaryOperator::Subtract if is_identifier(left, counter) && one(right) => Some(-1),
        GoBinaryOperator::Add
            if is_identifier(left, counter) && one(right)
                || is_identifier(right, counter) && one(left) =>
        {
            Some(1)
        }
        _ => None,
    }
}

/// Whether the expression reads none of the `changed` locals and evaluates without effects or
/// failure, so that reading it once stands for reading it at every iteration.
pub(super) fn is_invariant(expression: &GoExpression, changed: &FxHashSet<&str>) -> bool {
    match expression {
        GoExpression::Identifier(name) => !changed.contains(name.as_str()),
        GoExpression::Integer(_)
        | GoExpression::Float(_)
        | GoExpression::Boolean(_)
        | GoExpression::Rune(_)
        | GoExpression::String(_) => true,
        GoExpression::Attributed { value, .. } | GoExpression::Field { value, .. } => {
            is_invariant(value, changed)
        }
        GoExpression::Unary { operator, operand } => {
            *operator != GoUnaryOperator::Dereference && is_invariant(operand, changed)
        }
        GoExpression::Conversion { type_: GoType::Int | GoType::Float64, value } => {
            is_invariant(value, changed)
        }
        GoExpression::Binary { operator, left, right } => {
            let total = !matches!(
                operator,
                GoBinaryOperator::Divide
                    | GoBinaryOperator::Remainder
                    | GoBinaryOperator::ShiftLeft
                    | GoBinaryOperator::ShiftRight
            );
            total && is_invariant(left, changed) && is_invariant(right, changed)
        }
        _ => false,
    }
}

/// The types of the names the declaration binds to values of one type only.
pub(super) fn local_types(
    declaration: &GoDeclaration,
    structs: &Structs,
) -> FxHashMap<String, GoType> {
    let mut bindings = Bindings::default();
    if let GoDeclaration::Function { parameters, body, .. } = declaration {
        bindings.parameters(parameters);
        bindings.statements(body);
    }
    let mut types: FxHashMap<String, GoType> = FxHashMap::default();
    loop {
        let mut found: FxHashMap<String, Option<GoType>> = FxHashMap::default();
        for (name, binding) in &bindings.all {
            let type_ = match binding {
                Binding::Typed(type_) => Some(type_.clone()),
                Binding::Valued(value) => type_of(value, &types, structs),
                Binding::Unknown => None,
            };
            found
                .entry(name.clone())
                .and_modify(|known| {
                    if known.as_ref() != type_.as_ref() {
                        *known = None;
                    }
                })
                .or_insert(type_);
        }
        let settled: FxHashMap<String, GoType> =
            found.into_iter().filter_map(|(name, type_)| Some((name, type_?))).collect();
        if settled == types {
            break;
        }
        types = settled;
    }
    types
}

#[derive(Default)]
struct Bindings {
    all: Vec<(String, Binding)>,
}

enum Binding {
    Typed(GoType),
    Valued(GoExpression),
    Unknown,
}

impl Bindings {
    fn parameters(&mut self, parameters: &[(String, GoType)]) {
        for (name, type_) in parameters {
            self.all.push((name.clone(), Binding::Typed(type_.clone())));
        }
    }

    fn statements(&mut self, statements: &[GoStatement]) {
        for statement in statements {
            self.statement(statement);
        }
    }

    fn statement(&mut self, statement: &GoStatement) {
        stack::guarded(|| self.statement_on_stack(statement));
    }

    fn statement_on_stack(&mut self, statement: &GoStatement) {
        match statement {
            GoStatement::Define { names, values } => {
                let single = names.len() == values.len();
                for (index, name) in names.iter().enumerate() {
                    let binding = match single {
                        true => Binding::Valued(values[index].clone()),
                        false if counts_range_steps(values) => Binding::Typed(GoType::Int),
                        false => Binding::Unknown,
                    };
                    self.all.push((name.clone(), binding));
                }
                values.iter().for_each(|value| self.expression(value));
            }
            GoStatement::Variable { name, type_, value } => {
                self.all.push((name.clone(), Binding::Typed(type_.clone())));
                value.iter().for_each(|value| self.expression(value));
            }
            GoStatement::Range { index, element, iterable, body } => {
                if let Some(index) = index {
                    self.all.push((index.clone(), Binding::Typed(GoType::Int)));
                }
                self.all.push((element.clone(), Binding::Unknown));
                self.expression(iterable);
                self.statements(body);
            }
            GoStatement::Counting { variable, start, end, body } => {
                self.all.push((variable.clone(), Binding::Typed(GoType::Int)));
                self.expression(start);
                self.expression(end);
                self.statements(body);
            }
            GoStatement::CountingDown { variable, start, body } => {
                self.all.push((variable.clone(), Binding::Typed(GoType::Int)));
                self.expression(start);
                self.statements(body);
            }
            GoStatement::IfAssert { name, value, type_, then } => {
                self.all.push((name.clone(), Binding::Typed(type_.clone())));
                self.expression(value);
                self.statements(then);
            }
            GoStatement::If { condition, then, otherwise } => {
                self.expression(condition);
                self.statements(then);
                self.statements(otherwise);
            }
            GoStatement::Switch { value, cases, default } => {
                value.iter().for_each(|value| self.expression(value));
                for case in cases {
                    case.values.iter().for_each(|value| self.expression(value));
                    self.statements(&case.body);
                }
                if let Some(default) = default {
                    self.statements(&default.body);
                }
            }
            GoStatement::Loop(body) | GoStatement::LabeledLoop { body, .. } => {
                self.statements(body)
            }
            GoStatement::Assign { values, .. } => {
                values.iter().for_each(|value| self.expression(value))
            }
            GoStatement::Expression(value)
            | GoStatement::Defer(value)
            | GoStatement::Return(Some(value)) => self.expression(value),
            GoStatement::Return(None)
            | GoStatement::Continue
            | GoStatement::Break
            | GoStatement::BreakTo(_)
            | GoStatement::Line(_) => {}
        }
    }

    /// The bindings of the function literals in the expression.
    fn expression(&mut self, expression: &GoExpression) {
        let mut literals = Literals::default();
        literals.expression(&mut expression.clone());
        for (parameters, body) in literals.found {
            self.parameters(&parameters);
            self.statements(&body);
        }
    }
}

/// A function literal's parameters, by name and type.
type Parameters = Vec<(String, GoType)>;

/// The parameters and bodies of the outermost function literals in an expression.
#[derive(Default)]
struct Literals {
    found: Vec<(Parameters, Vec<GoStatement>)>,
}

impl Walk for Literals {
    fn expression(&mut self, value: &mut GoExpression) {
        match value {
            GoExpression::Function { parameters, body, .. } => {
                self.found.push((parameters.clone(), body.clone()))
            }
            value => go_traversal::expression(self, value),
        }
    }
}

/// The Go type of a value, where the types of the locals it reads say.
fn type_of(
    value: &GoExpression,
    types: &FxHashMap<String, GoType>,
    structs: &Structs,
) -> Option<GoType> {
    match value {
        GoExpression::Integer(_) => Some(GoType::Int),
        GoExpression::Identifier(name) => types.get(name).cloned(),
        GoExpression::Attributed { value, .. } => type_of(value, types, structs),
        GoExpression::Conversion { type_, .. } => Some(type_.clone()),
        GoExpression::Unary { operator: GoUnaryOperator::Negate, operand } => {
            type_of(operand, types, structs)
        }
        GoExpression::Binary { operator, left, right } if is_arithmetic(*operator) => {
            let typed = |side: &GoExpression| match side {
                GoExpression::Integer(_) => None,
                side => type_of(side, types, structs),
            };
            typed(left).or_else(|| typed(right)).or_else(|| {
                matches!((&**left, &**right), (GoExpression::Integer(_), GoExpression::Integer(_)))
                    .then_some(GoType::Int)
            })
        }
        GoExpression::Field { value, name } => match type_of(value, types, structs)? {
            GoType::Pointer(pointed) => match *pointed {
                GoType::Generic { name: generic, arguments }
                    if generic == "Ref" && name == "Value" =>
                {
                    let [argument] = arguments.as_slice() else { return None };
                    Some(argument.clone())
                }
                GoType::Struct(fields) => field_type(&fields, name),
                _ => None,
            },
            GoType::Struct(fields) => field_type(&fields, name),
            GoType::Named(named) => {
                let fields = structs.get(&named)?;
                fields.iter().find(|(field, _)| field == name).map(|(_, type_)| type_.clone())
            }
            _ => None,
        },
        _ => None,
    }
}

fn field_type(fields: &[crate::syntax::StructField], name: &str) -> Option<GoType> {
    fields.iter().find(|field| field.name == name).map(|field| field.type_.clone())
}

fn is_arithmetic(operator: GoBinaryOperator) -> bool {
    matches!(
        operator,
        GoBinaryOperator::Add
            | GoBinaryOperator::Subtract
            | GoBinaryOperator::Multiply
            | GoBinaryOperator::Divide
            | GoBinaryOperator::Remainder
            | GoBinaryOperator::BitwiseAnd
            | GoBinaryOperator::BitwiseOr
            | GoBinaryOperator::BitwiseXor
    )
}

/// The expression with each local `known` gives a value for read as that value, all at once,
/// outside function literals that bind one of them again.
pub(super) fn substitute(
    expression: &GoExpression,
    known: &dyn Fn(&str) -> Option<GoExpression>,
) -> GoExpression {
    let mut substituted = expression.clone();
    Substitution { known }.expression(&mut substituted);
    substituted
}

struct Substitution<'a> {
    known: &'a dyn Fn(&str) -> Option<GoExpression>,
}

impl Walk for Substitution<'_> {
    fn expression(&mut self, expression: &mut GoExpression) {
        match expression {
            GoExpression::Identifier(name) => {
                if let Some(value) = (self.known)(name) {
                    *expression = value;
                }
            }
            GoExpression::Function { parameters, .. }
                if parameters.iter().any(|(parameter, _)| (self.known)(parameter).is_some()) => {}
            _ => go_traversal::expression(self, expression),
        }
    }
}

pub(super) fn strip(expression: &GoExpression) -> &GoExpression {
    match expression {
        GoExpression::Attributed { value, .. } => strip(value),
        expression => expression,
    }
}

fn is_identifier(expression: &GoExpression, local: &str) -> bool {
    matches!(strip(expression), GoExpression::Identifier(name) if name == local)
}

/// Whether the values are the runtime's `array.RangeSteps(first, last)`, whose step and count
/// are Ints.
fn counts_range_steps(values: &[GoExpression]) -> bool {
    let [GoExpression::Call { function, .. }] = values else { return false };
    matches!(function.as_ref(), GoExpression::Qualified { package: GoQualifier::Package(GoPackage::Array), name } if name == "RangeSteps")
}
