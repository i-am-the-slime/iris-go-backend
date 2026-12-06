//! Which arrays of programs built by hand are kept newest last, and how they are rewritten.

use smol_str::SmolStr;

use super::{Webs, keep_stacks_newest_last};
use crate::foreign::{self, Foreign, Operator};
use crate::monomorphic::{
    Binding, Expression, ExpressionKind, Function, FunctionId, Literal, Local, Pattern,
    PatternKind, Program, RecordUpdate,
};
use crate::monotype::{DataConstructor, DataType, Monotype, MonotypeId, Monotypes, RecordField};

#[test]
fn a_stack_pushed_to_and_popped_is_kept_newest_last() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.array);
    let stack = world.local("stack", world.array);
    let popped = world.pop(stack.expression());
    let pushed = world.push(world.int_literal(1), popped);
    let step = world.function("step", vec![stack.clone()], world.array, pushed);
    let called = world.call(step, vec![world.empty()]);
    world.define(main, world.length(called));
    assert!(world.webs().stacked.contains(&(step, stack.id)));
}

#[test]
fn an_array_only_popped_is_kept_in_order() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.int);
    let stack = world.local("stack", world.array);
    let popped = world.pop(stack.expression());
    let step = world.function("step", vec![stack.clone()], world.array, popped);
    let called = world.call(step, vec![world.empty()]);
    world.define(main, world.length(called));
    assert!(!world.webs().stacked.contains(&(step, stack.id)));
}

#[test]
fn a_stack_handed_to_a_foreign_that_keeps_it_is_kept_in_order() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.array);
    let stack = world.local("stack", world.array);
    let pushed = world.push(world.int_literal(1), stack.expression());
    let snoced = world.foreign(&Foreign::Snoc, vec![pushed, world.int_literal(2)], world.array);
    let step = world.function("step", vec![stack.clone()], world.array, snoced);
    world.define(main, world.call(step, vec![world.empty()]));
    assert!(!world.webs().stacked.contains(&(step, stack.id)));
}

#[test]
fn a_stack_walked_whole_is_turned_round_where_it_is_walked() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.array);
    let stack = world.local("stack", world.array);
    let pushed = world.push(world.int_literal(1), stack.expression());
    let step = world.function("step", vec![stack.clone()], world.array, pushed);
    let called = world.call(step, vec![world.empty()]);
    let walked = world.foreign(&foreign::ARRAY_REVERSE, vec![called], world.array);
    world.define(main, walked);
    assert!(world.webs().stacked.contains(&(step, stack.id)));
    let program = world.rewritten();
    let ExpressionKind::Foreign { arguments, .. } = &program.function(main).body.kind else {
        unreachable!("invariant violated: main reverses")
    };
    assert!(matches!(
        arguments[0].kind,
        ExpressionKind::Foreign { foreign: Foreign::TurnRound, .. }
    ));
}

#[test]
fn a_parameter_of_a_function_referred_to_as_a_value_is_kept_in_order() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.int);
    let stack = world.local("stack", world.array);
    let pushed = world.push(world.int_literal(1), stack.expression());
    let step = world.function("step", vec![stack.clone()], world.array, pushed);
    let passed = expression(ExpressionKind::Function(step), MonotypeId::for_tests());
    let kept = world.foreign(&Foreign::Identity, vec![passed], world.int);
    world.define(main, kept);
    assert!(!world.webs().stacked.contains(&(step, stack.id)));
}

#[test]
fn a_stack_in_a_record_field_is_followed_through_calls() {
    let mut world = World::new();
    let machine = world.record(&[("stack", world.array), ("steps", world.int)]);
    let main = world.declare("main", vec![], world.int);
    let state = world.local("machine", machine);
    let stack = access(state.expression(), "stack", world.array);
    let pushed = world.push(world.int_literal(1), stack);
    let updates = vec![RecordUpdate::Leaf { label: "stack".into(), value: pushed }];
    let record = Box::new(state.expression());
    let updated = expression(ExpressionKind::Update { record, updates }, machine);
    let step = world.function("step", vec![state], machine, updated);
    let fields = vec![("stack".into(), world.empty()), ("steps".into(), world.int_literal(0))];
    let built = expression(ExpressionKind::Record(fields), machine);
    let stepped = world.call(step, vec![built]);
    world.define(main, world.length(access(stepped, "stack", world.array)));
    let webs = world.webs();
    assert!(webs.actions.values().flatten().any(|action| matches!(action, super::Action::Push)));
}

#[test]
fn a_record_type_a_lambda_takes_keeps_its_arrays_in_order() {
    let mut world = World::new();
    let machine = world.record(&[("stack", world.array)]);
    let main = world.declare("main", vec![], world.int);
    let state = world.local("machine", machine);
    let stack = access(state.expression(), "stack", world.array);
    let pushed = world.push(world.int_literal(1), stack);
    let lambda = ExpressionKind::Lambda {
        parameters: vec![state],
        body: Box::new(expression(ExpressionKind::Record(vec![("stack".into(), pushed)]), machine)),
    };
    let lambda = expression(lambda, MonotypeId::for_tests());
    world.define(main, world.foreign(&Foreign::Identity, vec![lambda], world.int));
    assert!(world.webs().actions.is_empty());
}

#[test]
fn a_stack_in_a_constructor_field_is_followed_through_its_patterns() {
    let mut world = World::new();
    let (holder, data) = world.data("Holder", &[vec![world.array]]);
    let main = world.declare("main", vec![], world.int);
    let held = world.local("held", world.array);
    let pushed = world.push(world.int_literal(1), held.expression());
    let construct =
        ExpressionKind::Construct { data: data.clone(), constructor: 0, arguments: vec![pushed] };
    let rebuilt = expression(construct, holder);
    let pattern = Pattern {
        kind: PatternKind::Constructor {
            data: data.clone(),
            constructor: 0,
            arguments: vec![Pattern {
                kind: PatternKind::Variable(held.clone()),
                monotype: world.array,
            }],
        },
        monotype: holder,
    };
    let value = world.local("value", holder);
    let case = world.case(value.expression(), pattern, rebuilt, holder);
    let step = world.function("step", vec![value], holder, case);
    let seeded = ExpressionKind::Construct { data, constructor: 0, arguments: vec![world.empty()] };
    let called = world.call(step, vec![expression(seeded, holder)]);
    world.define(main, world.foreign(&Foreign::Identity, vec![called], world.int));
    assert!(!world.webs().stacked.contains(&(step, held.id)));
    let again = called_again(&world, step, holder);
    let measured = world.length_of_holder(again);
    world.define(main, measured);
    assert!(world.webs().stacked.contains(&(step, held.id)));
}

/// `foldl (\acc x -> cons x acc) [] [1]`, the fold prepends.rs reversed.
#[test]
fn a_fold_that_only_prepends_appends_and_turns_round_once() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.array);
    let acc = world.local("acc", world.array);
    let x = world.local("x", world.int);
    let pushed = world.push(x.expression(), acc.expression());
    let step = ExpressionKind::Lambda { parameters: vec![acc.clone(), x], body: Box::new(pushed) };
    let step = expression(step, MonotypeId::for_tests());
    let elements = expression(ExpressionKind::Array(vec![world.int_literal(1)]), world.array);
    let fold =
        world.foreign(&foreign::ARRAY_FOLD, vec![step, world.empty(), elements], world.array);
    let shown = world.foreign(&foreign::ARRAY_REVERSE, vec![fold], world.array);
    world.define(main, shown);
    assert!(world.webs().stacked.contains(&(main, acc.id)));
    let program = world.rewritten();
    let mut appended = 0;
    crate::monomorphic::traversal::visit(&program.function(main).body, &mut |node| {
        if let ExpressionKind::Foreign { foreign, arguments } = &node.kind
            && foreign.calls(foreign::ARRAY_APPEND)
        {
            assert!(matches!(arguments[0].kind, ExpressionKind::Local(id) if id == acc.id));
            appended += 1;
        }
    });
    assert_eq!(appended, 1);
}

/// `if length stack == 0 then [] else cons (stack !! 0 + 1) (tail stack)`.
#[test]
fn a_read_of_the_top_reads_the_last_element_once_before_the_pop() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.int);
    let stack = world.local("stack", world.array);
    let top = world.index(stack.expression(), 0);
    let incremented = world.foreign(
        &Foreign::Operator(Operator::IntAdd),
        vec![top, world.int_literal(1)],
        world.int,
    );
    let pushed = world.push(incremented, world.pop(stack.expression()));
    let empty = world.foreign(
        &Foreign::Operator(Operator::Compare(foreign::Comparison::Equal)),
        vec![world.length(stack.expression()), world.int_literal(0)],
        world.boolean,
    );
    let chosen = ExpressionKind::If {
        condition: Box::new(empty),
        then: Box::new(world.empty()),
        otherwise: Box::new(pushed),
    };
    let chosen = expression(chosen, world.array);
    let step = world.function("step", vec![stack.clone()], world.array, chosen);
    world.define(main, world.length(world.call(step, vec![world.empty()])));
    let program = world.rewritten();
    let ExpressionKind::If { otherwise, .. } = &program.function(step).body.kind else {
        unreachable!("invariant violated: the step tests the stack")
    };
    let ExpressionKind::Let { bindings, body } = &otherwise.kind else {
        panic!("the top is read before the pop: {otherwise:?}")
    };
    let ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::ArrayIndex), arguments } =
        &bindings[0].value.kind
    else {
        unreachable!("invariant violated: the binding reads the top")
    };
    assert!(matches!(
        arguments[1].kind,
        ExpressionKind::Foreign { foreign: Foreign::Operator(Operator::IntSubtract), .. }
    ));
    let ExpressionKind::Foreign { arguments, .. } = &body.kind else { unreachable!() };
    assert!(matches!(
        arguments[0].kind,
        ExpressionKind::Foreign { foreign: Foreign::PopStack, .. }
    ));
}

/// `let rest = pop stack in if length rest == 0 then stack else cons 1 rest`.
#[test]
fn a_pop_tested_for_emptiness_moves_into_the_branch_that_uses_it() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.int);
    let stack = world.local("stack", world.array);
    let rest = world.local("rest", world.array);
    let empty = world.foreign(
        &Foreign::Operator(Operator::Compare(foreign::Comparison::Equal)),
        vec![world.length(rest.expression()), world.int_literal(0)],
        world.boolean,
    );
    let pushed = world.push(world.int_literal(1), rest.expression());
    let chosen = ExpressionKind::If {
        condition: Box::new(empty),
        then: Box::new(stack.expression()),
        otherwise: Box::new(pushed),
    };
    let body = binding(rest, world.pop(stack.expression()), expression(chosen, world.array));
    let step = world.function("step", vec![stack.clone()], world.array, body);
    world.define(main, world.length(world.call(step, vec![world.empty()])));
    let program = world.rewritten();
    let ExpressionKind::If { condition, otherwise, .. } = &program.function(step).body.kind else {
        panic!("the pop moves into the branch: {:?}", program.function(step).body)
    };
    let ExpressionKind::Foreign { arguments, .. } = &condition.kind else { unreachable!() };
    assert!(matches!(arguments[1].kind, ExpressionKind::Literal(Literal::Int(1))));
    assert!(matches!(otherwise.kind, ExpressionKind::Let { .. }));
}

/// The stack `[1, 2]` written the other way round.
#[test]
fn a_literal_of_a_stack_is_written_the_other_way_round() {
    let mut world = World::new();
    let main = world.declare("main", vec![], world.int);
    let stack = world.local("stack", world.array);
    let pushed = world.push(world.int_literal(3), stack.expression());
    let step = world.function("step", vec![stack], world.array, pushed);
    let literal = expression(
        ExpressionKind::Array(vec![world.int_literal(1), world.int_literal(2)]),
        world.array,
    );
    world.define(main, world.length(world.call(step, vec![literal])));
    let program = world.rewritten();
    let mut written = vec![];
    crate::monomorphic::traversal::visit(&program.function(main).body, &mut |node| {
        if let ExpressionKind::Array(elements) = &node.kind {
            for element in elements {
                if let ExpressionKind::Literal(Literal::Int(value)) = element.kind {
                    written.push(value);
                }
            }
        }
    });
    assert_eq!(written, vec![2, 1]);
}

fn called_again(world: &World, step: FunctionId, holder: MonotypeId) -> Expression {
    let Monotype::Data(data) = world.monotypes.get(holder) else { unreachable!() };
    let seeded = ExpressionKind::Construct {
        data: data.clone(),
        constructor: 0,
        arguments: vec![world.empty()],
    };
    world.call(step, vec![expression(seeded, holder)])
}

/// A program and its types, built a function at a time.
struct World {
    monotypes: Monotypes,
    functions: Vec<Function>,
    int: MonotypeId,
    boolean: MonotypeId,
    array: MonotypeId,
    next_local: u32,
    file: files::FileId,
    items: la_arena::Arena<()>,
}

impl World {
    fn new() -> World {
        let mut monotypes = Monotypes::default();
        let int = monotypes.intern(Monotype::Int);
        let boolean = monotypes.intern(Monotype::Boolean);
        let array = monotypes.intern(Monotype::Array(int));
        let file = files::Files::default().insert("Test.purs", "");
        World {
            monotypes,
            functions: vec![],
            int,
            boolean,
            array,
            next_local: 0,
            file,
            items: Default::default(),
        }
    }

    fn record(&mut self, fields: &[(&str, MonotypeId)]) -> MonotypeId {
        let fields =
            fields.iter().map(|&(label, monotype)| RecordField { label: label.into(), monotype });
        self.monotypes.intern(Monotype::Record(fields.collect()))
    }

    fn data(&mut self, name: &str, constructors: &[Vec<MonotypeId>]) -> (MonotypeId, DataType) {
        let raw = self.items.alloc(()).into_raw();
        let item = la_arena::Idx::from_raw(raw);
        let data = DataType { file_id: self.file, item, arguments: std::sync::Arc::from([]) };
        let monotype = self.monotypes.intern(Monotype::Data(data.clone()));
        let constructors = constructors.iter().map(|fields| DataConstructor {
            term: None,
            name: name.into(),
            fields: fields.clone(),
            refuted: false,
        });
        self.monotypes.define_constructors_for_tests(data.clone(), constructors.collect());
        (monotype, data)
    }

    fn local(&mut self, name: &str, monotype: MonotypeId) -> Local {
        Local::fresh(&mut self.next_local, SmolStr::new(name), monotype)
    }

    fn declare(&mut self, name: &str, parameters: Vec<Local>, result: MonotypeId) -> FunctionId {
        let body = expression(ExpressionKind::Unit, self.int);
        let name = SmolStr::new(name);
        let function = Function {
            name,
            origin: None,
            parameters,
            result,
            body,
            position: None,
            on_first_use: false,
        };
        self.functions.push(function);
        FunctionId(self.functions.len() as u32 - 1)
    }

    fn define(&mut self, id: FunctionId, body: Expression) {
        self.functions[id.0 as usize].body = body;
    }

    fn function(
        &mut self,
        name: &str,
        parameters: Vec<Local>,
        result: MonotypeId,
        body: Expression,
    ) -> FunctionId {
        let id = self.declare(name, parameters, result);
        self.define(id, body);
        id
    }

    fn call(&self, id: FunctionId, arguments: Vec<Expression>) -> Expression {
        let result = self.functions[id.0 as usize].result;
        let function = Box::new(expression(ExpressionKind::Function(id), MonotypeId::for_tests()));
        expression(ExpressionKind::Apply { function, arguments }, result)
    }

    fn foreign(
        &self,
        foreign: &'static Foreign,
        arguments: Vec<Expression>,
        monotype: MonotypeId,
    ) -> Expression {
        expression(ExpressionKind::Foreign { foreign, arguments }, monotype)
    }

    fn int_literal(&self, value: i64) -> Expression {
        expression(ExpressionKind::Literal(Literal::Int(value)), self.int)
    }

    fn empty(&self) -> Expression {
        expression(ExpressionKind::Array(vec![]), self.array)
    }

    /// `[element] <> stack`.
    fn push(&self, element: Expression, stack: Expression) -> Expression {
        let prefix = expression(ExpressionKind::Array(vec![element]), self.array);
        self.foreign(&foreign::ARRAY_APPEND, vec![prefix, stack], self.array)
    }

    fn pop(&self, stack: Expression) -> Expression {
        self.foreign(&foreign::ARRAY_TAIL, vec![stack], self.array)
    }

    fn index(&self, stack: Expression, at: i64) -> Expression {
        let arguments = vec![stack, self.int_literal(at)];
        self.foreign(&Foreign::Operator(Operator::ArrayIndex), arguments, self.int)
    }

    fn length(&self, stack: Expression) -> Expression {
        self.foreign(&Foreign::Operator(Operator::ArrayLength), vec![stack], self.int)
    }

    /// The length of the array a `Holder` holds.
    fn length_of_holder(&mut self, holder: Expression) -> Expression {
        let held = self.local("inside", self.array);
        let Monotype::Data(data) = self.monotypes.get(holder.monotype) else { unreachable!() };
        let variable = Pattern { kind: PatternKind::Variable(held.clone()), monotype: self.array };
        let kind = PatternKind::Constructor {
            data: data.clone(),
            constructor: 0,
            arguments: vec![variable],
        };
        let pattern = Pattern { kind, monotype: holder.monotype };
        let length = self.length(held.expression());
        self.case(holder, pattern, length, self.int)
    }

    fn case(
        &self,
        scrutinee: Expression,
        pattern: Pattern,
        body: Expression,
        monotype: MonotypeId,
    ) -> Expression {
        let alternative = crate::monomorphic::Alternative {
            patterns: vec![pattern],
            body: crate::monomorphic::Guarded::Unconditional(body),
            position: None,
        };
        let kind =
            ExpressionKind::Case { scrutinees: vec![scrutinee], alternatives: vec![alternative] };
        expression(kind, monotype)
    }

    fn program(&self) -> Program {
        Program { functions: self.functions.clone(), entry: FunctionId(0) }
    }

    fn webs(&self) -> Webs {
        Webs::find(&self.program(), &self.monotypes)
    }

    fn rewritten(&self) -> Program {
        let mut program = self.program();
        keep_stacks_newest_last(&mut program, &self.monotypes);
        program
    }
}

fn expression(kind: ExpressionKind, monotype: MonotypeId) -> Expression {
    Expression::new(kind, monotype)
}

fn access(record: Expression, label: &str, monotype: MonotypeId) -> Expression {
    let kind = ExpressionKind::Access { record: Box::new(record), label: label.into() };
    expression(kind, monotype)
}

fn binding(local: Local, value: Expression, body: Expression) -> Expression {
    let monotype = body.monotype;
    let bindings = vec![Binding { local, value }];
    expression(ExpressionKind::Let { bindings, body: Box::new(body) }, monotype)
}
