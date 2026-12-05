//! Which updates of a large struct a loop makes through a pointer, and which keep their copies.

use super::update_structs_in_place;
use crate::emit::scalars::Structs;
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType};

#[test]
fn a_loop_that_steps_a_copy_of_its_state_steps_the_state_itself() {
    let rendered = rendered(vec![step_returning_update(), stepping_loop(vec![])]);
    assert!(rendered.contains("stepInPlace(&machine)"), "{rendered}");
    assert!(rendered.contains("\tmachine.Counter += 1\n\t\tstepInPlace"), "{rendered}");
    assert!(!rendered.contains("next := machine"), "{rendered}");
    let variant = "func stepInPlace(machine *Machine) {\n\tmachine.Counter += 1\n}";
    assert!(rendered.contains(variant), "{rendered}");
}

#[test]
fn a_state_a_closure_sees_keeps_its_copy() {
    let closure = GoStatement::Define {
        names: vec!["peek".into()],
        values: vec![GoExpression::Function {
            parameters: vec![],
            result: Some(GoType::Int),
            body: vec![GoStatement::Return(Some(field("machine", "Counter")))],
        }],
    };
    let rendered = rendered(vec![step_returning_update(), stepping_loop(vec![closure])]);
    assert!(!rendered.contains("stepInPlace(&machine)"), "{rendered}");
    assert!(rendered.contains("machine = step(next)"), "{rendered}");
}

#[test]
fn a_copy_read_after_the_step_keeps_the_call() {
    let mut looping = stepping_loop(vec![]);
    let GoDeclaration::Function { body, .. } = &mut looping else { unreachable!("a function") };
    let GoStatement::Loop(steps) = &mut body[0] else { unreachable!("a loop") };
    steps.push(GoStatement::Assign {
        targets: vec![identifier("seen")],
        values: vec![field("next", "Counter")],
    });
    let rendered = rendered(vec![step_returning_update(), looping]);
    assert!(!rendered.contains("stepInPlace(&machine)"), "{rendered}");
}

#[test]
fn a_field_read_after_the_copy_changed_it_keeps_the_copy() {
    let mut looping = stepping_loop(vec![]);
    let GoDeclaration::Function { body, .. } = &mut looping else { unreachable!("a function") };
    let GoStatement::Loop(steps) = &mut body[0] else { unreachable!("a loop") };
    steps.insert(
        2,
        GoStatement::Assign {
            targets: vec![field("next", "Executed")],
            values: vec![field("machine", "Counter")],
        },
    );
    let rendered = rendered(vec![step_returning_update(), looping]);
    assert!(rendered.contains("machine = step(next)"), "{rendered}");
}

#[test]
fn an_update_returned_on_one_path_only_is_stored_on_that_path_only() {
    let updated = vec![
        define("updated", identifier("machine")),
        GoStatement::Assign {
            targets: vec![field("updated", "Counter")],
            values: vec![plus_one(field("machine", "Counter"))],
        },
        GoStatement::If {
            condition: GoExpression::Binary {
                operator: GoBinaryOperator::LessThan,
                left: Box::new(field("machine", "Counter")),
                right: Box::new(GoExpression::Integer(10)),
            },
            then: vec![GoStatement::Return(Some(identifier("updated")))],
            otherwise: vec![],
        },
        GoStatement::Return(Some(identifier("machine"))),
    ];
    let step = function("step", vec![("machine", machine())], Some(machine()), updated);
    let rendered = rendered(vec![step, stepping_loop(vec![])]);
    assert!(rendered.contains("stepInPlace(&machine)"), "{rendered}");
    assert!(rendered.contains("*machine = updated"), "{rendered}");
}

/// `choose` tries candidates in a loop: a rejected update goes round again from the state as
/// it was, so the copy that holds it must not write through to the state.
#[test]
fn an_update_a_loop_rejects_leaves_the_state_as_it_was() {
    let rendered = rendered(vec![choosing_loop(vec![]), choosing_caller()]);
    assert!(rendered.contains("chooseInPlace(&machine"), "{rendered}");
    assert!(rendered.contains("updated := *machine"), "{rendered}");
    assert!(rendered.contains("*machine = updated"), "{rendered}");
}

/// The same holds where the rejected update leaves the loop's step by `continue`.
#[test]
fn an_update_a_continue_skips_leaves_the_state_as_it_was() {
    let rendered = rendered(vec![choosing_loop(vec![GoStatement::Continue]), choosing_caller()]);
    assert!(rendered.contains("updated := *machine"), "{rendered}");
    assert!(rendered.contains("*machine = updated"), "{rendered}");
}

#[test]
fn a_small_struct_stays_a_value() {
    let mut structs = Structs::default();
    structs.insert("Machine".into(), vec![("Counter".into(), GoType::Int)]);
    let mut declarations = vec![step_returning_update(), stepping_loop(vec![])];
    update_structs_in_place(&mut declarations, &structs);
    let rendered = render(&declarations);
    assert!(!rendered.contains("InPlace"), "{rendered}");
}

/// `func step(machine Machine) Machine { updated := machine; updated.Counter = …; return updated }`
fn step_returning_update() -> GoDeclaration {
    let body = vec![
        define("updated", identifier("machine")),
        GoStatement::Assign {
            targets: vec![field("updated", "Counter")],
            values: vec![plus_one(field("machine", "Counter"))],
        },
        GoStatement::Return(Some(identifier("updated"))),
    ];
    function("step", vec![("machine", machine())], Some(machine()), body)
}

/// `for { next := machine; next.Counter = machine.Counter + 1; machine = step(next) }`, after
/// the statements given.
fn stepping_loop(before: Vec<GoStatement>) -> GoDeclaration {
    let mut body = before;
    body.push(GoStatement::Loop(vec![
        define("next", identifier("machine")),
        GoStatement::Assign {
            targets: vec![field("next", "Counter")],
            values: vec![plus_one(field("machine", "Counter"))],
        },
        GoStatement::Assign {
            targets: vec![identifier("machine")],
            values: vec![GoExpression::Call {
                function: Box::new(identifier("step")),
                arguments: vec![identifier("next")],
            }],
        },
    ]));
    function("run", vec![("machine", machine())], None, body)
}

/// `func choose(machine Machine, tries int) Machine { for { if tries == 0 { return machine };
/// updated := machine; updated.Counter = machine.Counter + 1; if updated.Counter < 10 { return
/// updated } else { <rejected> }; tries = tries - 1 } }`, a recursion over candidates that
/// keeps the first update it accepts.
fn choosing_loop(rejected: Vec<GoStatement>) -> GoDeclaration {
    let step = vec![
        GoStatement::If {
            condition: GoExpression::Binary {
                operator: GoBinaryOperator::Equal,
                left: Box::new(identifier("tries")),
                right: Box::new(GoExpression::Integer(0)),
            },
            then: vec![GoStatement::Return(Some(identifier("machine")))],
            otherwise: vec![],
        },
        define("updated", identifier("machine")),
        GoStatement::Assign {
            targets: vec![field("updated", "Counter")],
            values: vec![plus_one(field("machine", "Counter"))],
        },
        GoStatement::If {
            condition: GoExpression::Binary {
                operator: GoBinaryOperator::LessThan,
                left: Box::new(field("updated", "Counter")),
                right: Box::new(GoExpression::Integer(10)),
            },
            then: vec![GoStatement::Return(Some(identifier("updated")))],
            otherwise: rejected,
        },
        GoStatement::Assign {
            targets: vec![identifier("tries")],
            values: vec![GoExpression::Binary {
                operator: GoBinaryOperator::Subtract,
                left: Box::new(identifier("tries")),
                right: Box::new(GoExpression::Integer(1)),
            }],
        },
    ];
    let parameters = vec![("machine", machine()), ("tries", GoType::Int)];
    function("choose", parameters, Some(machine()), vec![GoStatement::Loop(step)])
}

/// `for { machine = choose(machine, 3) }`
fn choosing_caller() -> GoDeclaration {
    let body = vec![GoStatement::Loop(vec![GoStatement::Assign {
        targets: vec![identifier("machine")],
        values: vec![GoExpression::Call {
            function: Box::new(identifier("choose")),
            arguments: vec![identifier("machine"), GoExpression::Integer(3)],
        }],
    }])];
    function("run", vec![("machine", machine())], None, body)
}

fn rendered(declarations: Vec<GoDeclaration>) -> String {
    let mut declarations = declarations;
    update_structs_in_place(&mut declarations, &large_machine());
    render(&declarations)
}

fn render(declarations: &[GoDeclaration]) -> String {
    let rendered = declarations.iter().map(GoDeclaration::render);
    rendered.collect::<Vec<String>>().join("\n")
}

fn large_machine() -> Structs {
    let mut structs = Structs::default();
    let fields = vec![
        ("Stack".into(), GoType::Slice(Box::new(GoType::Int))),
        ("Counter".into(), GoType::Int),
        ("Executed".into(), GoType::Int),
    ];
    structs.insert("Machine".into(), fields);
    structs
}

fn machine() -> GoType {
    GoType::Named("Machine".into())
}

fn function(
    name: &str,
    parameters: Vec<(&str, GoType)>,
    result: Option<GoType>,
    body: Vec<GoStatement>,
) -> GoDeclaration {
    let parameters = parameters.into_iter().map(|(name, type_)| (name.to_string(), type_));
    GoDeclaration::Function { name: name.into(), parameters: parameters.collect(), result, body }
}

fn define(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Define { names: vec![name.into()], values: vec![value] }
}

fn identifier(name: &str) -> GoExpression {
    GoExpression::Identifier(name.into())
}

fn field(record: &str, name: &str) -> GoExpression {
    GoExpression::Field { value: Box::new(identifier(record)), name: name.into() }
}

fn plus_one(value: GoExpression) -> GoExpression {
    GoExpression::Binary {
        operator: GoBinaryOperator::Add,
        left: Box::new(value),
        right: Box::new(GoExpression::Integer(1)),
    }
}
