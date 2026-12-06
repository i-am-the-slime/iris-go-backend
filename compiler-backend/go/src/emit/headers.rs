//! Mutable arrays read through one load of their slice.
//!
//! A mutable array is a pointer to a slice, so that a push can replace the
//! slice. Every `(*array)[i]` and `len(*array)` loads the slice header again,
//! as Go cannot tell that a store to an element leaves the header alone.
//!
//! Some code cannot change any array's header: it assigns nothing through a
//! pointer (a push assigns `*array`), makes no closure, and calls only
//! builtins that measure, runtime functions the foreign tables describe as
//! pure, and functions that
//! cannot change a header either. In such code the slice `*array` is the
//! same at every point, and an element written through one copy of it is
//! written in the array.
//!
//! - A function that cannot change a header and only reads, writes and
//!   measures the elements of an array parameter takes the slice itself:
//!   `func get(array []float64, i int)`, called as `get(*xs, i)`.
//! - A loop that cannot change a header reads each array it indexes once,
//!   before it starts: `elements := *xs`.
//! - A function that cannot change a header but is also used as a value, so
//!   that its signature stays, reads each array parameter once on entry.
//!
//! A bounds test that repeats one already passed is dropped: in
//! `within := i >= 0 && i < len(elements)` followed by `if within { ...
//! if i >= 0 && i < len(elements) { poke } }`, the inner test holds,
//! since nothing it reads is assigned anywhere in the function.

use rayon::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

use super::locals::NUMBERED;
use crate::go_traversal::{self, Walk};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoDeclaration, GoExpression, GoQualifier, GoStatement, GoType,
    GoUnaryOperator,
};

/// The Go functions, as `(package, name)`, that the emitted code calls to run
/// an effect: those of performed foreigns and of effectful constructs.
pub(super) type Effects = FxHashSet<(GoQualifier, String)>;

/// The builtins of the Go language: none runs an effect of the program.
pub(super) const BUILTINS: &[GoBuiltin] = &[
    GoBuiltin::Len,
    GoBuiltin::Cap,
    GoBuiltin::Append,
    GoBuiltin::Make,
    GoBuiltin::New,
    GoBuiltin::Copy,
    GoBuiltin::Min,
    GoBuiltin::Max,
    GoBuiltin::Panic,
    GoBuiltin::Delete,
    GoBuiltin::Clear,
    GoBuiltin::Complex,
    GoBuiltin::Real,
    GoBuiltin::Imag,
];

pub(super) fn read_headers_once(
    declarations: &mut [GoDeclaration],
    effects: &Effects,
    helpers: &FxHashSet<String>,
) {
    let keeping = Keeping::of(declarations, effects, helpers);
    let sliced = pass_slices(declarations, &keeping);
    declarations.par_iter_mut().for_each(|declaration| {
        let GoDeclaration::Function { name, .. } = declaration else { return };
        let entry = keeping.functions.contains(name.as_str());
        let mut names = declaration.all_names();
        let GoDeclaration::Function { parameters, body, .. } = declaration else { unreachable!() };
        if entry {
            hoist_parameters(parameters, body, &sliced, &mut names);
        }
        hoist_in_loops(body, &keeping, &sliced, &mut names);
    });
}

/// The helpers declared beside the program's functions, such as data constructors and the
/// `Just` of a Maybe, that cannot change an array's header.
pub(super) fn keeping_helpers(
    helpers: &mut [GoDeclaration],
    effects: &Effects,
) -> FxHashSet<String> {
    Keeping::of(helpers, effects, &FxHashSet::default()).functions
}

/// The functions that cannot change an array's header.
pub(super) struct Keeping<'e> {
    functions: FxHashSet<String>,
    declared: FxHashSet<String>,
    effects: &'e Effects,
    /// The helpers declared beside the program's functions, such as the constructors of its
    /// data types, that cannot change a header either.
    helpers: &'e FxHashSet<String>,
}

impl<'e> Keeping<'e> {
    pub(super) fn of(
        declarations: &mut [GoDeclaration],
        effects: &'e Effects,
        helpers: &'e FxHashSet<String>,
    ) -> Keeping<'e> {
        let declared = declarations.iter().filter_map(|declaration| match declaration {
            GoDeclaration::Function { name, .. } => Some(name.clone()),
            _ => None,
        });
        let declared: FxHashSet<String> = declared.collect();
        let functions = declared.clone();
        let mut keeping = Keeping { functions, declared, effects, helpers };
        // Each function on its own, as if every function it calls kept headers.
        let own = declarations.par_iter_mut().filter_map(|declaration| {
            let GoDeclaration::Function { name, body, .. } = declaration else { return None };
            let callees = keeping.declared_callees(body);
            Some((name.clone(), keeping.keeps(body), callees))
        });
        let own: Vec<(String, bool, Vec<String>)> = own.collect();
        let mut callers: FxHashMap<&str, Vec<&str>> = FxHashMap::default();
        for (name, _, callees) in &own {
            for callee in callees {
                callers.entry(callee.as_str()).or_default().push(name.as_str());
            }
        }
        // A function that calls one that changes a header may change it too.
        let changing = own.iter().filter(|(_, keeps, _)| !keeps);
        let mut changing: Vec<&str> = changing.map(|(name, _, _)| name.as_str()).collect();
        changing.retain(|name| keeping.functions.remove(*name));
        while let Some(name) = changing.pop() {
            for &caller in callers.get(name).into_iter().flatten() {
                if keeping.functions.remove(caller) {
                    changing.push(caller);
                }
            }
        }
        keeping
    }

    /// The functions of the program that the statements call, as [`Self::keeps`] finds them.
    fn declared_callees(&self, body: &mut [GoStatement]) -> Vec<String> {
        let mut callees = vec![];
        for statement in body.iter_mut() {
            go_traversal::each_expression_in_statement(statement, |expression| {
                if let GoExpression::Call { function, .. } = expression
                    && let Some(name) = called_name(function)
                    && self.declared.contains(name)
                {
                    callees.push(name.to_string());
                }
            });
        }
        callees
    }

    /// Whether the statements cannot change an array's header.
    pub(super) fn keeps(&self, body: &mut [GoStatement]) -> bool {
        let mut keeps = !writes_through_pointer(body);
        for statement in body.iter_mut() {
            keeps &= !matches!(statement, GoStatement::Defer(_));
            go_traversal::each_expression_in_statement(statement, |expression| {
                if let GoExpression::Call { function, .. } = expression {
                    keeps &= self.keeps_call(function);
                }
            });
        }
        keeps
    }

    /// Whether a call of `function` runs no effect.
    fn keeps_call(&self, function: &GoExpression) -> bool {
        match function {
            GoExpression::Identifier(name) if self.declared.contains(name.as_str()) => {
                self.functions.contains(name.as_str())
            }
            GoExpression::Identifier(name) => {
                function.is_one_of(BUILTINS) || self.helpers.contains(name.as_str())
            }
            GoExpression::Qualified { package, name } => {
                !self.effects.contains(&(package.clone(), name.clone()))
            }
            GoExpression::Instantiation { function, .. } => self.keeps_call(function),
            // A function value: an effect thunk, or a callback that may perform one.
            _ => false,
        }
    }
}

/// The name a call calls by: `f`, or `f[T]`.
fn called_name(function: &GoExpression) -> Option<&str> {
    match function {
        GoExpression::Identifier(name) => Some(name),
        GoExpression::Instantiation { function, .. } => called_name(function),
        _ => None,
    }
}

/// The parameters, by position, that each function takes as a slice.
type Sliced = FxHashMap<String, Vec<bool>>;

fn pass_slices(declarations: &mut [GoDeclaration], keeping: &Keeping<'_>) -> Sliced {
    let values = used_as_values(declarations);
    let mut sliced: Sliced = FxHashMap::default();
    loop {
        let mut changed = vec![];
        for declaration in declarations.iter_mut() {
            let GoDeclaration::Function { name, parameters, body, .. } = declaration else {
                continue;
            };
            if !keeping.functions.contains(name.as_str()) || values.contains(name.as_str()) {
                continue;
            }
            let arity = parameters.len();
            for (position, (parameter, type_)) in parameters.iter().enumerate() {
                let GoType::Pointer(inner) = type_ else { continue };
                let own = Some((name.as_str(), position));
                if matches!(**inner, GoType::Slice(_))
                    && only_indexed(body, parameter, &sliced, own)
                {
                    changed.push((name.clone(), position, arity));
                }
            }
        }
        if changed.is_empty() {
            return sliced;
        }
        for (name, position, arity) in &changed {
            let positions = sliced.entry(name.clone()).or_insert_with(|| vec![false; *arity]);
            positions[*position] = true;
        }
        let mut newly: FxHashMap<&str, Vec<usize>> = FxHashMap::default();
        for (name, position, _) in &changed {
            newly.entry(name.as_str()).or_default().push(*position);
        }
        for declaration in declarations.iter_mut() {
            go_traversal::each_expression_in_declaration(declaration, |expression| {
                if let GoExpression::Call { function, arguments } = expression
                    && let GoExpression::Identifier(callee) = &**function
                    && let Some(positions) = newly.get(callee.as_str())
                {
                    for position in positions {
                        let argument = std::mem::replace(
                            &mut arguments[*position],
                            GoExpression::Boolean(false),
                        );
                        arguments[*position] = match argument {
                            GoExpression::Address(inner) => *inner,
                            argument => dereference(argument),
                        };
                    }
                }
            });
        }
        for declaration in declarations.iter_mut() {
            let GoDeclaration::Function { name, parameters, body, .. } = declaration else {
                continue;
            };
            let Some(positions) = newly.get(name.as_str()) else { continue };
            for position in positions {
                let (parameter, type_) = &mut parameters[*position];
                let GoType::Pointer(inner) = type_ else { unreachable!("a sliced pointer") };
                *type_ = (**inner).clone();
                replace_dereferences(body, parameter, parameter);
            }
        }
    }
}

/// The functions some code refers to other than by calling them.
fn used_as_values(declarations: &mut [GoDeclaration]) -> FxHashSet<String> {
    struct Values(FxHashSet<String>);
    impl Walk for Values {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Call { function, arguments } => {
                    if !matches!(&**function, GoExpression::Identifier(_)) {
                        self.expression(function);
                    }
                    arguments.iter_mut().for_each(|argument| self.expression(argument));
                }
                GoExpression::Identifier(name) => {
                    self.0.insert(name.clone());
                }
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let mut values = Values(FxHashSet::default());
    for declaration in declarations.iter_mut() {
        go_traversal::declaration(&mut values, declaration);
    }
    values.0
}

/// Whether the code uses `array` only to index, measure, or hand its slice to
/// a function that takes the slice.
/// `own` is the function and position the array is a parameter of, whose
/// recursive calls pass it on as it is.
fn only_indexed(
    body: &mut [GoStatement],
    array: &str,
    sliced: &Sliced,
    own: Option<(&str, usize)>,
) -> bool {
    struct Uses<'a> {
        array: &'a str,
        sliced: &'a Sliced,
        own: Option<(&'a str, usize)>,
        indexed: usize,
        other: bool,
    }
    impl Walk for Uses<'_> {
        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                GoExpression::Index { value: base, index } if is_dereference(base, self.array) => {
                    self.indexed += 1;
                    self.expression(index);
                }
                GoExpression::Call { function, arguments } => {
                    let positions = match &**function {
                        _ if function.is_one_of(&[GoBuiltin::Len, GoBuiltin::Cap]) => {
                            Some(vec![true; arguments.len()])
                        }
                        GoExpression::Identifier(name) => self.sliced.get(name.as_str()).cloned(),
                        _ => None,
                    };
                    let callee = match &**function {
                        GoExpression::Identifier(name) => Some(name.clone()),
                        _ => None,
                    };
                    self.expression(function);
                    for (position, argument) in arguments.iter_mut().enumerate() {
                        let takes_slice = positions
                            .as_ref()
                            .is_some_and(|positions| positions.get(position) == Some(&true));
                        let passed_on = self.own.is_some_and(|(own, own_position)| {
                            callee.as_deref() == Some(own) && position == own_position
                        }) && matches!(argument, GoExpression::Identifier(name) if name == self.array);
                        if takes_slice && is_dereference(argument, self.array) || passed_on {
                            self.indexed += 1;
                        } else {
                            self.expression(argument);
                        }
                    }
                }
                GoExpression::Identifier(name) if name == self.array => self.other = true,
                GoExpression::Function { .. } => {
                    let mut inner = Uses { indexed: 0, other: false, ..*self };
                    go_traversal::expression(&mut inner, value);
                    self.other |= inner.other || inner.indexed > 0;
                }
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let mut uses = Uses { array, sliced, own, indexed: 0, other: false };
    body.iter_mut().for_each(|statement| uses.statement(statement));
    !uses.other && uses.indexed > 0
}

/// Reads each array parameter that the function only indexes once, on entry.
fn hoist_parameters(
    parameters: &[(String, GoType)],
    body: &mut Vec<GoStatement>,
    sliced: &Sliced,
    names: &mut FxHashSet<String>,
) {
    let mut hoisted = vec![];
    for (array, type_) in parameters {
        let GoType::Pointer(inner) = type_ else { continue };
        if !matches!(**inner, GoType::Slice(_)) || dereferences(body, array) < 2 {
            continue;
        }
        if !only_indexed(body, array, sliced, None) {
            continue;
        }
        hoisted.push(hoist(body, array, names));
    }
    body.splice(0..0, hoisted);
}

/// Before each outermost loop that cannot change a header, reads once each
/// array the loop only indexes.
fn hoist_in_loops(
    block: &mut Vec<GoStatement>,
    keeping: &Keeping<'_>,
    sliced: &Sliced,
    names: &mut FxHashSet<String>,
) {
    let mut position = 0;
    while position < block.len() {
        let statement = &mut block[position];
        if is_loop(statement) && keeping.keeps(std::slice::from_mut(statement)) {
            let arrays = dereferenced(statement).into_iter().filter(|array| {
                !binds(statement, array)
                    && only_indexed(std::slice::from_mut(statement), array, sliced, None)
            });
            let arrays: Vec<String> = arrays.collect();
            let hoisted: Vec<GoStatement> = arrays
                .iter()
                .map(|array| hoist(std::slice::from_mut(statement), array, names))
                .collect();
            let count = hoisted.len();
            block.splice(position..position, hoisted);
            position += count + 1;
            continue;
        }
        each_nested_block(statement, |nested| hoist_in_loops(nested, keeping, sliced, names));
        position += 1;
    }
}

fn hoist(body: &mut [GoStatement], array: &str, names: &mut FxHashSet<String>) -> GoStatement {
    let elements = fresh("elements", names);
    replace_dereferences(body, array, &elements);
    let read = dereference(GoExpression::Identifier(array.to_string()));
    GoStatement::Define { names: vec![elements], values: vec![read] }
}

fn is_loop(statement: &GoStatement) -> bool {
    matches!(
        statement,
        GoStatement::Range { .. }
            | GoStatement::Counting { .. }
            | GoStatement::CountingDown { .. }
            | GoStatement::Loop(_)
            | GoStatement::LabeledLoop { .. }
    )
}

fn each_nested_block(statement: &mut GoStatement, mut visit: impl FnMut(&mut Vec<GoStatement>)) {
    match statement {
        GoStatement::If { then, otherwise, .. } => {
            visit(then);
            visit(otherwise);
        }
        GoStatement::Switch { cases, default, .. } => {
            cases.iter_mut().for_each(|case| visit(&mut case.body));
            if let Some(default) = default {
                visit(&mut default.body);
            }
        }
        GoStatement::IfAssert { then: body, .. }
        | GoStatement::Range { body, .. }
        | GoStatement::Counting { body, .. }
        | GoStatement::CountingDown { body, .. }
        | GoStatement::Loop(body)
        | GoStatement::LabeledLoop { body, .. } => visit(body),
        _ => {}
    }
}

/// The names the statement dereferences.
fn dereferenced(statement: &mut GoStatement) -> Vec<String> {
    let mut found = vec![];
    go_traversal::each_expression_in_statement(statement, |expression| {
        if let GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand } = expression
            && let GoExpression::Identifier(name) = &**operand
            && !found.contains(name)
        {
            found.push(name.clone());
        }
    });
    found
}

/// Whether the statement binds `name` itself, so that it is not one value
/// throughout.
fn binds(statement: &mut GoStatement, name: &str) -> bool {
    let mut found = false;
    let mut binder = |bound: &str| found |= bound == name;
    struct Binders<'a, F: FnMut(&str)>(&'a mut F);
    impl<F: FnMut(&str)> Walk for Binders<'_, F> {
        fn statement(&mut self, statement: &mut GoStatement) {
            match statement {
                GoStatement::Define { names, .. } => names.iter().for_each(|name| (self.0)(name)),
                GoStatement::Variable { name, .. } | GoStatement::IfAssert { name, .. } => {
                    (self.0)(name)
                }
                GoStatement::Assign { targets, .. } => {
                    for target in targets.iter() {
                        if let GoExpression::Identifier(name) = target {
                            (self.0)(name);
                        }
                    }
                }
                GoStatement::Range { index, element, .. } => {
                    index.iter().for_each(|index| (self.0)(index));
                    (self.0)(element);
                }
                GoStatement::Counting { variable, .. }
                | GoStatement::CountingDown { variable, .. } => (self.0)(variable),
                _ => {}
            }
            go_traversal::statement(self, statement);
        }
    }
    Binders(&mut binder).statement(statement);
    found
}

/// `index >= 0 && int(index) < len(elements)`, or its upper half alone.
pub(super) fn is_bounds_test(test: &GoExpression) -> bool {
    let below = |value: &GoExpression| {
        matches!(value, GoExpression::Binary { operator: GoBinaryOperator::LessThan, right, .. }
            if matches!(&**right, GoExpression::Call { function, .. }
                if function.is_builtin(GoBuiltin::Len)))
    };
    match test {
        GoExpression::Binary { operator: GoBinaryOperator::LogicalAnd, left, right } => {
            matches!(
                &**left,
                GoExpression::Binary { operator: GoBinaryOperator::GreaterThanOrEqual, .. }
            ) && below(right)
        }
        test => below(test),
    }
}

/// The local an assignment changes: itself or one of its fields. Writing an
/// element through a slice leaves the slice, and so its length, as it was.
pub(super) fn assigned_root(target: &GoExpression) -> Option<&str> {
    match target {
        GoExpression::Identifier(name) => Some(name),
        GoExpression::Field { value, .. } => assigned_root(value),
        _ => None,
    }
}

pub(super) fn reads(value: &GoExpression) -> FxHashSet<String> {
    let mut found = FxHashSet::default();
    go_traversal::each_expression_in_statement(
        &mut GoStatement::Expression(value.clone()),
        |expression| {
            if let GoExpression::Identifier(name) = expression {
                found.insert(name.clone());
            }
        },
    );
    found
}

/// Whether the function assigns a whole pointed-to value, as a push does.
fn writes_through_pointer(body: &mut [GoStatement]) -> bool {
    struct Writes(bool);
    impl Walk for Writes {
        fn statement(&mut self, statement: &mut GoStatement) {
            if let GoStatement::Assign { targets, .. } = statement {
                self.0 |= targets.iter().any(|target| {
                    matches!(
                        target,
                        GoExpression::Unary { operator: GoUnaryOperator::Dereference, .. }
                    )
                });
            }
            go_traversal::statement(self, statement);
        }
    }
    let mut writes = Writes(false);
    body.iter_mut().for_each(|statement| writes.statement(statement));
    writes.0
}

/// How often the function dereferences `array` to read or write its elements
/// or length: zero when it uses the pointer any other way.
fn dereferences(body: &mut Vec<GoStatement>, array: &str) -> usize {
    struct Count<'a> {
        array: &'a str,
        dereferences: usize,
        other: bool,
    }
    impl Walk for Count<'_> {
        fn statement(&mut self, statement: &mut GoStatement) {
            if let GoStatement::Assign { targets, .. } = statement
                && targets.iter().any(|target| is_dereference(target, self.array))
            {
                self.other = true;
            }
            go_traversal::statement(self, statement);
        }

        fn expression(&mut self, value: &mut GoExpression) {
            match value {
                _ if is_dereference(value, self.array) => self.dereferences += 1,
                GoExpression::Identifier(name) if name == self.array => self.other = true,
                _ => go_traversal::expression(self, value),
            }
        }
    }
    let mut count = Count { array, dereferences: 0, other: false };
    count.block(body);
    if count.other { 0 } else { count.dereferences }
}

fn replace_dereferences(body: &mut [GoStatement], array: &str, elements: &str) {
    for statement in body {
        go_traversal::each_expression_in_statement(statement, |expression| {
            if is_dereference(expression, array) {
                *expression = GoExpression::Identifier(elements.to_string());
            }
        });
    }
}

fn is_dereference(value: &GoExpression, array: &str) -> bool {
    matches!(value, GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand }
        if matches!(&**operand, GoExpression::Identifier(name) if name == array))
}

fn dereference(value: GoExpression) -> GoExpression {
    GoExpression::Unary { operator: GoUnaryOperator::Dereference, operand: Box::new(value) }
}

pub(super) fn fresh(base: &str, names: &mut FxHashSet<String>) -> String {
    let mut candidate = format!("{base}{NUMBERED}");
    let mut counter = 2;
    while names.contains(&candidate) {
        candidate = format!("{base}{NUMBERED}{counter}");
        counter += 1;
    }
    names.insert(candidate.clone());
    candidate
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::GoPackage;

    fn identifier(name: &str) -> GoExpression {
        GoExpression::Identifier(name.into())
    }

    fn prim_call(name: &str, argument: GoExpression) -> GoExpression {
        let function = GoExpression::qualified(GoPackage::Prim, name);
        GoExpression::Call { function: Box::new(function), arguments: vec![argument] }
    }

    /// `func f(xs *[]float64) { for i := 0; i < 3; i++ { (*xs)[i] = <prim>((*xs)[i]) } }`
    fn indexing_loop(runtime: &str) -> GoDeclaration {
        let element = GoExpression::Index {
            value: Box::new(dereference(identifier("xs"))),
            index: Box::new(identifier("i")),
        };
        let store = GoStatement::Assign {
            targets: vec![element.clone()],
            values: vec![prim_call(runtime, element)],
        };
        let counting = GoStatement::Counting {
            variable: "i".into(),
            start: GoExpression::Integer(0),
            end: GoExpression::Integer(3),
            body: vec![store],
        };
        GoDeclaration::Function {
            name: "f".into(),
            parameters: vec![(
                "xs".into(),
                GoType::Pointer(Box::new(GoType::Slice(Box::new(GoType::Float64)))),
            )],
            result: None,
            body: vec![counting],
        }
    }

    fn rendered(runtime: &str, effects: &Effects) -> String {
        let mut declarations = vec![indexing_loop(runtime)];
        read_headers_once(&mut declarations, effects, &FxHashSet::default());
        declarations[0].render()
    }

    #[test]
    fn a_runtime_helper_of_a_pure_operation_keeps_the_slice() {
        let rendered = rendered("CompareString", &Effects::default());
        assert!(rendered.contains("func f(xs []float64)"), "{rendered}");
    }

    #[test]
    fn a_performed_runtime_function_with_a_pure_looking_name_changes_the_slice() {
        let effects = Effects::from_iter([(
            GoQualifier::Package(GoPackage::Prim),
            "NumberPushAll".to_string(),
        )]);
        let rendered = rendered("NumberPushAll", &effects);
        assert!(rendered.contains("func f(xs *[]float64)"), "{rendered}");
        assert!(!rendered.contains("elements"), "{rendered}");
    }
}
