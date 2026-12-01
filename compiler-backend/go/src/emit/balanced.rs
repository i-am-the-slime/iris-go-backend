//! A red-black tree that a loop builds from empty by Okasaki's insertion, inserted into in place
//! with a path down the tree, and left as soon as nothing above changes.
//!
//! Okasaki's insert rebuilds every node on the path from the root to the new leaf and rebalances
//! each, recursing back up the whole path:
//!
//! ```purescript
//! balance B (T R (T R a x b) y c) z d = T R (T B a x b) y (T B c z d)   -- and three more
//! balance color a x b = T color a x b
//! ins x E = T R E x E
//! ins x (T color a y b) | x < y = balance color (ins x a) y b
//!                       | x > y = balance color a y (ins x b)
//!                       | otherwise = T color a y b
//! insert x s = makeBlack (ins x s)
//! ```
//!
//! In a tree with no red node under a red one, a rotation happens only where the path just
//! made one, and a node that neither rotates nor turns a red child under a red parent leaves
//! everything above it as it was. So once a loop builds a tree from empty by nothing but
//! `insert`, every tree it holds is such a tree, and the insertion can walk down once, hang the
//! new red leaf, and walk back up only while a rotation or a red pair calls for it, changing the
//! nodes it passes in place: the loop owns them.
//!
//! The functions are recognized by what they do, not how they are written. The rebalancing
//! function must answer exactly what Okasaki's does on every tree two levels deep, which it is
//! run on symbolically ([`Evaluation`]): any data type of a leaf and a node of two subtrees, a
//! two-constructor colour and further fields qualifies, under any names and in any field order.
//! The insertion must descend by comparing an Int or Char key field, rebalance the side it
//! descended, and leave a node whose key it finds as it was or with the inserted fields; the
//! normalization must blacken the root. A loop qualifies when it starts from the leaf and hands
//! its tree to nothing but the normalized insertion and its own answer. Such a loop gets a
//! variant whose insertion is [`Shape`]'s Go ([`super::balanced_emission`]), which the calls of
//! the loop that pass it the leaf call instead.
//!
//! This follows gopurs's BalancedLoop (see iris-go's THIRD_PARTY_NOTICES), which proves the
//! same of the same functions by a tree automaton.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use crate::context::Context;
use crate::foreign::{Comparison, Foreign, Operator};
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{
    Alternative, Expression, ExpressionKind, Function, FunctionId, Guard, Guarded, Literal, Local,
    LocalId, Pattern, PatternKind, Program,
};
use crate::monotype::{DataType, Monotype, MonotypeId, Monotypes};

/// A red-black tree type and the fields its fast insertion reads.
#[derive(Clone, Debug)]
pub(crate) struct Shape {
    pub(crate) tree: DataType,
    pub(crate) leaf: usize,
    pub(crate) node: usize,
    pub(crate) colour: DataType,
    pub(crate) red: usize,
    pub(crate) black: usize,
    /// The positions among the node's fields of its colour and its two subtrees.
    pub(crate) colour_field: usize,
    pub(crate) left: usize,
    pub(crate) right: usize,
    /// The positions of the node's other fields, in order.
    pub(crate) scalars: Vec<usize>,
    /// Which of the scalars is the key the insertion compares.
    pub(crate) key: usize,
    /// For each scalar, whether a node whose key the insertion finds takes the inserted value.
    pub(crate) replaced: Vec<bool>,
}

/// The fast insertions the program calls, by the name of the function that stands for each:
/// its body is the normalized insertion, for every pass before the Go, which writes it by hand.
pub(crate) type FastInserts = FxHashMap<SmolStr, Shape>;

/// Gives every loop that builds a red-black tree from empty by insertion a variant whose
/// insertion changes the tree in place, and makes the calls that start it from empty call it.
pub(super) fn insert_in_place<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    context: &mut Context<'_, Q>,
) -> FastInserts
where
    Q: checking::ExternalQueries,
{
    let mut fast = FastInserts::default();
    for family in families(program, monotypes, context) {
        let Some(builders) = builders(program, monotypes, &family) else { continue };
        let insert_name = SmolStr::new(format!("{}Balanced", program.function(family.ins).name));
        let shape = family.shape.clone();
        let mut made = false;
        for builder in builders {
            made |= add_fast_builder(program, &family, &builder, &insert_name);
        }
        if made {
            fast.insert(insert_name, shape);
        }
    }
    fast
}

/// A tree type with its rebalancing and insertion functions.
struct Family {
    shape: Shape,
    tree_monotype: MonotypeId,
    balance: FunctionId,
    ins: FunctionId,
    /// The position of the tree among the insertion's parameters.
    ins_tree: usize,
}

fn families<Q>(
    program: &Program,
    monotypes: &mut Monotypes,
    context: &mut Context<'_, Q>,
) -> Vec<Family>
where
    Q: checking::ExternalQueries,
{
    let mut trees: Vec<(MonotypeId, DataType)> = vec![];
    for function in &program.functions {
        if let Monotype::Data(data) = monotypes.get(function.result).clone()
            && !trees.iter().any(|(_, known)| *known == data)
        {
            trees.push((function.result, data));
        }
    }
    let mut families = vec![];
    for (tree_monotype, tree) in trees {
        let Some(layout) = tree_layout(monotypes, context, &tree) else { continue };
        for (balance, function) in program.functions.iter().enumerate() {
            let balance = FunctionId(balance as u32);
            if function.result != tree_monotype
                || function.parameters.len() != layout.fields.len()
                || !function.parameters.iter().zip(&layout.fields).all(|(parameter, field)| {
                    same_type(monotypes, parameter.monotype, *field, &tree)
                })
            {
                continue;
            }
            let Some(shape) = rebalances(function, &layout, &tree) else { continue };
            for (ins, candidate) in program.functions.iter().enumerate() {
                let ins = FunctionId(ins as u32);
                if candidate.result != tree_monotype || ins == balance {
                    continue;
                }
                if let Some((shape, ins_tree)) =
                    inserts(candidate, ins, balance, &shape, monotypes, &tree)
                {
                    families.push(Family { shape, tree_monotype, balance, ins, ins_tree });
                }
            }
        }
    }
    families
}

/// The constructors and field types of a tree type of a leaf and a node of a colour, two
/// subtrees and further fields.
struct TreeLayout {
    leaf: usize,
    node: usize,
    fields: Vec<MonotypeId>,
    colour: DataType,
    colour_field: usize,
    left: usize,
    right: usize,
    scalars: Vec<usize>,
}

fn tree_layout<Q>(
    monotypes: &mut Monotypes,
    context: &mut Context<'_, Q>,
    tree: &DataType,
) -> Option<TreeLayout>
where
    Q: checking::ExternalQueries,
{
    let constructors = monotypes.constructors(context, tree).ok()?;
    let [first, second] = &constructors[..] else { return None };
    let (leaf, node, fields) = match (first.fields.is_empty(), second.fields.is_empty()) {
        (true, false) => (0, 1, second.fields.clone()),
        (false, true) => (1, 0, first.fields.clone()),
        _ => return None,
    };
    let subtrees: Vec<usize> =
        (0..fields.len()).filter(|&at| is_tree(monotypes, fields[at], tree)).collect();
    let [left, right] = subtrees[..] else { return None };
    let mut colour = None;
    let mut scalars = vec![];
    for (at, &field) in fields.iter().enumerate() {
        if at == left || at == right {
            continue;
        }
        if colour.is_none()
            && let Monotype::Data(data) = monotypes.get(field).clone()
            && let Ok(colours) = monotypes.constructors(context, &data)
            && colours.len() == 2
            && colours.iter().all(|constructor| constructor.fields.is_empty())
        {
            colour = Some((at, data));
            continue;
        }
        scalars.push(at);
    }
    let (colour_field, colour) = colour?;
    (!scalars.is_empty()).then_some(TreeLayout {
        leaf,
        node,
        fields,
        colour,
        colour_field,
        left,
        right,
        scalars,
    })
}

fn is_tree(monotypes: &Monotypes, monotype: MonotypeId, tree: &DataType) -> bool {
    matches!(monotypes.get(monotype), Monotype::Data(data) | Monotype::Recursive(data) if data == tree)
}

fn same_type(monotypes: &Monotypes, left: MonotypeId, right: MonotypeId, tree: &DataType) -> bool {
    left == right || is_tree(monotypes, left, tree) && is_tree(monotypes, right, tree)
}

/// A value the functions are run on: a tree, a colour, or a value nothing may look into.
#[derive(Clone, Debug, PartialEq)]
enum Value {
    Leaf,
    /// A node's fields in the node's order.
    Node(Vec<Value>),
    Colour(usize),
    Opaque(u32),
    Boolean(bool),
    /// A call of a program function, which is not run.
    Call(FunctionId, Vec<Value>),
}

/// How a comparison of two opaque values comes out, when one is asked.
#[derive(Clone, Copy, PartialEq)]
enum Order {
    Less,
    Equal,
    Greater,
}

/// The run of one body on symbolic values. A run fails where the body looks into an opaque
/// value, compares other than the key with the node's, or does what the run does not follow.
struct Evaluation<'e> {
    tree: &'e DataType,
    colour: &'e DataType,
    locals: FxHashMap<u32, Value>,
    /// The two opaque values a comparison may compare and how they compare.
    compared: Option<(u32, u32, Order)>,
    /// Whether the run compared them.
    asked: bool,
}

impl Evaluation<'_> {
    fn value(&mut self, expression: &Expression) -> Option<Value> {
        match &expression.kind {
            ExpressionKind::Local(id) => self.locals.get(&id.0).cloned(),
            ExpressionKind::Coerce(inner) => self.value(inner),
            ExpressionKind::Construct { data, constructor, arguments } => {
                let mut values = vec![];
                for argument in arguments {
                    values.push(self.value(argument)?);
                }
                if data == self.colour {
                    return Some(Value::Colour(*constructor));
                }
                if data != self.tree {
                    return None;
                }
                Some(if values.is_empty() { Value::Leaf } else { Value::Node(values) })
            }
            ExpressionKind::Apply { function, arguments } => {
                let ExpressionKind::Function(id) = function.kind else { return None };
                let mut values = vec![];
                for argument in arguments {
                    values.push(self.value(argument)?);
                }
                Some(Value::Call(id, values))
            }
            ExpressionKind::Let { bindings, body } => {
                for binding in bindings {
                    let value = self.value(&binding.value)?;
                    self.locals.insert(binding.local.id.0, value);
                }
                self.value(body)
            }
            ExpressionKind::If { condition, then, otherwise } => match self.value(condition)? {
                Value::Boolean(true) => self.value(then),
                Value::Boolean(false) => self.value(otherwise),
                _ => None,
            },
            ExpressionKind::Foreign { foreign, arguments } => self.comparison(foreign, arguments),
            ExpressionKind::Case { scrutinees, alternatives } => {
                let mut values = vec![];
                for scrutinee in scrutinees {
                    values.push(self.value(scrutinee)?);
                }
                self.alternatives(alternatives, &values)
            }
            ExpressionKind::Literal(Literal::Boolean(value)) => Some(Value::Boolean(*value)),
            _ => None,
        }
    }

    /// The answer of the first alternative whose patterns match and one of whose guards hold.
    fn alternatives(&mut self, alternatives: &[Alternative], values: &[Value]) -> Option<Value> {
        for alternative in alternatives {
            let mut bound = vec![];
            let mut matched = true;
            for (pattern, value) in alternative.patterns.iter().zip(values) {
                if !self.matches(pattern, value, &mut bound)? {
                    matched = false;
                    break;
                }
            }
            if !matched {
                continue;
            }
            for (id, value) in bound {
                self.locals.insert(id, value);
            }
            match &alternative.body {
                Guarded::Unconditional(body) => return self.value(body),
                Guarded::Guards(branches) => {
                    for branch in branches {
                        if self.guards_hold(&branch.guards)? {
                            return self.value(&branch.body);
                        }
                    }
                }
            }
        }
        None
    }

    fn guards_hold(&mut self, guards: &[Guard]) -> Option<bool> {
        for guard in guards {
            let holds = match guard {
                Guard::Boolean(condition) => match self.value(condition)? {
                    Value::Boolean(holds) => holds,
                    _ => return None,
                },
                Guard::Pattern { pattern, value } => {
                    let value = self.value(value)?;
                    let mut bound = vec![];
                    let holds = self.matches(pattern, &value, &mut bound)?;
                    for (id, value) in bound {
                        self.locals.insert(id, value);
                    }
                    holds
                }
            };
            if !holds {
                return Some(false);
            }
        }
        Some(true)
    }

    fn comparison(&mut self, foreign: &Foreign, arguments: &[Expression]) -> Option<Value> {
        let Foreign::Operator(Operator::Compare(comparison)) = foreign else { return None };
        let [left, right] = arguments else { return None };
        let (Value::Opaque(left), Value::Opaque(right)) = (self.value(left)?, self.value(right)?)
        else {
            return None;
        };
        let (key, other, order) = self.compared?;
        let order = match (left, right) {
            (left, right) if left == key && right == other => order,
            (left, right) if left == other && right == key => match order {
                Order::Less => Order::Greater,
                Order::Greater => Order::Less,
                Order::Equal => Order::Equal,
            },
            _ => return None,
        };
        self.asked = true;
        let answer = match comparison {
            Comparison::LessThan => order == Order::Less,
            Comparison::LessThanOrEqual => order != Order::Greater,
            Comparison::GreaterThan => order == Order::Greater,
            Comparison::GreaterThanOrEqual => order != Order::Less,
            Comparison::Equal => order == Order::Equal,
            Comparison::NotEqual => order != Order::Equal,
            _ => return None,
        };
        Some(Value::Boolean(answer))
    }

    /// Whether the value matches the pattern, binding its locals; none where the pattern looks
    /// into an opaque value.
    fn matches(
        &self,
        pattern: &Pattern,
        value: &Value,
        bound: &mut Vec<(u32, Value)>,
    ) -> Option<bool> {
        match &pattern.kind {
            PatternKind::Wildcard => Some(true),
            PatternKind::Variable(local) => {
                bound.push((local.id.0, value.clone()));
                Some(true)
            }
            PatternKind::Named { local, pattern } => {
                bound.push((local.id.0, value.clone()));
                self.matches(pattern, value, bound)
            }
            PatternKind::Constructor { data, constructor, arguments } => match value {
                Value::Colour(found) if data == self.colour => Some(found == constructor),
                Value::Leaf if data == self.tree => Some(arguments.is_empty()),
                Value::Node(fields) if data == self.tree => {
                    if arguments.len() != fields.len() {
                        return Some(false);
                    }
                    for (argument, field) in arguments.iter().zip(fields) {
                        if !self.matches(argument, field, bound)? {
                            return Some(false);
                        }
                    }
                    Some(true)
                }
                _ => None,
            },
            _ => None,
        }
    }
}

/// Fresh opaque values.
struct Opaques(u32);

impl Opaques {
    fn next(&mut self) -> Value {
        self.0 += 1;
        Value::Opaque(self.0)
    }
}

fn run(
    function: &Function,
    arguments: &[Value],
    layout: &TreeLayout,
    tree: &DataType,
    compared: Option<(u32, u32, Order)>,
) -> Option<(Value, bool)> {
    let mut evaluation = Evaluation {
        tree,
        colour: &layout.colour,
        locals: FxHashMap::default(),
        compared,
        asked: false,
    };
    for (parameter, argument) in function.parameters.iter().zip(arguments) {
        evaluation.locals.insert(parameter.id.0, argument.clone());
    }
    let value = evaluation.value(&function.body)?;
    Some((value, evaluation.asked))
}

/// The shape of the tree when the function rebalances as Okasaki's `balance` does, under one of
/// the two ways of telling red from black.
fn rebalances(function: &Function, layout: &TreeLayout, tree: &DataType) -> Option<Shape> {
    let width = layout.fields.len();
    let mut opaques = Opaques(0);
    let node = |opaques: &mut Opaques, colour: usize, left: Value, right: Value| {
        let mut fields = vec![Value::Leaf; width];
        fields[layout.colour_field] = Value::Colour(colour);
        fields[layout.left] = left;
        fields[layout.right] = right;
        for &scalar in &layout.scalars {
            fields[scalar] = opaques.next();
        }
        Value::Node(fields)
    };
    let mut grandchildren = vec![Value::Leaf];
    for colour in 0..2 {
        let (left, right) = (opaques.next(), opaques.next());
        grandchildren.push(node(&mut opaques, colour, left, right));
    }
    let mut children = vec![Value::Leaf];
    for colour in 0..2 {
        for left in &grandchildren {
            for right in &grandchildren {
                children.push(node(&mut opaques, colour, left.clone(), right.clone()));
            }
        }
    }
    'colours: for (red, black) in [(0, 1), (1, 0)] {
        for colour in 0..2 {
            for left in &children {
                for right in &children {
                    let Value::Node(arguments) =
                        node(&mut opaques, colour, left.clone(), right.clone())
                    else {
                        unreachable!("invariant violated: a node is no node")
                    };
                    let expected = okasaki(&arguments, layout, red, black);
                    let (answer, _) = run(function, &arguments, layout, tree, None)?;
                    if answer != expected {
                        continue 'colours;
                    }
                }
            }
        }
        return Some(Shape {
            tree: tree.clone(),
            leaf: layout.leaf,
            node: layout.node,
            colour: layout.colour.clone(),
            red,
            black,
            colour_field: layout.colour_field,
            left: layout.left,
            right: layout.right,
            scalars: layout.scalars.clone(),
            key: 0,
            replaced: vec![false; layout.scalars.len()],
        });
    }
    None
}

/// What Okasaki's `balance` answers of a node's fields.
fn okasaki(fields: &[Value], layout: &TreeLayout, red: usize, black: usize) -> Value {
    let part = |node: &Value, at: usize| match node {
        Value::Node(fields) => Some(fields[at].clone()),
        _ => None,
    };
    let is_red = |node: &Value| part(node, layout.colour_field) == Some(Value::Colour(red));
    let rebuilt = |colour: usize, left: Value, scalars: &Value, right: Value| {
        let Value::Node(mut fields) = scalars.clone() else {
            unreachable!("invariant violated: scalars of no node")
        };
        fields[layout.colour_field] = Value::Colour(colour);
        fields[layout.left] = left;
        fields[layout.right] = right;
        Value::Node(fields)
    };
    let this = Value::Node(fields.to_vec());
    let (left, right) = (&fields[layout.left], &fields[layout.right]);
    if fields[layout.colour_field] == Value::Colour(black) {
        // The four red pairs, in Okasaki's order: x, y and z are the nodes in key order.
        let left_left = part(left, layout.left).filter(|_| is_red(left));
        let left_right = part(left, layout.right).filter(|_| is_red(left));
        let right_left = part(right, layout.left).filter(|_| is_red(right));
        let right_right = part(right, layout.right).filter(|_| is_red(right));
        let at = |node: &Option<Value>, side: usize| part(node.as_ref()?, side);
        let rotated = |x: &Value, a, b, y: &Value, z: &Value, c, d| {
            let left = rebuilt(black, a, x, b);
            let right = rebuilt(black, c, z, d);
            rebuilt(red, left, y, right)
        };
        if let Some(x) = left_left.clone().filter(is_red) {
            let (a, b) = (at(&Some(x.clone()), layout.left), at(&Some(x.clone()), layout.right));
            let c = part(left, layout.right);
            if let (Some(a), Some(b), Some(c)) = (a, b, c) {
                return rotated(&x, a, b, left, &this, c, right.clone());
            }
        }
        if let Some(y) = left_right.clone().filter(is_red) {
            let a = part(left, layout.left);
            let (b, c) = (at(&Some(y.clone()), layout.left), at(&Some(y.clone()), layout.right));
            if let (Some(a), Some(b), Some(c)) = (a, b, c) {
                return rotated(left, a, b, &y, &this, c, right.clone());
            }
        }
        if let Some(y) = right_left.clone().filter(is_red) {
            let (b, c) = (at(&Some(y.clone()), layout.left), at(&Some(y.clone()), layout.right));
            let d = part(right, layout.right);
            if let (Some(b), Some(c), Some(d)) = (b, c, d) {
                return rotated(&this, left.clone(), b, &y, right, c, d);
            }
        }
        if let Some(z) = right_right.clone().filter(is_red) {
            let b = part(right, layout.left);
            let (c, d) = (at(&Some(z.clone()), layout.left), at(&Some(z.clone()), layout.right));
            if let (Some(b), Some(c), Some(d)) = (b, c, d) {
                return rotated(&this, left.clone(), b, right, &z, c, d);
            }
        }
    }
    this
}

/// The shape, with its key and what a found key keeps, and the position of the tree among the
/// parameters, when the function inserts as Okasaki's `ins` does with `balance`.
fn inserts(
    function: &Function,
    id: FunctionId,
    balance: FunctionId,
    shape: &Shape,
    monotypes: &Monotypes,
    tree: &DataType,
) -> Option<(Shape, usize)> {
    let layout = TreeLayout {
        leaf: shape.leaf,
        node: shape.node,
        fields: vec![],
        colour: shape.colour.clone(),
        colour_field: shape.colour_field,
        left: shape.left,
        right: shape.right,
        scalars: shape.scalars.clone(),
    };
    let tree_parameters: Vec<usize> = (0..function.parameters.len())
        .filter(|&at| is_tree(monotypes, function.parameters[at].monotype, tree))
        .collect();
    let [tree_at] = tree_parameters[..] else { return None };
    if function.parameters.len() != shape.scalars.len() + 1 {
        return None;
    }
    let width = 2 + 1 + shape.scalars.len();
    let mut opaques = Opaques(1000);
    let inserted: Vec<Value> = shape.scalars.iter().map(|_| opaques.next()).collect();
    let arguments = |subtree: Value| {
        let mut arguments = inserted.clone();
        arguments.insert(tree_at, subtree);
        arguments
    };
    let node = |colour: Value, left: Value, scalars: &[Value], right: Value| {
        let mut fields = vec![Value::Leaf; width];
        fields[shape.colour_field] = colour;
        fields[shape.left] = left;
        fields[shape.right] = right;
        for (&at, scalar) in shape.scalars.iter().zip(scalars) {
            fields[at] = scalar.clone();
        }
        Value::Node(fields)
    };
    // A new key makes a red leaf of the inserted fields.
    let (made, _) = run(function, &arguments(Value::Leaf), &layout, tree, None)?;
    if made != node(Value::Colour(shape.red), Value::Leaf, &inserted, Value::Leaf) {
        return None;
    }
    let (colour, left, right) = (opaques.next(), opaques.next(), opaques.next());
    let found: Vec<Value> = shape.scalars.iter().map(|_| opaques.next()).collect();
    let existing = node(colour.clone(), left.clone(), &found, right.clone());
    let mut shape = shape.clone();
    let mut keyed = None;
    for key in 0..shape.scalars.len() {
        let (Value::Opaque(mine), Value::Opaque(theirs)) = (&inserted[key], &found[key]) else {
            unreachable!("invariant violated: an inserted field is not opaque")
        };
        let mut answers = vec![];
        let mut asked = true;
        for order in [Order::Less, Order::Equal, Order::Greater] {
            let compared = Some((*mine, *theirs, order));
            let Some((answer, was_asked)) =
                run(function, &arguments(existing.clone()), &layout, tree, compared)
            else {
                answers.clear();
                break;
            };
            asked &= was_asked;
            answers.push(answer);
        }
        if answers.len() != 3 || !asked {
            continue;
        }
        let into = |subtree: Value| Value::Call(id, arguments(subtree));
        let below = node(colour.clone(), into(left.clone()), &found, right.clone());
        let above = node(colour.clone(), left.clone(), &found, into(right.clone()));
        let Value::Node(below) = below else { unreachable!("a node") };
        let Value::Node(above) = above else { unreachable!("a node") };
        if answers[0] != Value::Call(balance, below) || answers[2] != Value::Call(balance, above) {
            return None;
        }
        // A key it finds leaves the node, each field either as it was or as inserted.
        let Value::Node(kept) = &answers[1] else { return None };
        let mut replaced = vec![];
        for (index, &at) in shape.scalars.iter().enumerate() {
            match &kept[at] {
                value if *value == found[index] => replaced.push(false),
                // The key found equals the key inserted.
                value if *value == inserted[index] => replaced.push(index != key),
                _ => return None,
            }
        }
        let rest = [shape.colour_field, shape.left, shape.right];
        if rest.iter().any(|&at| kept[at] != node_field(&existing, at)) {
            return None;
        }
        keyed = Some((key, replaced));
        break;
    }
    let (key, replaced) = keyed?;
    // Go's `<` orders Ints and Chars as PureScript does, but not Strings.
    let key_parameter = if key < tree_at { key } else { key + 1 };
    let key_type = monotypes.get(function.parameters[key_parameter].monotype);
    if !matches!(key_type, Monotype::Int | Monotype::Char) {
        return None;
    }
    shape.key = key;
    shape.replaced = replaced;
    Some((shape, tree_at))
}

fn node_field(node: &Value, at: usize) -> Value {
    match node {
        Value::Node(fields) => fields[at].clone(),
        _ => unreachable!("invariant violated: a field of no node"),
    }
}

/// A loop that builds a tree by the family's insertion: the position of its tree parameter.
struct Builder {
    id: FunctionId,
    tree_at: usize,
}

/// The functions that hand their tree parameter to nothing but the normalized insertion, whose
/// result they pass to themselves in its place, and their own answer.
fn builders(program: &Program, monotypes: &Monotypes, family: &Family) -> Option<Vec<Builder>> {
    let mut builders = vec![];
    for (index, function) in program.functions.iter().enumerate() {
        let id = FunctionId(index as u32);
        if function.result != family.tree_monotype || id == family.ins || id == family.balance {
            continue;
        }
        let tree_parameters: Vec<usize> = (0..function.parameters.len())
            .filter(|&at| is_tree(monotypes, function.parameters[at].monotype, &family.shape.tree))
            .collect();
        let [tree_at] = tree_parameters[..] else { continue };
        let tree = function.parameters[tree_at].id;
        let mut walk = Handing { program, builder: id, tree_at, tree, family, steps: 0 };
        if walk.handed_on(&function.body, true) && walk.steps > 0 {
            builders.push(Builder { id, tree_at });
        }
    }
    (!builders.is_empty()).then_some(builders)
}

/// The check that a builder hands its tree to nothing but its normalized insertions.
struct Handing<'h> {
    program: &'h Program,
    builder: FunctionId,
    tree_at: usize,
    tree: LocalId,
    family: &'h Family,
    steps: usize,
}

impl Handing<'_> {
    fn mentions(&self, expression: &Expression) -> bool {
        mentions(expression, self.tree)
    }

    /// Whether the expression uses the tree only as its answer, in tail position, or in a
    /// normalized insertion that a call of the builder itself, in tail position, takes as its
    /// tree; counting those insertions.
    fn handed_on(&mut self, expression: &Expression, tail: bool) -> bool {
        if !self.mentions(expression) {
            return true;
        }
        match &expression.kind {
            ExpressionKind::Local(_) => tail,
            ExpressionKind::Let { bindings, body } => {
                bindings.iter().all(|binding| !self.mentions(&binding.value))
                    && self.handed_on(body, tail)
            }
            ExpressionKind::If { condition, then, otherwise } => {
                !self.mentions(condition)
                    && self.handed_on(then, tail)
                    && self.handed_on(otherwise, tail)
            }
            ExpressionKind::Case { scrutinees, alternatives } => {
                scrutinees.iter().all(|scrutinee| !self.mentions(scrutinee))
                    && alternatives.iter().all(|alternative| match &alternative.body {
                        Guarded::Unconditional(body) => self.handed_on(body, tail),
                        Guarded::Guards(branches) => branches.iter().all(|branch| {
                            branch.guards.iter().all(|guard| match guard {
                                Guard::Boolean(condition) => !self.mentions(condition),
                                Guard::Pattern { value, .. } => !self.mentions(value),
                            }) && self.handed_on(&branch.body, tail)
                        }),
                    })
            }
            ExpressionKind::Apply { function, arguments }
                if tail
                    && matches!(function.kind, ExpressionKind::Function(id) if id == self.builder)
                    && arguments.len() > self.tree_at =>
            {
                let mut handed = true;
                for (at, argument) in arguments.iter().enumerate() {
                    handed &= match at == self.tree_at {
                        true => {
                            let step =
                                step_of(self.program, argument, self.tree, self.family).is_some();
                            self.steps += usize::from(step);
                            step || matches!(argument.kind, ExpressionKind::Local(id) if id == self.tree)
                        }
                        false => !self.mentions(argument),
                    };
                }
                handed
            }
            _ => false,
        }
    }
}

fn mentions(expression: &Expression, local: LocalId) -> bool {
    let mut found = false;
    visit(expression, &mut |inner| {
        found |= matches!(inner.kind, ExpressionKind::Local(id) if id == local);
    });
    found
}

/// A normalized insertion of the tree: its arguments in the order of the insertion's
/// parameters, and, when it calls a function that normalizes, that function with the position
/// among the insertion's parameters of each of its own.
struct Step {
    arguments: Vec<Expression>,
    via: Option<Normalizer>,
}

/// A function that normalizes an insertion of its parameters, with the position among the
/// insertion's parameters of each of its own.
type Normalizer = (FunctionId, Vec<usize>);

/// The first normalized insertion of a builder, the form of the fast insertion's body, and
/// its type.
type FirstStep = ((Expression, Option<Normalizer>), MonotypeId);

/// The normalized insertion an expression is: `case ins k t of node -> node with the root
/// black; leaf -> leaf`, or a call of a function whose body is that of its parameters, as
/// `insert k t = makeBlack (ins k t)` is once makeBlack is inlined.
fn step_of(
    program: &Program,
    expression: &Expression,
    tree: LocalId,
    family: &Family,
) -> Option<Step> {
    let (arguments, via) = match &expression.kind {
        ExpressionKind::Case { .. } => (normalized(expression, family)?.to_vec(), None),
        ExpressionKind::Apply { function, arguments } => {
            let ExpressionKind::Function(id) = function.kind else { return None };
            let normalizer = program.function(id);
            if normalizer.parameters.len() != arguments.len() {
                return None;
            }
            let inserted = normalized(&normalizer.body, family)?;
            // The insertion's arguments must be the normalizer's parameters, each once.
            let mut positions = vec![usize::MAX; normalizer.parameters.len()];
            for (at, argument) in inserted.iter().enumerate() {
                let ExpressionKind::Local(local) = argument.kind else { return None };
                let parameter = normalizer.parameters.iter().position(|p| p.id == local)?;
                if positions[parameter] != usize::MAX {
                    return None;
                }
                positions[parameter] = at;
            }
            if positions.contains(&usize::MAX) {
                return None;
            }
            let mut ordered = vec![expression.clone(); arguments.len()];
            for (parameter, &at) in positions.iter().enumerate() {
                ordered[at] = arguments[parameter].clone();
            }
            (ordered, Some((id, positions)))
        }
        _ => return None,
    };
    let inserts_tree =
        arguments.iter().enumerate().all(|(at, argument)| match at == family.ins_tree {
            true => matches!(argument.kind, ExpressionKind::Local(id) if id == tree),
            false => !mentions(argument, tree),
        });
    inserts_tree.then_some(Step { arguments, via })
}

/// The insertion's arguments, when the expression is `case ins args of` a case that blackens a
/// node's root and keeps a leaf.
fn normalized<'e>(expression: &'e Expression, family: &Family) -> Option<&'e [Expression]> {
    let ExpressionKind::Case { scrutinees, alternatives } = &expression.kind else { return None };
    let [inserted] = &scrutinees[..] else { return None };
    let ExpressionKind::Apply { function, arguments } = &inserted.kind else { return None };
    if !matches!(function.kind, ExpressionKind::Function(id) if id == family.ins) {
        return None;
    }
    let shape = &family.shape;
    let mut evaluation = Evaluation {
        tree: &shape.tree,
        colour: &shape.colour,
        locals: FxHashMap::default(),
        compared: None,
        asked: false,
    };
    let mut opaques = Opaques(2000);
    let fields: Vec<Value> = (0..3 + shape.scalars.len()).map(|_| opaques.next()).collect();
    let mut blackened = fields.clone();
    blackened[shape.colour_field] = Value::Colour(shape.black);
    for (given, expected) in
        [(Value::Node(fields), Value::Node(blackened)), (Value::Leaf, Value::Leaf)]
    {
        if evaluation.alternatives(alternatives, &[given])? != expected {
            return None;
        }
    }
    Some(arguments)
}

/// Adds the builder's variant that inserts in place, and the function that stands for its
/// insertion, and makes the calls that start the builder from the leaf call the variant; whether
/// any call does.
fn add_fast_builder(
    program: &mut Program,
    family: &Family,
    builder: &Builder,
    insert_name: &SmolStr,
) -> bool {
    let leaf_call = |expression: &Expression| match &expression.kind {
        ExpressionKind::Apply { function, arguments } => {
            matches!(function.kind, ExpressionKind::Function(id) if id == builder.id)
                && arguments.get(builder.tree_at).is_some_and(|argument| is_leaf(argument, family))
        }
        _ => false,
    };
    let mut started = false;
    for function in &program.functions {
        visit(&function.body, &mut |expression| started |= leaf_call(expression));
    }
    if !started {
        return false;
    }
    let fast_builder = FunctionId(program.functions.len() as u32);
    let existing = program.functions.iter().position(|function| function.name == *insert_name);
    let fast_insert = FunctionId(existing.unwrap_or(program.functions.len() + 1) as u32);
    let original = program.function(builder.id).clone();
    let tree = original.parameters[builder.tree_at].id;
    let mut variant = original.clone();
    variant.name = SmolStr::new(format!("{}Balanced", original.name));
    let mut first = None;
    let mut retarget = Retarget {
        program,
        builder: builder.id,
        tree_at: builder.tree_at,
        fast_builder,
        fast_insert,
        tree,
        family,
        first: &mut first,
    };
    retarget.expression(&mut variant.body);
    let Some((step, result)) = first else { return false };
    program.functions.push(variant);
    if existing.is_none() {
        let ins = program.function(family.ins);
        let parameters: Vec<Local> = ins
            .parameters
            .iter()
            .enumerate()
            .map(|(at, parameter)| Local {
                id: LocalId((1 << 30) + at as u32),
                name: parameter.name.clone(),
                monotype: parameter.monotype,
            })
            .collect();
        let body = step_body(&step, &parameters, result);
        program.functions.push(Function {
            name: insert_name.clone(),
            origin: ins.origin,
            parameters,
            result,
            body,
            position: ins.position,
        });
    }
    for function in &mut program.functions {
        redirect(&mut function.body, &leaf_call, fast_builder);
    }
    true
}

/// The body of the function that stands for the fast insertion: the normalized insertion of its
/// parameters, `case ins params of ...` or `insert params`.
fn step_body(
    step: &(Expression, Option<Normalizer>),
    parameters: &[Local],
    result: MonotypeId,
) -> Expression {
    let (expression, via) = step;
    match via {
        Some((_, positions)) => {
            // The call of the normalizer, with its own type.
            let ExpressionKind::Apply { function, .. } = &expression.kind else {
                unreachable!("invariant violated: a normalizer's step is no call")
            };
            let function = function.as_ref().clone();
            let arguments = positions.iter().map(|&at| parameters[at].expression()).collect();
            Expression::new(
                ExpressionKind::Apply { function: Box::new(function), arguments },
                result,
            )
        }
        None => {
            let mut body = expression.clone();
            let ExpressionKind::Case { scrutinees, .. } = &mut body.kind else {
                unreachable!("invariant violated: a step is no case")
            };
            let ExpressionKind::Apply { arguments, .. } = &mut scrutinees[0].kind else {
                unreachable!("invariant violated: an insertion is no call")
            };
            for (argument, parameter) in arguments.iter_mut().zip(parameters) {
                *argument = parameter.expression();
            }
            body
        }
    }
}

/// Points the builder's calls of itself at its variant and its normalized insertions at the
/// fast insertion, keeping the first insertion for the fast insertion's body.
struct Retarget<'r> {
    program: &'r Program,
    builder: FunctionId,
    tree_at: usize,
    fast_builder: FunctionId,
    fast_insert: FunctionId,
    tree: LocalId,
    family: &'r Family,
    first: &'r mut Option<FirstStep>,
}

impl Retarget<'_> {
    fn expression(&mut self, expression: &mut Expression) {
        if let Some(step) = step_of(self.program, expression, self.tree, self.family) {
            let monotype = expression.monotype;
            if self.first.is_none() {
                *self.first = Some(((expression.clone(), step.via.clone()), monotype));
            }
            let function = Expression::new(ExpressionKind::Function(self.fast_insert), monotype);
            *expression = Expression::new(
                ExpressionKind::Apply { function: Box::new(function), arguments: step.arguments },
                monotype,
            );
            return;
        }
        // A call of the builder goes to its variant only with a tree the variant made, from the
        // leaf: its own, a normalized insertion of it, or the leaf.
        if let ExpressionKind::Apply { function, arguments } = &mut expression.kind
            && matches!(function.kind, ExpressionKind::Function(id) if id == self.builder)
        {
            let made_here = arguments.get(self.tree_at).is_some_and(|argument| {
                matches!(argument.kind, ExpressionKind::Local(id) if id == self.tree)
                    || is_leaf(argument, self.family)
                    || step_of(self.program, argument, self.tree, self.family).is_some()
            });
            if made_here {
                function.kind = ExpressionKind::Function(self.fast_builder);
            }
        }
        crate::monomorphic::traversal::for_each_child_mut(expression, &mut |child| {
            self.expression(child)
        });
    }
}

fn redirect(
    expression: &mut Expression,
    leaf_call: &dyn Fn(&Expression) -> bool,
    variant: FunctionId,
) {
    if leaf_call(expression)
        && let ExpressionKind::Apply { function, .. } = &mut expression.kind
    {
        function.kind = ExpressionKind::Function(variant);
    }
    crate::monomorphic::traversal::for_each_child_mut(expression, &mut |child| {
        redirect(child, leaf_call, variant)
    });
}

fn is_leaf(expression: &Expression, family: &Family) -> bool {
    matches!(
        &expression.kind,
        ExpressionKind::Construct { data, constructor, .. }
            if *data == family.shape.tree && *constructor == family.shape.leaf
    )
}
