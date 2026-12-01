//! The Go of an insertion into a red-black tree that a loop owns ([`super::balanced`]): down the
//! tree once to the new leaf, recording the path, then back up only while a rotation or a red
//! node under a red one calls for it, rotating with the nodes it passes:
//!
//! ```go
//! func insert(key int, tree *Tree) *Tree {
//!     var path [128]*Tree
//!     var lefts [128]bool
//!     depth := 0
//!     for node := tree; node != SharedTreeE; depth++ {
//!         // left or right by the key, or keep the node with the root black
//!     }
//!     child := &Tree{Colour: R, Left: SharedTreeE, Key: key, Right: SharedTreeE}
//!     for depth > 0 {
//!         // hang the child, rotate the parent; stop once nothing above changes
//!     }
//!     child.Colour = B
//!     return child
//! }
//! ```

use super::balanced::Shape;
use super::packages::Spelling;
use super::{Emitter, binary, field, identifier_expression};
use crate::error::GoResult;
use crate::monomorphic::Function;
use crate::monotype::Monotype;
use crate::syntax::{GoBinaryOperator, GoDeclaration, GoExpression, GoStatement, GoType};

/// The Go spellings the insertion is written with.
struct Spelled {
    leaf: GoExpression,
    red: GoExpression,
    black: GoExpression,
    colour: String,
    left: String,
    right: String,
}

impl Spelled {
    fn colour_of(&self, node: &str) -> GoExpression {
        field(identifier_expression(node), &self.colour)
    }

    fn is(&self, node: &str, colour: &GoExpression) -> GoExpression {
        binary(GoBinaryOperator::Equal, self.colour_of(node), colour.clone())
    }

    fn is_not(&self, node: &str, colour: &GoExpression) -> GoExpression {
        binary(GoBinaryOperator::NotEqual, self.colour_of(node), colour.clone())
    }

    /// `node != leaf && node.Colour == red`.
    fn red_node(&self, node: &str) -> GoExpression {
        let present =
            binary(GoBinaryOperator::NotEqual, identifier_expression(node), self.leaf.clone());
        binary(GoBinaryOperator::LogicalAnd, present, self.is(node, &self.red))
    }

    fn side(&self, node: &str, left: bool) -> GoExpression {
        let name = if left { &self.left } else { &self.right };
        field(identifier_expression(node), name)
    }
}

fn define(name: &str, value: GoExpression) -> GoStatement {
    GoStatement::Define { names: vec![name.into()], values: vec![value] }
}

fn assign(targets: Vec<GoExpression>, values: Vec<GoExpression>) -> GoStatement {
    GoStatement::Assign { targets, values }
}

fn returned(value: &str) -> GoStatement {
    GoStatement::Return(Some(identifier_expression(value)))
}

fn at(array: &str, index: &str) -> GoExpression {
    GoExpression::Index {
        value: Box::new(identifier_expression(array)),
        index: Box::new(identifier_expression(index)),
    }
}

impl<Q> Emitter<'_, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// The shape of the fast insertion the function stands for, by its name or that of the
    /// function it is a variant of.
    pub(super) fn fast_insert_of(&self, function: &Function) -> Option<Shape> {
        let name = function.name.as_str();
        let base = name.strip_suffix(super::reuse::REUSING).unwrap_or(name);
        self.fast_inserts.get(base).cloned()
    }

    /// `name(fields..., tree)` and the rebalancing it calls.
    pub(super) fn fast_insert(
        &mut self,
        name: &str,
        function: &Function,
        shape: &Shape,
    ) -> GoResult<Vec<GoDeclaration>> {
        let layout = self.data_layout(&shape.tree)?;
        let fields: Vec<String> =
            layout.constructors[shape.node].fields.iter().map(|(name, _)| name.clone()).collect();
        let tree_type = self.go_type(function.result)?;
        let leaf = self.construct(&shape.tree, shape.leaf, vec![])?;
        let spelled = Spelled {
            // The shared leaf, read once into a local.
            leaf: identifier_expression("leaf"),
            red: self.construct(&shape.colour, shape.red, vec![])?,
            black: self.construct(&shape.colour, shape.black, vec![])?,
            colour: fields[shape.colour_field].clone(),
            left: fields[shape.left].clone(),
            right: fields[shape.right].clone(),
        };
        let mut parameters = vec![];
        let mut scalars = vec![];
        for parameter in &function.parameters {
            let is_tree = matches!(
                self.monotypes.get(parameter.monotype),
                Monotype::Data(data) | Monotype::Recursive(data) if *data == shape.tree
            );
            let parameter_name = match is_tree {
                true => "tree".to_string(),
                false => {
                    scalars.push(format!("field{}", scalars.len()));
                    scalars[scalars.len() - 1].clone()
                }
            };
            parameters.push((parameter_name, self.go_type(parameter.monotype)?));
        }
        let mut made = vec![GoExpression::Integer(0); fields.len()];
        made[shape.colour_field] = spelled.red.clone();
        made[shape.left] = spelled.leaf.clone();
        made[shape.right] = spelled.leaf.clone();
        for (index, &position) in shape.scalars.iter().enumerate() {
            made[position] = identifier_expression(&scalars[index]);
        }
        // The new leaf comes from the caller's chunk ([`allocate_inserted_nodes_in_chunks`]).
        let made = match self.construct(&shape.tree, shape.node, made)? {
            GoExpression::Address(node) => {
                super::call(field(identifier_expression("cells"), "New"), vec![*node])
            }
            made => made,
        };
        if let GoType::Pointer(node) = &tree_type {
            self.fast_insert_nodes.insert(name.to_string(), (**node).clone());
        }
        let rebalance = self.global_name(Spelling::Base(format!("{name}Rebalance")));
        let key = identifier_expression(&scalars[shape.key]);
        let key_field = &fields[shape.scalars[shape.key]];
        let node_key = field(identifier_expression("node"), key_field);
        let blacken =
            |node: &str| assign(vec![spelled.colour_of(node)], vec![spelled.black.clone()]);
        let step = |left: bool| {
            vec![
                assign(vec![at("path", "depth")], vec![identifier_expression("node")]),
                assign(
                    vec![identifier_expression("depth")],
                    vec![binary(
                        GoBinaryOperator::Add,
                        identifier_expression("depth"),
                        GoExpression::Integer(1),
                    )],
                ),
                assign(vec![identifier_expression("node")], vec![spelled.side("node", left)]),
            ]
        };
        let mut found: Vec<GoStatement> = shape
            .scalars
            .iter()
            .enumerate()
            .filter(|&(index, _)| shape.replaced[index])
            .map(|(index, &position)| {
                let target = field(identifier_expression("node"), &fields[position]);
                assign(vec![target], vec![identifier_expression(&scalars[index])])
            })
            .collect();
        found.extend([blacken("tree"), returned("tree")]);
        let descend = GoStatement::Loop(vec![
            GoStatement::If {
                condition: binary(
                    GoBinaryOperator::Equal,
                    identifier_expression("node"),
                    spelled.leaf.clone(),
                ),
                then: vec![GoStatement::Break],
                otherwise: vec![],
            },
            GoStatement::If {
                condition: binary(GoBinaryOperator::LessThan, key.clone(), node_key.clone()),
                then: step(true),
                otherwise: vec![GoStatement::If {
                    condition: binary(GoBinaryOperator::GreaterThan, key.clone(), node_key),
                    then: step(false),
                    otherwise: found,
                }],
            },
        ]);
        let unchanged_above = binary(
            GoBinaryOperator::LogicalAnd,
            binary(
                GoBinaryOperator::Equal,
                identifier_expression("balanced"),
                identifier_expression("parent"),
            ),
            binary(
                GoBinaryOperator::LogicalOr,
                spelled.is_not("parent", &spelled.red),
                spelled.is_not("child", &spelled.red),
            ),
        );
        let ascend = GoStatement::Loop(vec![
            GoStatement::If {
                condition: binary(
                    GoBinaryOperator::Equal,
                    identifier_expression("depth"),
                    GoExpression::Integer(0),
                ),
                then: vec![GoStatement::Break],
                otherwise: vec![],
            },
            assign(
                vec![identifier_expression("depth")],
                vec![binary(
                    GoBinaryOperator::Subtract,
                    identifier_expression("depth"),
                    GoExpression::Integer(1),
                )],
            ),
            define("parent", at("path", "depth")),
            GoStatement::If {
                // The child hangs on the side its key went down.
                condition: binary(
                    GoBinaryOperator::LessThan,
                    key.clone(),
                    field(identifier_expression("parent"), key_field),
                ),
                then: vec![assign(
                    vec![spelled.side("parent", true)],
                    vec![identifier_expression("child")],
                )],
                otherwise: vec![assign(
                    vec![spelled.side("parent", false)],
                    vec![identifier_expression("child")],
                )],
            },
            // Only a black parent of a red child may rotate.
            define("balanced", identifier_expression("parent")),
            GoStatement::If {
                condition: binary(
                    GoBinaryOperator::LogicalAnd,
                    spelled.is("child", &spelled.red),
                    spelled.is("parent", &spelled.black),
                ),
                then: vec![assign(
                    vec![identifier_expression("balanced")],
                    vec![super::call(
                        identifier_expression(&rebalance),
                        vec![identifier_expression("parent")],
                    )],
                )],
                otherwise: vec![],
            },
            GoStatement::If {
                condition: unchanged_above,
                then: vec![blacken("tree"), returned("tree")],
                otherwise: vec![],
            },
            assign(vec![identifier_expression("child")], vec![identifier_expression("balanced")]),
        ]);
        let insert_body = vec![
            GoStatement::Variable {
                name: "path".into(),
                type_: GoType::Array(PATH, Box::new(tree_type.clone())),
                value: None,
            },
            define("depth", GoExpression::Integer(0)),
            define("leaf", leaf.clone()),
            define("node", identifier_expression("tree")),
            descend,
            define("child", made),
            ascend,
            blacken("child"),
            returned("child"),
        ];
        let mut rebalance_body = vec![define("leaf", leaf)];
        rebalance_body.extend(self.rebalance_body(&spelled, &tree_type));
        Ok(vec![
            GoDeclaration::Function {
                name: name.to_string(),
                parameters,
                result: Some(tree_type.clone()),
                body: insert_body,
            },
            GoDeclaration::Function {
                name: rebalance,
                parameters: vec![("z".into(), tree_type.clone())],
                result: Some(tree_type),
                body: rebalance_body,
            },
        ])
    }

    /// Okasaki's four rotations of a black node `z` with a red child that has a red child,
    /// reusing the three nodes: the one in the middle by key becomes the red root over the
    /// other two, black.
    fn rebalance_body(&self, spelled: &Spelled, tree_type: &GoType) -> Vec<GoStatement> {
        let side = |node: &str, left: bool| spelled.side(node, left);
        let id = identifier_expression;
        let black = || spelled.black.clone();
        // The red pair under `z` on `outer`, then on `inner` under that.
        let rotation = |outer: bool, inner: bool| {
            let statements = match (outer, inner) {
                // The red child is the middle node.
                (true, true) | (false, false) => {
                    let (middle, far, near) = ("y", "x", "z");
                    vec![
                        assign(vec![side(near, outer)], vec![side(middle, !outer)]),
                        assign(
                            vec![spelled.colour_of(far), spelled.colour_of(near)],
                            vec![black(), black()],
                        ),
                        assign(
                            vec![side(middle, outer), side(middle, !outer)],
                            vec![id(far), id(near)],
                        ),
                        returned(middle),
                    ]
                }
                // The red grandchild is the middle node.
                _ => vec![
                    assign(
                        vec![side("y", inner), side("z", outer)],
                        vec![side("x", !inner), side("x", inner)],
                    ),
                    assign(
                        vec![spelled.colour_of("y"), spelled.colour_of("z")],
                        vec![black(), black()],
                    ),
                    assign(
                        vec![side("x", true), side("x", false)],
                        vec![id(low_of(outer)), id(high_of(outer))],
                    ),
                    returned("x"),
                ],
            };
            vec![
                assign(vec![id("x")], vec![side("y", inner)]),
                GoStatement::If {
                    condition: spelled.red_node("x"),
                    then: statements,
                    otherwise: vec![],
                },
            ]
        };
        let child = |outer: bool| {
            // Okasaki's order: the left grandchild first on either side.
            let mut then = rotation(outer, true);
            then.extend(rotation(outer, false));
            vec![
                assign(vec![id("y")], vec![side("z", outer)]),
                GoStatement::If { condition: spelled.red_node("y"), then, otherwise: vec![] },
            ]
        };
        let mut body = vec![GoStatement::If {
            condition: spelled.is_not("z", &spelled.black),
            then: vec![returned("z")],
            otherwise: vec![],
        }];
        for name in ["x", "y"] {
            body.push(GoStatement::Variable {
                name: name.into(),
                type_: tree_type.clone(),
                value: None,
            });
        }
        body.extend(child(true));
        body.extend(child(false));
        body.push(returned("z"));
        body
    }
}

/// The node that ends up left of the middle one in a rotation whose red child is on `outer`.
fn low_of(outer: bool) -> &'static str {
    if outer { "y" } else { "z" }
}

fn high_of(outer: bool) -> &'static str {
    if outer { "z" } else { "y" }
}

/// How deep the insertion's path may go: a red-black tree of height 64 holds at least 2^32 nodes,
/// 128 GiB of them at the least, which no tree a loop builds in memory reaches; a deeper path
/// would stop the program at the array's bound rather than answer wrongly.
const PATH: usize = 64;

/// Gives every function that calls a fast insertion one `alloc.Cells` chunk of the tree's nodes
/// for all its calls, which the insertion takes its new leaves from: a node allocation per
/// insertion is most of what it costs otherwise. Every node of a chunk hangs in the tree the
/// calls build, so the chunk lives no longer than the tree. A call inside a function literal,
/// which may run anywhere, gets a chunk of its own. Answers whether any function calls one.
pub(super) fn allocate_inserted_nodes_in_chunks(
    declarations: &mut [GoDeclaration],
    inserts: &rustc_hash::FxHashMap<String, GoType>,
) -> bool {
    let mut any = false;
    for declaration in declarations {
        let GoDeclaration::Function { name, parameters, body, .. } = declaration else { continue };
        if let Some(node) = inserts.get(name.as_str()) {
            parameters.push(("cells".into(), GoType::Pointer(Box::new(chunk_type(node)))));
            any = true;
            continue;
        }
        let mut passing = Passing { inserts, literal: 0, used: None };
        for statement in body.iter_mut() {
            crate::go_traversal::Walk::statement(&mut passing, statement);
        }
        if let Some(node) = passing.used {
            body.insert(
                0,
                GoStatement::Variable { name: CHUNK.into(), type_: chunk_type(&node), value: None },
            );
            any = true;
        }
    }
    any
}

/// The name of a function's chunk of inserted nodes.
const CHUNK: &str = "insertedCells";

fn chunk_type(node: &GoType) -> GoType {
    GoType::Generic { name: "alloc.Cells".into(), arguments: vec![node.clone()] }
}

/// Hands every call of a fast insertion its chunk.
struct Passing<'i> {
    inserts: &'i rustc_hash::FxHashMap<String, GoType>,
    /// How many function literals the walk is in.
    literal: usize,
    /// The node type of the function's chunk, once a call outside literals uses it.
    used: Option<GoType>,
}

impl crate::go_traversal::Walk for Passing<'_> {
    fn expression(&mut self, value: &mut GoExpression) {
        if let GoExpression::Function { .. } = value {
            self.literal += 1;
            crate::go_traversal::expression(self, value);
            self.literal -= 1;
            return;
        }
        crate::go_traversal::expression(self, value);
        let GoExpression::Call { function, arguments } = value else { return };
        let GoExpression::Identifier(called) = function.as_ref() else { return };
        let Some(node) = self.inserts.get(called.as_str()) else { return };
        let chunk = match self.literal {
            0 => {
                self.used = Some(node.clone());
                GoExpression::Address(Box::new(identifier_expression(CHUNK)))
            }
            _ => super::builtin_call(
                crate::syntax::GoBuiltin::New,
                vec![GoExpression::Type(chunk_type(node))],
            ),
        };
        arguments.push(chunk);
    }
}
