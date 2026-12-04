//! `List.map`, `List.filter` and `List.zipWith` of lists no consumer streams
//! ([`super::streams`]), built front to back in one walk.
//!
//! The library builds such a list back to front and turns it round: `filter` and `zipWith` cons
//! onto an accumulator that they reverse at the end, `map` gathers its input in chunks of three
//! that it then maps from the last. Each new cell is linked from the one before instead, taken
//! from an `alloc.Cells` chunk:
//!
//! ```go
//! head := types.SharedListIntNil
//! var last *types.ListInt
//! var cells alloc.Cells[types.ListInt]
//! cell := xs
//! for {
//!     if cell == types.SharedListIntNil {
//!         break
//!     }
//!     x := cell.Cons0
//!     next := cells.New(types.ListInt{Cons0: x * k, Cons1: types.SharedListIntNil})
//!     if last == nil {
//!         head = next
//!     } else {
//!         last.Cons1 = next
//!     }
//!     last = next
//!     cell = cell.Cons1
//! }
//! ```
//!
//! Every cell of the chunk is reachable from `head`, so the chunk lives no longer than the list.
//! Nothing else sees a cell before its tail is written.

use smol_str::SmolStr;

use super::conditions::negated;
use super::iteration::Found;
use super::{Emitter, call, conjunction, identifier_expression};
use crate::error::GoResult;
use crate::foreign::Foreign;
use crate::monomorphic::traversal::mentions_local;
use crate::monomorphic::{Expression, Local, LocalId, Pattern, PatternKind};
use crate::monotype::{DataType, Monotype, MonotypeId};
use crate::syntax::{GoBinaryOperator, GoExpression, GoPackage, GoStatement, GoType};

/// What a forward build does with the elements it reads.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Building {
    Mapped,
    Kept,
}

/// A list's cons cell as Go reads it: the test that a cell is one, and its head and tail.
struct ConsCell {
    is_cons: GoExpression,
    head: GoExpression,
    tail: GoExpression,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn forward_list(
        &mut self,
        foreign: &Foreign,
        arguments: &[Expression],
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let (building, callback, lists) = match (foreign, arguments) {
            (Foreign::ListMap, [callback, list]) => (Building::Mapped, callback, vec![list]),
            (Foreign::ListFilter, [callback, list]) => (Building::Kept, callback, vec![list]),
            (Foreign::ListZipWith, [callback, left, right]) => {
                (Building::Mapped, callback, vec![left, right])
            }
            _ => return Ok(None),
        };
        let Some(Found::Inline { parameters, body: computed_body }) =
            self.callback(callback, lists.len())
        else {
            return Ok(None);
        };
        let Monotype::Data(data) = self.monotypes.get(monotype).clone() else { return Ok(None) };
        let Some((nil, cons)) = self.list_constructors(&data)? else { return Ok(None) };
        let empty = self.construct(&data, nil, vec![])?;
        let mut walked = vec![];
        for list in &lists {
            let Monotype::Data(input) = self.monotypes.get(list.monotype).clone() else {
                return Ok(None);
            };
            let Some((_, input_cons)) = self.list_constructors(&input)? else { return Ok(None) };
            let cell = self.temporary("cell");
            let value = self.value(list, out)?;
            out.push(self.define(cell.clone(), value, list.monotype)?);
            let Some(read) = self.cons_cell(&input, input_cons, identifier_expression(&cell))?
            else {
                return Ok(None);
            };
            walked.push((cell, read));
        }
        let last = self.temporary("last");
        let Some(linked) = self.cons_cell(&data, cons, identifier_expression(&last))? else {
            return Ok(None);
        };
        if !matches!(linked.tail, GoExpression::Field { .. }) {
            return Ok(None);
        }
        let head = self.temporary("head");
        let cells = self.temporary("cells");
        let mut step = vec![];
        let tests = walked.iter().map(|(_, read)| read.is_cons.clone()).collect();
        let Some(every_cons) = conjunction(tests) else { return Ok(None) };
        step.push(GoStatement::If {
            condition: negated(&every_cons),
            then: vec![GoStatement::Break],
            otherwise: vec![],
        });
        let mut elements = vec![];
        for (parameter, (_, read)) in parameters.iter().zip(&walked) {
            if building == Building::Mapped && !mentions_local(computed_body, parameter.id) {
                elements.push(read.head.clone());
                continue;
            }
            let name = self.bind_local(parameter);
            step.push(GoStatement::Define {
                names: vec![name.clone()],
                values: vec![read.head.clone()],
            });
            elements.push(identifier_expression(&name));
        }
        let saved = self.tail_loop.take();
        let computed = self.value(computed_body, &mut step);
        self.tail_loop = saved;
        let computed = computed?;
        let element = match building {
            Building::Mapped => computed.clone(),
            Building::Kept => elements[0].clone(),
        };
        let constructed = self.construct(&data, cons, vec![element, empty.clone()])?;
        let (allocated, cell_type) = match constructed {
            GoExpression::Address(composite) => {
                let GoExpression::Composite { type_, .. } = &*composite else {
                    return Ok(None);
                };
                let type_ = type_.clone();
                let new = GoExpression::Field {
                    value: Box::new(identifier_expression(&cells)),
                    name: "New".into(),
                };
                (call(new, vec![*composite]), Some(type_))
            }
            constructed => (constructed, None),
        };
        let next = self.temporary("next");
        let mut linking = vec![
            GoStatement::Define { names: vec![next.clone()], values: vec![allocated] },
            GoStatement::If {
                condition: GoExpression::Binary {
                    operator: GoBinaryOperator::Equal,
                    left: Box::new(identifier_expression(&last)),
                    right: Box::new(identifier_expression("nil")),
                },
                then: vec![GoStatement::Assign {
                    targets: vec![identifier_expression(&head)],
                    values: vec![identifier_expression(&next)],
                }],
                otherwise: vec![GoStatement::Assign {
                    targets: vec![linked.tail],
                    values: vec![identifier_expression(&next)],
                }],
            },
            GoStatement::Assign {
                targets: vec![identifier_expression(&last)],
                values: vec![identifier_expression(&next)],
            },
        ];
        match building {
            Building::Mapped => step.append(&mut linking),
            Building::Kept => {
                step.push(GoStatement::If { condition: computed, then: linking, otherwise: vec![] })
            }
        }
        for (cell, read) in walked {
            step.push(GoStatement::Assign {
                targets: vec![identifier_expression(&cell)],
                values: vec![read.tail],
            });
        }
        out.push(GoStatement::Define { names: vec![head.clone()], values: vec![empty] });
        out.push(GoStatement::Variable { name: last, type_: self.go_type(monotype)?, value: None });
        if let Some(cell_type) = cell_type {
            self.import(GoPackage::Alloc);
            out.push(GoStatement::Variable {
                name: cells,
                type_: GoType::Generic { name: "alloc.Cells".into(), arguments: vec![cell_type] },
                value: None,
            });
        }
        out.push(GoStatement::Loop(step));
        Ok(Some(identifier_expression(&head)))
    }

    /// The positions of `Nil` and `Cons` among a list type's constructors.
    fn list_constructors(&mut self, data: &DataType) -> GoResult<Option<(usize, usize)>> {
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(|failure| failure.at(&self.current_definition()))?;
        let position =
            |name: &str| constructors.iter().position(|constructor| constructor.name == name);
        Ok(position("Nil").zip(position("Cons")))
    }

    fn cons_cell(
        &mut self,
        data: &DataType,
        cons: usize,
        cell: GoExpression,
    ) -> GoResult<Option<ConsCell>> {
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(|failure| failure.at(&self.current_definition()))?;
        let [head, tail] = constructors[cons].fields[..] else { return Ok(None) };
        let fields = [("head", head), ("tail", tail)].map(|(name, monotype)| Pattern {
            kind: PatternKind::Variable(Local {
                id: LocalId(0),
                name: SmolStr::new(name),
                monotype,
            }),
            monotype,
        });
        let kind = PatternKind::Constructor {
            data: data.clone(),
            constructor: cons,
            arguments: fields.into(),
        };
        let list = self.monotypes.intern(Monotype::Data(data.clone()));
        let pattern = Pattern { kind, monotype: list };
        let mut tests = vec![];
        let mut bindings = vec![];
        self.pattern_tests(&pattern, cell, &mut tests, &mut bindings)?;
        let Ok([(_, head), (_, tail)]) = <[_; 2]>::try_from(bindings) else { return Ok(None) };
        let Some(is_cons) = conjunction(tests) else { return Ok(None) };
        Ok(Some(ConsCell { is_cons, head, tail }))
    }
}
