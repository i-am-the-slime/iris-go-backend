//! Record fields of constructors spread into fields of their own.
//!
//! A sum type's struct shares slots between constructors by type ([`crate::emit`]'s layout), but
//! a constructor whose field is a record, `AddItem { sku :: Sku, name :: String, price :: Int }`,
//! holds it whole in a slot of its own, which no other constructor shares: the struct grows by
//! every such record. Spread into the constructor's own fields, `AddItem Sku String Int`, the
//! record's fields take the slots the other constructors' strings and ints take.
//!
//! - **Shape in**: the specialized program, with constructions `AddItem r` and matches
//!   `AddItem { sku, name }`, `AddItem r`, `AddItem r@{ sku }` or `AddItem _`.
//! - **Shape out**: the data type has the record's fields, in the record's order, where it
//!   had the record. A construction passes them (`AddItem r.name r.price r.sku`, after a `let`
//!   unless `r` is a record literal); a match binds them, and a name for the whole record is
//!   `let`-bound to the record of them, so that reading a field reads the slot and a record
//!   that is passed on whole is built again, a copy of the same fields Go made of the slot.
//! - **Why not earlier**: whether spreading saves anything depends on the Go layout of every
//!   type of the record's fields, which only the program as specialized has.
//! - **Why not later**: every pass after it, and emission, then see an ordinary constructor;
//!   simplification takes apart the records the matches bind ([`super::unpack`]).
//! - **Relies on**: constructions passing every field, and patterns at the record of the
//!   shapes above; a data type with any other is left as it is.
//! - **Leaves for**: simplification, the `let`s of the records.
//! - **Pays on**: <realistic-bench InventoryReducer, allocations and bytes>.
//! - **Fires on**: go_style's spread_records, the realistic bench's InventoryReducer.

use rustc_hash::{FxHashMap, FxHashSet};
use smol_str::SmolStr;

use crate::context::Context;
use crate::error::GoResult;
use crate::foreign::ForeignPackages;
use crate::monomorphic::{
    Alternative, Binding, Expression, ExpressionKind, Guard, Guarded, Local, Pattern, PatternKind,
    Program,
};
use crate::monotype::{DataConstructor, DataType, Monotype, MonotypeId, Monotypes, RecordField};

pub(crate) fn spread_records<Q>(
    program: &mut Program,
    monotypes: &mut Monotypes,
    queries: &Q,
    foreign_packages: &ForeignPackages,
    next_local: &mut u32,
) -> GoResult<()>
where
    Q: checking::ExternalQueries,
{
    let instances = instances(program, monotypes, queries)?;
    if instances.iter().all(|(_, offered)| offered.is_none()) {
        return Ok(());
    }
    let used: Vec<DataType> = instances.iter().map(|(data, _)| data.clone()).collect();
    let chosen = crate::emit::records_worth_spreading(
        program,
        monotypes,
        queries,
        foreign_packages,
        instances,
    )?;
    if chosen.is_empty() {
        return Ok(());
    }
    // The records of the instances the program builds or matches, read before their
    // constructors are spread.
    let mut context = Context::new(queries);
    let mut spread = FxHashMap::default();
    for data in used {
        let Some((_, chosen)) =
            chosen.iter().find(|(declaration, _)| *declaration == (data.file_id, data.item))
        else {
            continue;
        };
        let constructors = monotypes
            .constructors(&mut context, &data)
            .map_err(crate::monotype::Failure::in_code_generation)?;
        spread.insert(data, records(monotypes, &constructors, chosen));
    }
    for (declaration, chosen) in chosen {
        monotypes.spread_declaration(declaration, chosen);
    }
    let mut spreader = Spreader { spread: &spread, next_local };
    for function in &mut program.functions {
        spreader.expression(&mut function.body);
    }
    Ok(())
}

/// Each data type the program builds or matches, with the record fields it offers to spread.
pub(crate) type Offers = Vec<(DataType, Option<Vec<Vec<bool>>>)>;

/// The fields of the record each spread field of each constructor held, or `None` for a field
/// that stays as it is.
type Records = Vec<Vec<Option<std::sync::Arc<[RecordField]>>>>;

fn records(
    monotypes: &Monotypes,
    constructors: &[DataConstructor],
    chosen: &[Vec<bool>],
) -> Records {
    let fields = constructors.iter().zip(chosen).map(|(constructor, chosen)| {
        let fields = constructor.fields.iter().zip(chosen);
        let fields = fields.map(|(&field, &spread)| match monotypes.get(field) {
            Monotype::Record(record) if spread => Some(record.clone()),
            _ => None,
        });
        fields.collect()
    });
    fields.collect()
}

/// The data types the program builds or matches, each with the fields of each constructor that
/// hold a record the declaration spells and that every construction and match lets spread, or
/// `None` where there are none.
fn instances<Q>(
    program: &Program,
    monotypes: &mut Monotypes,
    queries: &Q,
) -> GoResult<Offers>
where
    Q: checking::ExternalQueries,
{
    let mut uses = Uses::default();
    for function in &program.functions {
        uses.expression(&function.body);
    }
    let foreign: FxHashSet<_> = monotypes
        .ids()
        .filter_map(|id| match monotypes.get(id) {
            Monotype::ForeignData(data) => Some((data.file_id, data.item)),
            _ => None,
        })
        .collect();
    let mut context = Context::new(queries);
    let mut instances = vec![];
    for data in uses.order {
        if foreign.contains(&(data.file_id, data.item)) || uses.unsaturated.contains(&data) {
            instances.push((data, None));
            continue;
        }
        let Some(mut offered) = monotypes
            .declared_records(&mut context, &data)
            .map_err(crate::monotype::Failure::in_code_generation)?
        else {
            instances.push((data, None));
            continue;
        };
        let constructors = monotypes
            .constructors(&mut context, &data)
            .map_err(crate::monotype::Failure::in_code_generation)?;
        for (constructor, offered) in offered.iter_mut().enumerate() {
            for (field, offered) in offered.iter_mut().enumerate() {
                let record = constructors[constructor].fields[field];
                let shared_with_go = monotypes.foreign_records.contains_key(&record)
                    || monotypes.uncurried_fields.contains_key(&record);
                *offered &= !shared_with_go
                    && !uses.unspreadable.contains(&(data.clone(), constructor, field));
            }
        }
        let any = offered.iter().flatten().any(|&offered| offered);
        instances.push((data, any.then_some(offered)));
    }
    Ok(instances)
}

/// The data types the program builds or matches, in order of first use, the ones some
/// construction passes fewer fields than the constructor has, and the fields some pattern
/// matches with a shape spreading does not take apart.
#[derive(Default)]
struct Uses {
    seen: FxHashSet<DataType>,
    order: Vec<DataType>,
    unsaturated: FxHashSet<DataType>,
    unspreadable: FxHashSet<(DataType, usize, usize)>,
    arities: FxHashMap<(DataType, usize), usize>,
}

impl Uses {
    fn see(&mut self, data: &DataType, constructor: usize, arity: usize) {
        if self.seen.insert(data.clone()) {
            self.order.push(data.clone());
        }
        let known = *self.arities.entry((data.clone(), constructor)).or_insert(arity);
        if known != arity {
            self.unsaturated.insert(data.clone());
        }
    }

    fn expression(&mut self, expression: &Expression) {
        match &expression.kind {
            ExpressionKind::Construct { data, constructor, arguments } => {
                self.see(data, *constructor, arguments.len());
            }
            ExpressionKind::Reuse { data, .. } => {
                self.unsaturated.insert(data.clone());
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    alternative.patterns.iter().for_each(|pattern| self.pattern(pattern));
                    if let Guarded::Guards(branches) = &alternative.body {
                        for guard in branches.iter().flat_map(|branch| &branch.guards) {
                            if let Guard::Pattern { pattern, .. } = guard {
                                self.pattern(pattern);
                            }
                        }
                    }
                }
            }
            _ => {}
        }
        crate::monomorphic::traversal::for_each_child(expression, &mut |child| {
            self.expression(child)
        });
    }

    fn pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Wildcard | PatternKind::Variable(_) | PatternKind::Literal(_) => {}
            PatternKind::Named { pattern, .. } => self.pattern(pattern),
            PatternKind::Array(patterns) => {
                patterns.iter().for_each(|pattern| self.pattern(pattern))
            }
            PatternKind::Record(fields) => {
                fields.iter().for_each(|(_, pattern)| self.pattern(pattern))
            }
            PatternKind::Constructor { data, constructor, arguments } => {
                self.see(data, *constructor, arguments.len());
                for (field, argument) in arguments.iter().enumerate() {
                    if !spreadable(argument) {
                        self.unspreadable.insert((data.clone(), *constructor, field));
                    }
                    self.pattern(argument);
                }
            }
        }
    }
}

/// Whether a pattern of a record's place takes the record apart in a way spreading keeps.
fn spreadable(pattern: &Pattern) -> bool {
    match &pattern.kind {
        PatternKind::Wildcard | PatternKind::Variable(_) | PatternKind::Record(_) => true,
        PatternKind::Named { pattern, .. } => {
            matches!(pattern.kind, PatternKind::Wildcard | PatternKind::Record(_))
        }
        _ => false,
    }
}

struct Spreader<'s> {
    spread: &'s FxHashMap<DataType, Records>,
    next_local: &'s mut u32,
}

impl Spreader<'_> {
    fn expression(&mut self, expression: &mut Expression) {
        crate::monomorphic::traversal::for_each_child_mut(expression, &mut |child| {
            self.expression(child)
        });
        match &mut expression.kind {
            ExpressionKind::Construct { data, constructor, arguments } => {
                let Some(records) = self.spread.get(data) else { return };
                let records = &records[*constructor];
                let bindings = self.spread_arguments(records, arguments);
                if !bindings.is_empty() {
                    let construct = std::mem::replace(&mut expression.kind, ExpressionKind::Unit);
                    let construct = Expression::new(construct, expression.monotype)
                        .located(expression.position);
                    let body = Box::new(construct);
                    expression.kind = ExpressionKind::Let { bindings, body };
                }
            }
            ExpressionKind::Case { alternatives, .. } => {
                for alternative in alternatives {
                    self.alternative(alternative);
                }
            }
            _ => {}
        }
    }

    /// Replaces each spread argument by its record's fields, and gives back the `let`s of the
    /// arguments that are not record literals, whose fields are read from a local.
    fn spread_arguments(
        &mut self,
        records: &[Option<std::sync::Arc<[RecordField]>>],
        arguments: &mut Vec<Expression>,
    ) -> Vec<Binding> {
        let mut bindings = vec![];
        let mut spread = Vec::with_capacity(arguments.len());
        for (argument, record) in std::mem::take(arguments).into_iter().zip(records) {
            let Some(fields) = record else {
                spread.push(argument);
                continue;
            };
            let monotype = argument.monotype;
            match argument.kind {
                ExpressionKind::Record(mut values) if values.len() == fields.len() => {
                    for field in fields.iter() {
                        let position = values.iter().position(|(label, _)| *label == field.label);
                        let position = position.unwrap_or_else(|| {
                            unreachable!("invariant violated: a record literal lacks a field")
                        });
                        spread.push(values.swap_remove(position).1);
                    }
                }
                kind => {
                    let value = Expression { kind, monotype, position: argument.position };
                    let record = self.fresh(SmolStr::new(crate::naming::RECORD_VALUE), monotype);
                    for field in fields.iter() {
                        let access = ExpressionKind::Access {
                            record: Box::new(record.expression()),
                            label: field.label.clone(),
                        };
                        spread.push(Expression::new(access, field.monotype));
                    }
                    bindings.push(Binding { local: record, value });
                }
            }
        }
        *arguments = spread;
        bindings
    }

    fn alternative(&mut self, alternative: &mut Alternative) {
        let mut bound = vec![];
        for pattern in &mut alternative.patterns {
            self.pattern(pattern, &mut bound);
        }
        if let Guarded::Guards(branches) = &mut alternative.body {
            for branch in branches.iter_mut() {
                let mut guards = Vec::with_capacity(branch.guards.len());
                for mut guard in std::mem::take(&mut branch.guards) {
                    let mut inner = vec![];
                    if let Guard::Pattern { pattern, .. } = &mut guard {
                        self.pattern(pattern, &mut inner);
                    }
                    guards.push(guard);
                    guards.extend(inner.into_iter().map(binding_guard));
                }
                branch.guards = guards;
            }
        }
        if bound.is_empty() {
            return;
        }
        match &mut alternative.body {
            Guarded::Unconditional(body) => {
                let monotype = body.monotype;
                let inner =
                    std::mem::replace(body, Expression::new(ExpressionKind::Unit, monotype));
                let kind = ExpressionKind::Let { bindings: bound, body: Box::new(inner) };
                *body = Expression::new(kind, monotype);
            }
            Guarded::Guards(branches) => {
                for branch in branches.iter_mut() {
                    let bindings = bound.iter().cloned().map(binding_guard);
                    branch.guards.splice(0..0, bindings);
                }
            }
        }
    }

    /// Spreads the record patterns of the constructors whose records are spread, and adds to
    /// `bound` a `let` of each name a pattern gave a whole record.
    fn pattern(&mut self, pattern: &mut Pattern, bound: &mut Vec<Binding>) {
        match &mut pattern.kind {
            PatternKind::Wildcard | PatternKind::Variable(_) | PatternKind::Literal(_) => {}
            PatternKind::Named { pattern, .. } => self.pattern(pattern, bound),
            PatternKind::Array(patterns) => {
                patterns.iter_mut().for_each(|pattern| self.pattern(pattern, bound))
            }
            PatternKind::Record(fields) => {
                fields.iter_mut().for_each(|(_, pattern)| self.pattern(pattern, bound))
            }
            PatternKind::Constructor { data, constructor, arguments } => {
                arguments.iter_mut().for_each(|argument| self.pattern(argument, bound));
                let Some(records) = self.spread.get(data) else { return };
                let records = &records[*constructor];
                let mut spread = Vec::with_capacity(arguments.len());
                for (argument, record) in std::mem::take(arguments).into_iter().zip(records) {
                    match record {
                        Some(fields) => self.spread_pattern(argument, fields, &mut spread, bound),
                        None => spread.push(argument),
                    }
                }
                *arguments = spread;
            }
        }
    }

    fn spread_pattern(
        &mut self,
        pattern: Pattern,
        fields: &[RecordField],
        spread: &mut Vec<Pattern>,
        bound: &mut Vec<Binding>,
    ) {
        let record = pattern.monotype;
        let (whole, matched) = match pattern.kind {
            PatternKind::Wildcard => (None, vec![]),
            PatternKind::Variable(local) => (Some(local), vec![]),
            PatternKind::Record(matched) => (None, matched),
            PatternKind::Named { local, pattern } => match pattern.kind {
                PatternKind::Record(matched) => (Some(local), matched),
                _ => (Some(local), vec![]),
            },
            _ => unreachable!("invariant violated: an unspreadable pattern was spread"),
        };
        let mut matched: FxHashMap<SmolStr, Pattern> = matched.into_iter().collect();
        let mut values = vec![];
        for field in fields {
            let pattern = matched.remove(&field.label);
            let wildcard = Pattern { kind: PatternKind::Wildcard, monotype: field.monotype };
            if whole.is_none() {
                spread.push(pattern.unwrap_or(wildcard));
                continue;
            }
            let (local, pattern) = match pattern {
                Some(Pattern { kind: PatternKind::Variable(local), monotype }) => {
                    let variable = PatternKind::Variable(local.clone());
                    (local, Pattern { kind: variable, monotype })
                }
                Some(pattern) => {
                    let local = self.fresh(field.label.clone(), field.monotype);
                    let named =
                        PatternKind::Named { local: local.clone(), pattern: Box::new(pattern) };
                    (local, Pattern { kind: named, monotype: field.monotype })
                }
                None => {
                    let local = self.fresh(field.label.clone(), field.monotype);
                    let variable = PatternKind::Variable(local.clone());
                    (local, Pattern { kind: variable, monotype: field.monotype })
                }
            };
            values.push((field.label.clone(), local.expression()));
            spread.push(pattern);
        }
        if let Some(whole) = whole {
            let value = Expression::new(ExpressionKind::Record(values), record);
            bound.push(Binding { local: whole, value });
        }
    }

    fn fresh(&mut self, name: SmolStr, monotype: MonotypeId) -> Local {
        Local::fresh(self.next_local, name, monotype)
    }
}

/// A pattern guard that only binds the record a match gave a name, where guards may read it.
fn binding_guard(binding: Binding) -> Guard {
    let Binding { local, value } = binding;
    let pattern = Pattern { monotype: local.monotype, kind: PatternKind::Variable(local) };
    Guard::Pattern { pattern, value }
}
