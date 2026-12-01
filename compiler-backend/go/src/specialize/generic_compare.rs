use checking::evidence::InstanceCandidateOrigin;
use files::FileId;
use indexing::TermItemId;

use super::{Scope, Specializer};
use crate::dictionary::Dictionary;
use crate::error::GoResult;
use crate::foreign::{Comparison, Foreign, Operator};
use crate::monomorphic::{
    Alternative, Expression, ExpressionKind, Guarded, Literal, Local, Pattern, PatternKind,
};
use crate::monotype::{DataType, Monotype, MonotypeId};
use crate::types::Substitution;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Relation {
    Equality,
    Ordering,
}

impl Relation {
    fn class(self) -> &'static str {
        match self {
            Relation::Equality => "Data.Eq.Generic.GenericEq",
            Relation::Ordering => "Data.Ord.Generic.GenericOrd",
        }
    }

    fn member(self) -> (&'static str, &'static str) {
        match self {
            Relation::Equality => ("Data.Eq", "eq"),
            Relation::Ordering => ("Data.Ord", "compare"),
        }
    }
}

const LESS: usize = 0;
const GREATER: usize = 1;
const SAME: usize = 2;

struct Related {
    member: (FileId, TermItemId),
    data: DataType,
    value: MonotypeId,
    answer: MonotypeId,
    ordering: Option<DataType>,
}

impl<'q, Q> Specializer<'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn generic_relation(
        &mut self,
        scope: &mut Scope,
        relation: Relation,
        dictionaries: &[Dictionary],
        monotype: MonotypeId,
    ) -> GoResult<Option<Expression>> {
        let [Dictionary::Instance(generic), represented] = dictionaries else { return Ok(None) };
        if !matches!(generic.origin, InstanceCandidateOrigin::Derive(..)) {
            return Ok(None);
        }
        let Some((value, rest)) = self.monotypes.function_parts(monotype) else { return Ok(None) };
        let Some((_, answer)) = self.monotypes.function_parts(rest) else { return Ok(None) };
        let Monotype::Data(data) = self.monotypes.get(value).clone() else { return Ok(None) };
        let mut constructors = vec![];
        if !self.related_constructors(relation, represented, &mut constructors)? {
            return Ok(None);
        }
        let (module, name) = relation.member();
        let Some(member) = self.named_member(module, name)? else { return Ok(None) };
        let ordering = match (relation, self.monotypes.get(answer)) {
            (Relation::Ordering, Monotype::Data(ordering)) => Some(ordering.clone()),
            (Relation::Ordering, _) => return Ok(None),
            (Relation::Equality, _) => None,
        };
        let declared = self
            .monotypes
            .constructors(&mut self.context, &data)
            .map_err(|failure| failure.at(&scope.definition))?;
        if declared.len() != constructors.len()
            || declared
                .iter()
                .zip(&constructors)
                .any(|(declared, fields)| declared.fields.len() != fields.len())
        {
            return Ok(None);
        }
        let related = Related { member, data, value, answer, ordering };
        let left = self.fresh_local(self.monotypes.value_name(value), value);
        let right = self.fresh_local(self.monotypes.value_name(value), value);
        let mut alternatives = Vec::with_capacity(constructors.len() + 1);
        for (index, (declared, fields)) in declared.iter().zip(&constructors).enumerate() {
            let mut lefts = vec![];
            let mut rights = vec![];
            let mut pairs = vec![];
            for (&field, dictionary) in declared.fields.iter().zip(fields) {
                let name = self.monotypes.value_name(field);
                let first = self.fresh_local(name.clone(), field);
                let second = self.fresh_local(name, field);
                pairs.push((dictionary.clone(), first.expression(), second.expression()));
                lefts.push(Pattern { kind: PatternKind::Variable(first), monotype: field });
                rights.push(Pattern { kind: PatternKind::Variable(second), monotype: field });
            }
            let mut related_fields = vec![];
            for (dictionary, first, second) in pairs {
                related_fields.push(self.related_field(
                    scope,
                    &related,
                    &dictionary,
                    first,
                    second,
                )?);
            }
            let body = match relation {
                Relation::Equality => all_equal(related_fields, answer),
                Relation::Ordering => self.lexicographic(&related, related_fields),
            };
            let patterns = vec![
                constructor_pattern(&related, index, lefts),
                constructor_pattern(&related, index, rights),
            ];
            let body = Guarded::Unconditional(body);
            alternatives.push(Alternative { patterns, body, position: None });
        }
        if constructors.len() > 1 {
            let otherwise = match relation {
                Relation::Equality => literal(Literal::Boolean(false), answer),
                Relation::Ordering => self.by_constructor(&related, &declared, &left, &right),
            };
            let wildcard = Pattern { kind: PatternKind::Wildcard, monotype: value };
            let patterns = vec![wildcard.clone(), wildcard];
            let body = Guarded::Unconditional(otherwise);
            alternatives.push(Alternative { patterns, body, position: None });
        }
        let scrutinees = vec![left.expression(), right.expression()];
        let body = Expression::new(ExpressionKind::Case { scrutinees, alternatives }, answer);
        let inner = self.lambda(vec![right], body);
        Ok(Some(self.lambda(vec![left], inner)))
    }

    fn related_constructors(
        &mut self,
        relation: Relation,
        dictionary: &Dictionary,
        constructors: &mut Vec<Vec<Dictionary>>,
    ) -> GoResult<bool> {
        let Dictionary::Instance(instance) = dictionary else { return Ok(false) };
        let Some((class, head)) = self.instance_head(instance.origin)? else { return Ok(false) };
        if class != relation.class() {
            return Ok(false);
        }
        match (head.as_str(), &*instance.context) {
            ("Data.Generic.Rep.Sum", [left, right]) => {
                Ok(self.related_constructors(relation, left, constructors)?
                    && self.related_constructors(relation, right, constructors)?)
            }
            ("Data.Generic.Rep.Constructor", [arguments, ..]) => {
                let mut fields = vec![];
                if !self.related_arguments(relation, arguments, &mut fields)? {
                    return Ok(false);
                }
                constructors.push(fields);
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    fn related_arguments(
        &mut self,
        relation: Relation,
        dictionary: &Dictionary,
        fields: &mut Vec<Dictionary>,
    ) -> GoResult<bool> {
        let Dictionary::Instance(instance) = dictionary else { return Ok(false) };
        let Some((class, head)) = self.instance_head(instance.origin)? else { return Ok(false) };
        if class != relation.class() {
            return Ok(false);
        }
        match (head.as_str(), &*instance.context) {
            ("Data.Generic.Rep.NoArguments", []) => Ok(true),
            ("Data.Generic.Rep.Product", [left, right]) => Ok(self
                .related_arguments(relation, left, fields)?
                && self.related_arguments(relation, right, fields)?),
            ("Data.Generic.Rep.Argument", [field]) => {
                fields.push(field.clone());
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    fn named_member(&mut self, module: &str, name: &str) -> GoResult<Option<(FileId, TermItemId)>> {
        let Some(file_id) = self.context.queries.module_file(module) else { return Ok(None) };
        let module = self.context.module(file_id)?;
        let mut term_items = module.indexed.items.iter_terms();
        let member = term_items
            .find_map(|(item, indexed)| (indexed.name.as_deref() == Some(name)).then_some(item));
        Ok(member.map(|member| (file_id, member)))
    }

    fn related_field(
        &mut self,
        scope: &mut Scope,
        related: &Related,
        dictionary: &Dictionary,
        first: Expression,
        second: Expression,
    ) -> GoResult<Expression> {
        let field = first.monotype;
        let answer = related.answer;
        let partial = self.monotypes.function(field, answer);
        let monotype = self.monotypes.function(field, partial);
        let function = self.member_reference(
            scope,
            related.member,
            dictionary.clone(),
            &Substitution::default(),
            vec![],
            monotype,
        )?;
        let kind =
            ExpressionKind::Apply { function: Box::new(function), arguments: vec![first, second] };
        Ok(Expression::new(kind, answer))
    }

    fn lexicographic(&mut self, related: &Related, fields: Vec<Expression>) -> Expression {
        let ordering = ordering_data(related);
        let same = constant(&ordering, SAME, related.answer);
        fields.into_iter().rev().fold(same, |rest, compared| {
            let other = self.fresh_local("other".into(), related.answer);
            let same_pattern = Pattern {
                kind: PatternKind::Constructor {
                    data: ordering.clone(),
                    constructor: SAME,
                    arguments: vec![],
                },
                monotype: related.answer,
            };
            let other_pattern =
                Pattern { kind: PatternKind::Variable(other.clone()), monotype: related.answer };
            let alternatives = vec![
                Alternative {
                    patterns: vec![same_pattern],
                    body: Guarded::Unconditional(rest),
                    position: None,
                },
                Alternative {
                    patterns: vec![other_pattern],
                    body: Guarded::Unconditional(other.expression()),
                    position: None,
                },
            ];
            let kind = ExpressionKind::Case { scrutinees: vec![compared], alternatives };
            Expression::new(kind, related.answer)
        })
    }

    fn by_constructor(
        &mut self,
        related: &Related,
        declared: &[crate::monotype::DataConstructor],
        left: &Local,
        right: &Local,
    ) -> Expression {
        let int = self.monotypes.intern(Monotype::Int);
        let boolean = self.monotypes.intern(Monotype::Boolean);
        let position = |value: &Local| {
            let alternatives = declared
                .iter()
                .enumerate()
                .map(|(index, constructor)| {
                    let wildcards = constructor
                        .fields
                        .iter()
                        .map(|&field| Pattern { kind: PatternKind::Wildcard, monotype: field })
                        .collect();
                    Alternative {
                        patterns: vec![constructor_pattern(related, index, wildcards)],
                        body: Guarded::Unconditional(literal(Literal::Int(index as i64), int)),
                        position: None,
                    }
                })
                .collect();
            let kind = ExpressionKind::Case { scrutinees: vec![value.expression()], alternatives };
            Expression::new(kind, int)
        };
        let ordering = ordering_data(related);
        let foreign = Foreign::Operator(Operator::Compare(Comparison::LessThan)).interned();
        let arguments = vec![position(left), position(right)];
        let less = Expression::new(ExpressionKind::Foreign { foreign, arguments }, boolean);
        let kind = ExpressionKind::If {
            condition: Box::new(less),
            then: Box::new(constant(&ordering, LESS, related.answer)),
            otherwise: Box::new(constant(&ordering, GREATER, related.answer)),
        };
        Expression::new(kind, related.answer)
    }
}

fn ordering_data(related: &Related) -> DataType {
    related.ordering.clone().expect("invariant violated: an ordering relation without Ordering")
}

fn constructor_pattern(related: &Related, constructor: usize, arguments: Vec<Pattern>) -> Pattern {
    let kind = PatternKind::Constructor { data: related.data.clone(), constructor, arguments };
    Pattern { kind, monotype: related.value }
}

fn constant(ordering: &DataType, constructor: usize, monotype: MonotypeId) -> Expression {
    let kind = ExpressionKind::Construct { data: ordering.clone(), constructor, arguments: vec![] };
    Expression::new(kind, monotype)
}

fn literal(value: Literal, monotype: MonotypeId) -> Expression {
    Expression::new(ExpressionKind::Literal(value), monotype)
}

fn all_equal(fields: Vec<Expression>, boolean: MonotypeId) -> Expression {
    fields.into_iter().rev().fold(literal(Literal::Boolean(true), boolean), |rest, equal| {
        let kind = ExpressionKind::If {
            condition: Box::new(equal),
            then: Box::new(rest),
            otherwise: Box::new(literal(Literal::Boolean(false), boolean)),
        };
        Expression::new(kind, boolean)
    })
}
