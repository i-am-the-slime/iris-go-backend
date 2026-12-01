use smol_str::SmolStr;

use super::{Emitter, builtin_call, call, identifier_expression, length};
use crate::error::GoResult;
use crate::foreign::{Foreign, GoFunction};
use crate::monomorphic::{Expression, ExpressionKind, Local, LocalId, Pattern, PatternKind};
use crate::monotype::{DataType, Monotype, MonotypeId};
use crate::syntax::{GoBuiltin, GoExpression, GoPackage, GoStatement};

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn unzip(
        &mut self,
        pairs: &Expression,
        monotype: MonotypeId,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let Monotype::Data(unzipped) = self.monotypes.get(monotype).clone() else {
            return Ok(None);
        };
        let Monotype::Array(pair) = *self.monotypes.get(pairs.monotype) else { return Ok(None) };
        let Monotype::Data(zipped) = self.monotypes.get(pair).clone() else { return Ok(None) };
        let [first, second] = self.only_constructor_fields(&zipped)?[..] else {
            return Ok(None);
        };
        if let Some((lefts, rights)) = zipped_into_pairs(pairs, &zipped) {
            return self.unzip_zipped(lefts, rights, &unzipped, out).map(Some);
        }
        let pairs = self.value(pairs, out)?;
        let pairs = self.hoist(pairs, "pairs", out);
        let firsts = self.allocated_like(&pairs, first, "firsts", out)?;
        let seconds = self.allocated_like(&pairs, second, "seconds", out)?;
        let index = self.temporary("index");
        let element = self.temporary("pair");
        let fields = [("first", first), ("second", second)].map(|(name, monotype)| Pattern {
            kind: PatternKind::Variable(Local {
                id: LocalId(0),
                name: SmolStr::new(name),
                monotype,
            }),
            monotype,
        });
        let arguments = fields.into();
        let kind = PatternKind::Constructor { data: zipped, constructor: 0, arguments };
        let mut bindings = vec![];
        self.pattern_tests(
            &Pattern { kind, monotype: pair },
            identifier_expression(&element),
            &mut vec![],
            &mut bindings,
        )?;
        let [(_, first), (_, second)] = <[_; 2]>::try_from(bindings)
            .unwrap_or_else(|_| unreachable!("invariant violated: a pair binds two fields"));
        let slot = |array: &str| GoExpression::Index {
            value: Box::new(identifier_expression(array)),
            index: Box::new(identifier_expression(&index)),
        };
        let body = vec![
            GoStatement::Assign { targets: vec![slot(&firsts)], values: vec![first] },
            GoStatement::Assign { targets: vec![slot(&seconds)], values: vec![second] },
        ];
        out.push(GoStatement::Range { index: Some(index), element, iterable: pairs, body });
        let arrays = vec![identifier_expression(&firsts), identifier_expression(&seconds)];
        self.construct(&unzipped, 0, arrays).map(Some)
    }

    fn only_constructor_fields(&mut self, data: &DataType) -> GoResult<Vec<MonotypeId>> {
        let constructors = self
            .monotypes
            .constructors(&mut self.context, data)
            .map_err(|failure| failure.at(&self.current_definition()))?;
        Ok(match &constructors[..] {
            [constructor] => constructor.fields.clone(),
            _ => vec![],
        })
    }

    fn allocated_like(
        &mut self,
        pairs: &GoExpression,
        element: MonotypeId,
        name: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<String> {
        let array = self.monotypes.intern(Monotype::Array(element));
        let array_type = self.go_type(array)?;
        let allocated = self.temporary(name);
        let made = builtin_call(
            GoBuiltin::Make,
            vec![GoExpression::Type(array_type), length(pairs.clone())],
        );
        out.push(GoStatement::Define { names: vec![allocated.clone()], values: vec![made] });
        Ok(allocated)
    }
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// `unzip (zip lefts rights)` is the two arrays cut to the shorter one's length, without
    /// building the pairs: views of their elements, as `take` gives, capped at that length so that
    /// an append copies. Nothing writes a view in place, as the ownership analysis takes what
    /// `unzip` gives to be shared.
    fn unzip_zipped(
        &mut self,
        lefts: &Expression,
        rights: &Expression,
        unzipped: &DataType,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let lefts = self.value(lefts, out)?;
        let lefts = self.hoist(lefts, "lefts", out);
        let rights = self.value(rights, out)?;
        let rights = self.hoist(rights, "rights", out);
        let count = self.temporary("count");
        let shorter =
            builtin_call(GoBuiltin::Min, vec![length(lefts.clone()), length(rights.clone())]);
        out.push(GoStatement::Define { names: vec![count.clone()], values: vec![shorter] });
        let slice = self.go_function(GoFunction { package: GoPackage::Array, name: "Slice" });
        let viewed = |array: GoExpression| {
            let bounds = vec![GoExpression::Integer(0), identifier_expression(&count), array];
            call(slice.clone(), bounds)
        };
        let arrays = vec![viewed(lefts), viewed(rights)];
        self.construct(unzipped, 0, arrays)
    }
}

/// The two arrays of `zipWith (\a b -> Pair a b) lefts rights`, whose pairs are made of their
/// elements in order by the only constructor of `pair`.
fn zipped_into_pairs<'e>(
    pairs: &'e Expression,
    pair: &DataType,
) -> Option<(&'e Expression, &'e Expression)> {
    let ExpressionKind::Foreign { foreign, arguments } = &pairs.kind else { return None };
    let Foreign::Call { function, .. } = foreign else { return None };
    if function.package != GoPackage::Array || function.name != "ZipWith" {
        return None;
    }
    let [combine, lefts, rights] = &arguments[..] else { return None };
    let ExpressionKind::Lambda { parameters, body } = &combine.kind else { return None };
    let [left, right] = &parameters[..] else { return None };
    let ExpressionKind::Construct { data, constructor: 0, arguments: fields } = &body.kind else {
        return None;
    };
    let [first, second] = &fields[..] else { return None };
    let is_local = |field: &Expression, local: &Local| matches!(field.kind, ExpressionKind::Local(id) if id == local.id);
    (data == pair && is_local(first, left) && is_local(second, right)).then_some((lefts, rights))
}
