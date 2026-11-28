use super::buffers::{byte_slice, to_string};
use super::{Emitter, binary, builtin_call, call, conjunction, identifier_expression, length};
use crate::error::GoResult;
use crate::foreign::{Boundary, Foreign, GoFunction, Iteration};
use crate::monomorphic::{Expression, ExpressionKind};
use crate::syntax::{GoBinaryOperator, GoBuiltin, GoExpression, GoPackage, GoStatement, GoType};

const ASCII_END: i64 = 0x80;

#[derive(Clone, Copy)]
enum Casing {
    Kept,
    Lowered,
    Raised,
}

pub(super) struct KeptCodeUnits<'e> {
    predicate: &'e Expression,
    text: &'e Expression,
    casing: Casing,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn kept_code_units(
        &mut self,
        kept: KeptCodeUnits<'_>,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let text = self.value(kept.text, out)?;
        let text = self.hoist(text, "text", out);
        let predicate = self.value(kept.predicate, out)?;
        let keep = self.temporary("keep");
        out.push(GoStatement::Define { names: vec![keep.clone()], values: vec![predicate] });
        let buffer = self.temporary("kept");
        let allocation = builtin_call(
            GoBuiltin::Make,
            vec![GoExpression::Type(byte_slice()), GoExpression::Integer(0), length(text.clone())],
        );
        out.push(GoStatement::Define { names: vec![buffer.clone()], values: vec![allocation] });
        let index = self.temporary("index");
        let character = self.temporary("character");
        let byte = GoExpression::Index {
            value: Box::new(text.clone()),
            index: Box::new(identifier_expression(&index)),
        };
        let rune = GoExpression::Conversion { type_: GoType::Rune, value: Box::new(byte) };
        let rest_of = |cased: GoExpression| GoExpression::Slice {
            value: Box::new(cased),
            low: Some(Box::new(identifier_expression(&index))),
            high: None,
        };
        let rest = match kept.casing {
            Casing::Kept => rest_of(text.clone()),
            Casing::Lowered => rest_of(self.prim_call("StringToLower", text.clone())),
            Casing::Raised => rest_of(self.prim_call("StringToUpper", text.clone())),
        };
        let appender = self.support_function("appendKeptCodeUnits", APPEND_KEPT_CODE_UNITS_SOURCE);
        let wider = call(
            identifier_expression(&appender),
            vec![identifier_expression(&buffer), rest, identifier_expression(&keep)],
        );
        let beyond_ascii = binary(
            GoBinaryOperator::GreaterThanOrEqual,
            identifier_expression(&character),
            GoExpression::Integer(ASCII_END),
        );
        let mut body = vec![
            GoStatement::Define { names: vec![character.clone()], values: vec![rune] },
            GoStatement::If {
                condition: beyond_ascii,
                then: vec![assign(&buffer, wider), GoStatement::Break],
                otherwise: vec![],
            },
        ];
        body.extend(cased(kept.casing, &character));
        let kept_byte = GoExpression::Conversion {
            type_: GoType::Named("byte".into()),
            value: Box::new(identifier_expression(&character)),
        };
        let appended =
            builtin_call(GoBuiltin::Append, vec![identifier_expression(&buffer), kept_byte]);
        body.push(GoStatement::If {
            condition: call(identifier_expression(&keep), vec![identifier_expression(&character)]),
            then: vec![assign(&buffer, appended)],
            otherwise: vec![],
        });
        out.push(GoStatement::Counting {
            variable: index,
            start: GoExpression::Integer(0),
            end: length(text),
            body,
        });
        Ok(to_string(identifier_expression(&buffer)))
    }

    fn prim_call(&mut self, name: &'static str, argument: GoExpression) -> GoExpression {
        let function = self.go_function(GoFunction { package: GoPackage::Prim, name });
        call(function, vec![argument])
    }
}

pub(super) fn kept_code_units<'e>(
    foreign: &Foreign,
    arguments: &'e [Expression],
) -> Option<KeptCodeUnits<'e>> {
    if !calls_prim(foreign, "CharArrayToString") {
        return None;
    }
    let [filtered] = arguments else { return None };
    let ExpressionKind::Foreign { foreign, arguments } = &filtered.kind else { return None };
    let Foreign::Call { boundary: Boundary { iteration: Some(Iteration::Filter), .. }, .. } =
        foreign
    else {
        return None;
    };
    let [predicate, characters] = arguments.as_slice() else { return None };
    if !matches!(predicate.kind, ExpressionKind::Lambda { .. } | ExpressionKind::Function(_)) {
        return None;
    }
    let ExpressionKind::Foreign { foreign, arguments } = &characters.kind else { return None };
    if !calls_prim(foreign, "StringToCharArray") {
        return None;
    }
    let [text] = arguments.as_slice() else { return None };
    if let ExpressionKind::Foreign { foreign, arguments } = &text.kind
        && let [cased] = arguments.as_slice()
    {
        if calls_prim(foreign, "StringToLower") {
            return Some(KeptCodeUnits { predicate, text: cased, casing: Casing::Lowered });
        }
        if calls_prim(foreign, "StringToUpper") {
            return Some(KeptCodeUnits { predicate, text: cased, casing: Casing::Raised });
        }
    }
    Some(KeptCodeUnits { predicate, text, casing: Casing::Kept })
}

fn calls_prim(foreign: &Foreign, name: &str) -> bool {
    matches!(foreign, Foreign::Call { function: GoFunction { package: GoPackage::Prim, name: called }, .. } if *called == name)
}

fn cased(casing: Casing, character: &str) -> Vec<GoStatement> {
    let (first, last, shift) = match casing {
        Casing::Kept => return vec![],
        Casing::Lowered => ('A', 'Z', GoBinaryOperator::Add),
        Casing::Raised => ('a', 'z', GoBinaryOperator::Subtract),
    };
    let variable = identifier_expression(character);
    let within = conjunction(vec![
        binary(GoBinaryOperator::GreaterThanOrEqual, variable.clone(), GoExpression::Rune(first)),
        binary(GoBinaryOperator::LessThanOrEqual, variable.clone(), GoExpression::Rune(last)),
    ]);
    let within = within.expect("invariant violated: a range test has two bounds");
    let shifted = binary(shift, variable, GoExpression::Integer(i64::from(b'a' - b'A')));
    vec![GoStatement::If {
        condition: within,
        then: vec![assign(character, shifted)],
        otherwise: vec![],
    }]
}

fn assign(target: &str, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![identifier_expression(target)], values: vec![value] }
}

const APPEND_KEPT_CODE_UNITS_SOURCE: &str =
    "func {name}(kept []byte, text string, keep func(rune) bool) []byte {
\tfor _, unit := range prim.CodeUnits(text) {
\t\tif keep(rune(unit)) {
\t\t\tkept = prim.AppendRune(kept, rune(unit))
\t\t}
\t}
\treturn kept
}
";
