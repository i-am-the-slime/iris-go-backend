use super::buffers::{byte_slice, to_string};
use super::packages::Spelling;
use super::{Emitter, binary, builtin_call, call, identifier_expression, length};
use crate::error::GoResult;
use crate::foreign::{Foreign, GoFunction};
use crate::monomorphic::{Expression, ExpressionKind, Literal};
use crate::syntax::{
    GoBinaryOperator, GoBuiltin, GoCase, GoDeclaration, GoDefault, GoExpression, GoPackage,
    GoStatement, GoType,
};

const SHORTEST_FUSED_CHAIN: usize = 2;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct CharacterReplacements {
    replaced: Vec<(char, String)>,
}

#[derive(Default)]
pub(super) struct Replacers {
    appending: Option<String>,
    returning: Option<String>,
}

impl<'q, Q> Emitter<'_, '_, 'q, Q>
where
    Q: checking::ExternalQueries,
{
    pub(super) fn replaced_value(
        &mut self,
        replacements: &CharacterReplacements,
        text: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<GoExpression> {
        let text = self.value(text, out)?;
        if replacements.replaced.is_empty() {
            return Ok(text);
        }
        let replacer = self.returning_replacer(replacements);
        Ok(call(identifier_expression(&replacer), vec![text]))
    }

    pub(super) fn write_replaced(
        &mut self,
        replacements: &CharacterReplacements,
        text: &Expression,
        buffer: &str,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<()> {
        let text = self.value(text, out)?;
        let appended = match replacements.replaced.is_empty() {
            true => self.text_append(buffer, text),
            false => {
                let replacer = self.appending_replacer(replacements);
                call(identifier_expression(&replacer), vec![identifier_expression(buffer), text])
            }
        };
        out.push(GoStatement::Assign {
            targets: vec![identifier_expression(buffer)],
            values: vec![appended],
        });
        Ok(())
    }

    fn appending_replacer(&mut self, replacements: &CharacterReplacements) -> String {
        let known = self.replacers.entry(replacements.clone()).or_default();
        if let Some(name) = &known.appending {
            return name.clone();
        }
        let name = self.global_name(Spelling::Base("appendReplaced".into()));
        let declaration = self.appending_replacer_declaration(&name, replacements);
        self.type_declarations.push(declaration);
        self.replacers.entry(replacements.clone()).or_default().appending = Some(name.clone());
        name
    }

    fn returning_replacer(&mut self, replacements: &CharacterReplacements) -> String {
        let known = self.replacers.entry(replacements.clone()).or_default();
        if let Some(name) = &known.returning {
            return name.clone();
        }
        let appending = self.appending_replacer(replacements);
        let name = self.global_name(Spelling::Base("replaced".into()));
        let text = identifier_expression("text");
        let index = identifier_expression("index");
        let capacity =
            binary(GoBinaryOperator::Add, length(text.clone()), GoExpression::Integer(16));
        let buffer = builtin_call(
            GoBuiltin::Make,
            vec![GoExpression::Type(byte_slice()), GoExpression::Integer(0), capacity],
        );
        let rebuilt =
            to_string(call(identifier_expression(&appending), vec![buffer, text.clone()]));
        let found = GoCase {
            values: replacements.patterns(),
            body: vec![GoStatement::Return(Some(rebuilt))],
            line: None,
        };
        let scan = GoStatement::Switch {
            value: Some(indexed_byte(&text, &index)),
            cases: vec![found],
            default: None,
        };
        let body = vec![counting_through(&text, vec![scan]), GoStatement::Return(Some(text))];
        let parameters = vec![("text".to_string(), GoType::String)];
        let declaration = GoDeclaration::Function {
            name: name.clone(),
            parameters,
            result: Some(GoType::String),
            body,
        };
        self.type_declarations.push(declaration);
        self.replacers.entry(replacements.clone()).or_default().returning = Some(name.clone());
        name
    }

    fn appending_replacer_declaration(
        &mut self,
        name: &str,
        replacements: &CharacterReplacements,
    ) -> GoDeclaration {
        let append_string =
            self.go_function(GoFunction { package: GoPackage::Prim, name: "AppendString" });
        let buffer = identifier_expression("buffer");
        let text = identifier_expression("text");
        let index = identifier_expression("index");
        let start = identifier_expression("start");
        let replacement = identifier_expression("replacement");
        let cases = replacements.replaced.iter().map(|(pattern, replaced)| GoCase {
            values: vec![GoExpression::Rune(*pattern)],
            body: vec![assign(&replacement, GoExpression::String(replaced.clone()))],
            line: None,
        });
        let cases = cases.collect();
        let default = GoDefault { covers: vec![], body: vec![GoStatement::Continue], line: None };
        let unchanged = GoExpression::Slice {
            value: Box::new(text.clone()),
            low: Some(Box::new(start.clone())),
            high: Some(Box::new(index.clone())),
        };
        let replaced = builtin_call(
            GoBuiltin::Append,
            vec![buffer.clone(), GoExpression::Spread(Box::new(replacement.clone()))],
        );
        let next = binary(GoBinaryOperator::Add, index.clone(), GoExpression::Integer(1));
        let step = vec![
            GoStatement::Variable {
                name: "replacement".into(),
                type_: GoType::String,
                value: None,
            },
            GoStatement::Switch {
                value: Some(indexed_byte(&text, &index)),
                cases,
                default: Some(default),
            },
            assign(&buffer, call(append_string.clone(), vec![buffer.clone(), unchanged])),
            assign(&buffer, replaced),
            assign(&start, next),
        ];
        let rest = GoExpression::Slice {
            value: Box::new(text.clone()),
            low: Some(Box::new(start.clone())),
            high: None,
        };
        let body = vec![
            GoStatement::Define {
                names: vec!["start".into()],
                values: vec![GoExpression::Integer(0)],
            },
            counting_through(&text, step),
            GoStatement::Return(Some(call(append_string, vec![buffer, rest]))),
        ];
        let parameters =
            vec![("buffer".to_string(), byte_slice()), ("text".to_string(), GoType::String)];
        GoDeclaration::Function {
            name: name.to_string(),
            parameters,
            result: Some(byte_slice()),
            body,
        }
    }
}

impl CharacterReplacements {
    fn patterns(&self) -> Vec<GoExpression> {
        self.replaced.iter().map(|(pattern, _)| GoExpression::Rune(*pattern)).collect()
    }
}

pub(super) fn character_replacements<'e>(
    foreign: &Foreign,
    arguments: &'e [Expression],
) -> Option<(CharacterReplacements, &'e Expression)> {
    let mut steps = vec![];
    let mut text = replaced_step(foreign, arguments, &mut steps)?;
    while let ExpressionKind::Foreign { foreign, arguments } = &text.kind
        && let Some(inner) = replaced_step(foreign, arguments, &mut steps)
    {
        text = inner;
    }
    if steps.len() < SHORTEST_FUSED_CHAIN {
        return None;
    }
    steps.reverse();
    let mut patterns: Vec<char> = vec![];
    for (pattern, _) in &steps {
        if !patterns.contains(pattern) {
            patterns.push(*pattern);
        }
    }
    let replaced = patterns.into_iter().filter_map(|pattern| {
        let mut replaced = pattern.to_string();
        for (step_pattern, replacement) in &steps {
            replaced = replaced.replace(*step_pattern, replacement);
        }
        (replaced != pattern.to_string()).then_some((pattern, replaced))
    });
    Some((CharacterReplacements { replaced: replaced.collect() }, text))
}

fn replaced_step<'e>(
    foreign: &Foreign,
    arguments: &'e [Expression],
    steps: &mut Vec<(char, String)>,
) -> Option<&'e Expression> {
    let Foreign::Call { function, .. } = foreign else { return None };
    if *function != (GoFunction { package: GoPackage::Prim, name: "StringReplaceAll" }) {
        return None;
    }
    let [pattern, replacement, text] = arguments else { return None };
    let ExpressionKind::Literal(Literal::String(pattern)) = &pattern.kind else { return None };
    let ExpressionKind::Literal(Literal::String(replacement)) = &replacement.kind else {
        return None;
    };
    let [pattern] = pattern.as_bytes() else { return None };
    if !pattern.is_ascii() || replacement.contains('$') {
        return None;
    }
    steps.push((char::from(*pattern), replacement.clone()));
    Some(text)
}

fn counting_through(text: &GoExpression, body: Vec<GoStatement>) -> GoStatement {
    GoStatement::Counting {
        variable: "index".into(),
        start: GoExpression::Integer(0),
        end: length(text.clone()),
        body,
    }
}

fn indexed_byte(text: &GoExpression, index: &GoExpression) -> GoExpression {
    GoExpression::Index { value: Box::new(text.clone()), index: Box::new(index.clone()) }
}

fn assign(target: &GoExpression, value: GoExpression) -> GoStatement {
    GoStatement::Assign { targets: vec![target.clone()], values: vec![value] }
}
