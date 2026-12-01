//! A program's own argonaut decoder of an object, read straight from text where a typed decoder
//! reaches it as a leaf (`emit::argonaut`). Such a decoder, `obj <- decodeJson json` and then
//! `obj .: "key"` reads, is the function
//!
//! ```text
//! \json -> case Argonaut(ObjectOf)(ordinary, json) of Right obj -> … Foreign.Object.lookup key obj …
//! ```
//!
//! whose Json is only turned into its object, and whose object is only looked up by constant
//! keys. Its body is emitted once more inside the leaf's decoder, the object read member by
//! member from the text and every member it does not look up skipped. A member that the body
//! only ever decodes to one type is decoded to it right there; any other is kept as a Json
//! whose arrays and objects stay text (`argonaut.ReadMember`). A lookup is then a test of that
//! member. What the body returns is what the program's decoder returns of the same object, so a
//! Left is still the decode failing, and the slow path reports argonaut's own errors; a member
//! decoded early that the body would not have looked at fails it the same way.

use rustc_hash::FxHashMap;
use smol_str::SmolStr;

use super::{Emitter, call, identifier_expression};
use crate::error::GoResult;
use crate::foreign::{Argonaut, Foreign, OBJECT_LOOKUP};
use crate::monomorphic::traversal::visit;
use crate::monomorphic::{
    Expression, ExpressionKind, Function, FunctionId, Literal, LocalId, PatternKind,
};
use crate::monotype::{Monotype, MonotypeId};
use crate::syntax::{GoCase, GoDefault, GoExpression, GoPackage, GoStatement, GoType};

/// A program's object decoder: its Json parameter, its object, the keys it looks up, and for
/// each key the decoding that is all it does with that member, if there is one.
pub(super) struct ObjectDecoder {
    pub(super) json: LocalId,
    pub(super) object: LocalId,
    pub(super) keys: Vec<SmolStr>,
    pub(super) decodings: Vec<Option<Decoding>>,
    /// The local each lookup binds its member to, and its key's position.
    pub(super) members: FxHashMap<LocalId, usize>,
}

/// The one way the body decodes a member: `Argonaut(Decode)` to this Either, with these leaves.
#[derive(Clone)]
pub(super) struct Decoding {
    pub(super) either: MonotypeId,
    pub(super) leaves: Vec<Expression>,
}

/// The object decoder being emitted from text, with the Go names of its members.
#[derive(Clone)]
pub(super) struct TextObject {
    pub(super) json: LocalId,
    pub(super) object: LocalId,
    pub(super) keys: Vec<SmolStr>,
    pub(super) members: String,
    /// For each key decoded early, the Go variable of its value.
    pub(super) decoded: Vec<Option<String>>,
    pub(super) bound: FxHashMap<LocalId, usize>,
    pub(super) decodings: Vec<Option<Decoding>>,
}

/// The program's object decoder that the function is, if it is one.
pub(super) fn object_decoder(id: FunctionId, function: &Function) -> Option<ObjectDecoder> {
    let [json] = function.parameters.as_slice() else { return None };
    let mut uses: FxHashMap<LocalId, usize> = FxHashMap::default();
    let mut turned = 0;
    let mut objects = vec![];
    let mut keys: Vec<SmolStr> = vec![];
    let mut members: FxHashMap<LocalId, usize> = FxHashMap::default();
    let mut recursive = false;
    let mut other_lookups = false;
    let key_of = |key: &str, keys: &mut Vec<SmolStr>| match keys.iter().position(|k| k == key) {
        Some(index) => index,
        None => {
            keys.push(key.into());
            keys.len() - 1
        }
    };
    visit(&function.body, &mut |expression| match &expression.kind {
        ExpressionKind::Local(local) => *uses.entry(*local).or_default() += 1,
        ExpressionKind::Function(callee) if *callee == id => recursive = true,
        ExpressionKind::Foreign { foreign: Foreign::Argonaut(Argonaut::ObjectOf), arguments } => {
            if matches!(arguments[1].kind, ExpressionKind::Local(local) if local == json.id) {
                turned += 1;
            }
        }
        ExpressionKind::Foreign { foreign, arguments } if foreign.calls(OBJECT_LOOKUP) => {
            match looked_up(arguments) {
                Some((key, object)) => {
                    objects.push(object);
                    key_of(key, &mut keys);
                }
                None => other_lookups = true,
            }
        }
        ExpressionKind::Case { scrutinees, alternatives } => {
            let [scrutinee] = scrutinees.as_slice() else { return };
            let ExpressionKind::Foreign { foreign, arguments } = &scrutinee.kind else { return };
            let Some((key, _)) = looked_up(arguments).filter(|_| foreign.calls(OBJECT_LOOKUP))
            else {
                return;
            };
            let index = key_of(key, &mut keys);
            for alternative in alternatives {
                for pattern in &alternative.patterns {
                    if let PatternKind::Constructor { arguments, .. } = &pattern.kind
                        && let [field] = arguments.as_slice()
                        && let PatternKind::Variable(local) = &field.kind
                    {
                        members.insert(local.id, index);
                    }
                }
            }
        }
        _ => {}
    });
    let object = *objects.first()?;
    let one_object = objects.iter().all(|&other| other == object);
    let looked_up_only = uses.get(&object).copied().unwrap_or(0) == objects.len();
    let turned_only = turned == 1 && uses.get(&json.id).copied().unwrap_or(0) == 1;
    if !(one_object && looked_up_only && turned_only && !recursive && !other_lookups) {
        return None;
    }
    let decodings = member_decodings(function, &keys, &members, &uses);
    Some(ObjectDecoder { json: json.id, object, keys, decodings, members })
}

/// The constant key and the object of a `Foreign.Object.lookup`.
fn looked_up(arguments: &[Expression]) -> Option<(&str, LocalId)> {
    match (&arguments.get(2)?.kind, &arguments.get(3)?.kind) {
        (ExpressionKind::Literal(Literal::String(key)), ExpressionKind::Local(object)) => {
            Some((key.as_str(), *object))
        }
        _ => None,
    }
}

/// For each key, the decoding that every use of every member bound to it is, if they agree.
fn member_decodings(
    function: &Function,
    keys: &[SmolStr],
    members: &FxHashMap<LocalId, usize>,
    uses: &FxHashMap<LocalId, usize>,
) -> Vec<Option<Decoding>> {
    let mut decoded: FxHashMap<LocalId, usize> = FxHashMap::default();
    let mut found: Vec<Option<Option<Decoding>>> = vec![None; keys.len()];
    visit(&function.body, &mut |expression| {
        let ExpressionKind::Foreign {
            foreign: Foreign::Argonaut(Argonaut::Decode { .. }),
            arguments,
        } = &expression.kind
        else {
            return;
        };
        let ExpressionKind::Local(member) = arguments[1].kind else { return };
        let Some(&index) = members.get(&member) else { return };
        *decoded.entry(member).or_default() += 1;
        let decoding = Decoding { either: expression.monotype, leaves: arguments[2..].to_vec() };
        found[index] = match found[index].take() {
            None => Some(Some(decoding)),
            Some(Some(known)) if known.either == decoding.either => Some(Some(known)),
            Some(_) => Some(None),
        };
    });
    for (member, &index) in members {
        let all = uses.get(member).copied().unwrap_or(0);
        if decoded.get(member).copied().unwrap_or(0) != all {
            found[index] = Some(None);
        }
    }
    found.into_iter().map(Option::flatten).collect()
}

impl<'p, Q> Emitter<'p, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// Within a program's object decoder emitted from text, `Argonaut(ObjectOf)` of its Json:
    /// the object's members it looks up read from the text, and the object itself, which only
    /// those lookups use, nil.
    pub(super) fn text_object(
        &mut self,
        json: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let Some(text) = self.argonaut_text.clone() else { return Ok(None) };
        if !matches!(json.kind, ExpressionKind::Local(local) if local == text.json) {
            return Ok(None);
        }
        self.import(GoPackage::Argonaut);
        let decoder = super::json::DECODER;
        let method = |name: &str| call(super::field(identifier_expression(decoder), name), vec![]);
        let member = |index: usize| GoExpression::Index {
            value: Box::new(identifier_expression(&text.members)),
            index: Box::new(GoExpression::Integer(index as i64)),
        };
        out.push(GoStatement::Variable {
            name: text.members.clone(),
            type_: GoType::Array(text.keys.len(), Box::new(GoType::Named("argonaut.Json".into()))),
            value: None,
        });
        let mut cases = vec![];
        for (index, key) in text.keys.iter().enumerate() {
            let read = call(
                GoExpression::qualified(GoPackage::Argonaut, "ReadMember"),
                vec![identifier_expression(decoder)],
            );
            let mut body = vec![];
            match &text.decoded[index] {
                Some(variable) => {
                    let outer = std::mem::replace(&mut self.reading_argonaut, true);
                    let value = self.decoded_member_type(index).and_then(|read| {
                        let type_ = self.go_type(read)?;
                        out.push(GoStatement::Variable {
                            name: variable.clone(),
                            type_,
                            value: None,
                        });
                        self.json_decode_plain(read)
                    });
                    self.reading_argonaut = outer;
                    body.push(GoStatement::Assign {
                        targets: vec![identifier_expression(variable)],
                        values: vec![value?],
                    });
                    body.push(GoStatement::Assign {
                        targets: vec![member(index)],
                        values: vec![GoExpression::qualified(GoPackage::Argonaut, "Decoded")],
                    });
                }
                None => body
                    .push(GoStatement::Assign { targets: vec![member(index)], values: vec![read] }),
            }
            cases.push(GoCase {
                values: vec![GoExpression::String(key.to_string())],
                body,
                line: None,
            });
        }
        let skip = GoDefault {
            covers: vec![],
            body: vec![GoStatement::Expression(method("Skip"))],
            line: None,
        };
        let switch = GoStatement::Switch { value: Some(method("Key")), cases, default: Some(skip) };
        let more = GoStatement::If {
            condition: GoExpression::Unary {
                operator: crate::syntax::GoUnaryOperator::Not,
                operand: Box::new(method("MoreMembers")),
            },
            then: vec![GoStatement::Break],
            otherwise: vec![],
        };
        out.push(GoStatement::If {
            condition: method("Object"),
            then: vec![GoStatement::Loop(vec![switch, more])],
            otherwise: vec![],
        });
        Ok(Some(GoExpression::nil()))
    }

    /// The type a member decoded early is decoded to.
    fn decoded_member_type(&mut self, index: usize) -> GoResult<MonotypeId> {
        let text = self.argonaut_text.as_ref();
        let either = text
            .and_then(|text| text.decodings[index].as_ref())
            .expect("invariant violated: a member decoded early has its decoding")
            .either;
        self.constructor_field_monotype(either, "Right", 0)
    }

    /// Within a program's object decoder emitted from text, a lookup of its object: the member
    /// read from the text, and whether there was one.
    pub(super) fn text_member(
        &mut self,
        foreign: &Foreign,
        arguments: &[Expression],
    ) -> Option<GoExpression> {
        let text = self.argonaut_text.as_ref()?;
        if !foreign.calls(OBJECT_LOOKUP) {
            return None;
        }
        let (key, object) = looked_up(arguments)?;
        if object != text.object {
            return None;
        }
        let index = text.keys.iter().position(|known| known == key)?;
        let member = GoExpression::Index {
            value: Box::new(identifier_expression(&text.members)),
            index: Box::new(GoExpression::Integer(index as i64)),
        };
        // The object, nil, goes along only so that Go sees the local the case bound used.
        let object = self.locals.get(&text.object).cloned().unwrap_or_else(GoExpression::nil);
        Some(call(GoExpression::qualified(GoPackage::Argonaut, "Member"), vec![member, object]))
    }

    /// Within a program's object decoder emitted from text, the decoding of a member that was
    /// decoded early: its value, the member going along only so that Go sees it used.
    pub(super) fn text_decoded_member(
        &mut self,
        json: &Expression,
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        let Some(text) = self.argonaut_text.as_ref() else { return Ok(None) };
        let ExpressionKind::Local(local) = json.kind else { return Ok(None) };
        let Some(&index) = text.bound.get(&local) else { return Ok(None) };
        let Some(variable) = text.decoded[index].clone() else { return Ok(None) };
        let member = self.value(json, out)?;
        let decoded = GoExpression::qualified(GoPackage::Argonaut, "Kept");
        Ok(Some(call(decoded, vec![member, identifier_expression(&variable)])))
    }

    /// Whether a monotype is one a member decoded early may have: one read by the decoder's
    /// method or its own decoder, with no locals.
    pub(super) fn decodes_early(&mut self, either: MonotypeId) -> GoResult<bool> {
        let read = self.constructor_field_monotype(either, "Right", 0)?;
        Ok(matches!(
            self.monotypes.get(read),
            Monotype::Int
                | Monotype::Number
                | Monotype::String
                | Monotype::Boolean
                | Monotype::Array(_)
                | Monotype::Record(_)
        ))
    }
}

impl<'p, Q> Emitter<'p, '_, '_, Q>
where
    Q: checking::ExternalQueries,
{
    /// `_caseJson` whose six cases each answer a constant boolean, such as argonaut's `isNull`
    /// that `.:?` tests a member with: `argonaut.IsKind(json, kinds)`, the cases answering true
    /// as bits, in place of six closures.
    pub(super) fn json_kind_test(
        &mut self,
        foreign: &Foreign,
        arguments: &[Expression],
        out: &mut Vec<GoStatement>,
    ) -> GoResult<Option<GoExpression>> {
        if !foreign.calls(crate::foreign::CASE_JSON) || arguments.len() != 7 {
            return Ok(None);
        }
        let mut kinds = 0;
        for (bit, case) in arguments[..6].iter().enumerate() {
            let ExpressionKind::Lambda { body, .. } = &case.kind else { return Ok(None) };
            match body.kind {
                ExpressionKind::Literal(Literal::Boolean(true)) => kinds |= 1 << bit,
                ExpressionKind::Literal(Literal::Boolean(false)) => {}
                _ => return Ok(None),
            }
        }
        self.import(GoPackage::Argonaut);
        let json = self.value(&arguments[6], out)?;
        let test = GoExpression::qualified(GoPackage::Argonaut, "IsKind");
        Ok(Some(call(test, vec![json, GoExpression::Integer(kinds)])))
    }
}
