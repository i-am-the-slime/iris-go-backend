//! argonaut-codecs' `decodeJson` at a type the emitter can read text straight into: records,
//! arrays, Maybes, Ints, Numbers, Strings and Booleans, down to values of other types, its
//! leaves, whose own `decodeJson` the program has. Such a `decodeJson` is
//! `\json -> Foreign::Argonaut(Decode)(ordinary, json, leaf decoders…)`: the ordinary decoder
//! applied to the Json, carrying what the fork's `decodeJsonStringWith` needs to read the text
//! itself (`simplify::argonaut`, `emit::argonaut`).

use checking::TypeId;
use files::FileId;
use indexing::TermItemId;

use super::{Scope, Specializer};
use crate::dictionary::{Dictionary, InstanceDictionary};
use crate::error::GoResult;
use crate::foreign::{Argonaut, Foreign};
use crate::monomorphic::{Expression, ExpressionKind};
use crate::monotype::{Monotype, MonotypeId};
use crate::types::Substitution;

const CLASS_MODULE: &str = "Data.Argonaut.Decode.Class";

/// A value of a type that the typed decoding does not read itself: its type and its
/// `decodeJson` dictionary.
struct Leaf {
    type_id: TypeId,
    dictionary: Dictionary,
}

impl<'q, Q> Specializer<'q, Q>
where
    Q: checking::ExternalQueries,
{
    /// `decodeJson` at the dictionary, as a typed decoder, when it is argonaut-codecs' own
    /// `decodeJson` of a type the emitter reads.
    pub(super) fn argonaut_decoder(
        &mut self,
        scope: &mut Scope,
        member: (FileId, TermItemId),
        (module, name): (&str, &str),
        instance: &InstanceDictionary,
        monotype: MonotypeId,
    ) -> GoResult<Option<Expression>> {
        if (module, name) != (CLASS_MODULE, "decodeJson") || self.argonaut_ordinary {
            return Ok(None);
        }
        let root = Dictionary::Instance(std::sync::Arc::new(instance.clone()));
        if self.is_object_of_json(instance)? {
            return self.argonaut_object_of(scope, member, root, monotype).map(Some);
        }
        let mut leaves = vec![];
        if !self.argonaut_reads(&root, None, &mut leaves)? {
            return Ok(None);
        }
        let Some((json, either)) = self.monotypes.function_parts(monotype) else {
            return Ok(None);
        };
        let Monotype::Data(either_data) = self.monotypes.get(either).clone() else {
            return Ok(None);
        };
        self.argonaut_ordinary = true;
        let ordinary =
            self.member_reference(scope, member, root, &Substitution::default(), vec![], monotype);
        let mut decoders = vec![];
        for leaf in leaves {
            let Some(&error) = either_data.arguments.first() else { break };
            let mut data = either_data.clone();
            data.arguments = std::sync::Arc::from([error, leaf.type_id]);
            let result = self.monotypes.intern(Monotype::Data(data));
            let leaf_monotype = self.monotypes.function(json, result);
            let decoder = self.member_reference(
                scope,
                member,
                leaf.dictionary,
                &Substitution::default(),
                vec![],
                leaf_monotype,
            );
            match decoder {
                Ok(decoder) => decoders.push(decoder),
                Err(failure) => {
                    self.argonaut_ordinary = false;
                    return Err(failure);
                }
            }
        }
        self.argonaut_ordinary = false;
        let ordinary = ordinary?;
        let parameter = self.fresh_local("json".into(), json);
        let foreign = Foreign::Argonaut(Argonaut::Decode { leaves: decoders.len() }).interned();
        let mut arguments = vec![ordinary, parameter.expression()];
        arguments.extend(decoders);
        let body = Expression::new(ExpressionKind::Foreign { foreign, arguments }, either);
        Ok(Some(self.lambda(vec![parameter], body)))
    }

    /// Whether the instance is argonaut-codecs' `decodeJson` to `Object Json`.
    fn is_object_of_json(&mut self, instance: &InstanceDictionary) -> GoResult<bool> {
        let own = |specializer: &mut Self, instance: &InstanceDictionary, expected: &str| {
            let (module, _) = specializer.instance_declaration(instance.origin)?;
            let name = specializer.instance_name(instance.origin)?;
            GoResult::Ok(module.name == CLASS_MODULE && name == expected)
        };
        if !own(self, instance, "decodeForeignObject")? {
            return Ok(false);
        }
        match instance.context.first() {
            Some(Dictionary::Instance(inner)) => own(self, inner, "decodeJsonJson"),
            _ => Ok(false),
        }
    }

    /// `\json -> Foreign::Argonaut(ObjectOf)(ordinary, json)`.
    fn argonaut_object_of(
        &mut self,
        scope: &mut Scope,
        member: (FileId, TermItemId),
        root: Dictionary,
        monotype: MonotypeId,
    ) -> GoResult<Expression> {
        self.argonaut_ordinary = true;
        let ordinary =
            self.member_reference(scope, member, root, &Substitution::default(), vec![], monotype);
        self.argonaut_ordinary = false;
        let ordinary = ordinary?;
        let Some((json, either)) = self.monotypes.function_parts(monotype) else {
            return Ok(ordinary);
        };
        let parameter = self.fresh_local("json".into(), json);
        let foreign = Foreign::Argonaut(Argonaut::ObjectOf).interned();
        let arguments = vec![ordinary, parameter.expression()];
        let body = Expression::new(ExpressionKind::Foreign { foreign, arguments }, either);
        Ok(self.lambda(vec![parameter], body))
    }

    /// Whether the decoding reads a value by the dictionary itself, a record, array, Maybe or
    /// scalar, collecting the values below it that it does not as leaves. The root must be
    /// read itself; `type_id` is the type of any other value.
    fn argonaut_reads(
        &mut self,
        dictionary: &Dictionary,
        type_id: Option<TypeId>,
        leaves: &mut Vec<Leaf>,
    ) -> GoResult<bool> {
        let Dictionary::Instance(instance) = dictionary else { return Ok(false) };
        let (module, _) = self.instance_declaration(instance.origin)?;
        let name = self.instance_name(instance.origin)?;
        let own = module.name == CLASS_MODULE;
        let leaf = |leaves: &mut Vec<Leaf>| match type_id {
            Some(type_id) => {
                leaves.push(Leaf { type_id, dictionary: dictionary.clone() });
                Ok(true)
            }
            None => Ok(false),
        };
        if !own {
            return leaf(leaves);
        }
        let element = |instance: &InstanceDictionary| {
            Some((instance.context.first()?.clone(), *instance.types.first()?))
        };
        match name.as_str() {
            "decodeJsonInt" | "decodeJsonNumber" | "decodeJsonString" | "decodeJsonBoolean" => {
                Ok(true)
            }
            "decodeArray" | "decodeJsonMaybe" | "decodeFieldMaybe" | "decodeFieldId" => {
                let Some((inner, inner_type)) = element(instance) else { return Ok(false) };
                self.argonaut_reads(&inner, Some(inner_type), leaves)
            }
            "decodeRecord" => {
                let Some(fields) = instance.context.first() else { return Ok(false) };
                self.argonaut_reads(fields, None, leaves)
            }
            "gDecodeJsonNil" => Ok(true),
            "gDecodeJsonCons" => {
                let [field, rest, ..] = instance.context.as_ref() else { return Ok(false) };
                Ok(self.argonaut_reads(field, None, leaves)?
                    && self.argonaut_reads(rest, None, leaves)?)
            }
            _ => leaf(leaves),
        }
    }
}
