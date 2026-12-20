use crate::matching::{Decision, MatchingRule};
use forge_syntax::syntax::normalized::Kind;

#[derive(Clone, Copy)]
pub(crate) enum Rule {
    DeclarationIdentity,
    SignatureSimilarity,
    BodySimilarity,
    EnclosingScope,
    AssignmentTarget,
    CallIdentity,
    CallbackIdentity,
    FieldIdentity,
    RecordKey,
}

pub(crate) struct Features<'a> {
    pub(crate) kind: Kind,
    pub(crate) same_owner: bool,
    pub(crate) names: [&'a str; 2],
    pub(crate) bodies: [&'a str; 2],
}

impl MatchingRule<Features<'_>> for Rule {
    fn labels(&self) -> [&'static str; 3] {
        match self {
            Self::DeclarationIdentity => ["rule.structural.declaration_identity", "rule.structural.declaration_identity.weight", "rule.structural.declaration_identity.veto"],
            Self::SignatureSimilarity => ["rule.structural.signature_similarity", "rule.structural.signature_similarity.weight", "rule.structural.signature_similarity.veto"],
            Self::BodySimilarity => ["rule.structural.body_similarity", "rule.structural.body_similarity.weight", "rule.structural.body_similarity.veto"],
            Self::EnclosingScope => ["rule.structural.enclosing_scope", "rule.structural.enclosing_scope.weight", "rule.structural.enclosing_scope.veto"],
            Self::AssignmentTarget => ["rule.structural.assignment_target", "rule.structural.assignment_target.weight", "rule.structural.assignment_target.veto"],
            Self::CallIdentity => ["rule.structural.call_identity", "rule.structural.call_identity.weight", "rule.structural.call_identity.veto"],
            Self::CallbackIdentity => ["rule.structural.callback_identity", "rule.structural.callback_identity.weight", "rule.structural.callback_identity.veto"],
            Self::FieldIdentity => ["rule.structural.field_identity", "rule.structural.field_identity.weight", "rule.structural.field_identity.veto"],
            Self::RecordKey => ["rule.structural.record_key", "rule.structural.record_key.weight", "rule.structural.record_key.veto"],
        }
    }

    fn evaluate(&self, input: &Features<'_>) -> Decision {
        use Decision::*;
        use Kind::*;
        let identity = || if input.names[0] == input.names[1] { Weight(4) } else { Reject };
        match (self, input.kind) {
            (Self::EnclosingScope, _) if !input.same_owner => Reject,
            (Self::DeclarationIdentity, Function | Type) => identity(),
            (Self::AssignmentTarget, Binding | Assignment) => identity(),
            (Self::CallIdentity, Call) => identity(),
            (Self::CallbackIdentity, Return | Control) => Weight(1),
            (Self::RecordKey, Object) | (Self::FieldIdentity, Field) => identity(),
            (Self::BodySimilarity, _) if input.bodies[0] == input.bodies[1] => Weight(2),
            (Self::SignatureSimilarity, Function) if input.bodies[0].split('{').next() == input.bodies[1].split('{').next() => Weight(1),
            _ => Neutral,
        }
    }
}
