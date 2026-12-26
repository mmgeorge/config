//! Translate grammar nodes into lexical scope and reference decisions.

mod bash;
mod cpp;
mod go;
mod javascript;
mod kotlin;
mod lua;
mod rust;
mod typescript;

use super::Space;
use serde::Deserialize;
use tree_sitter::Node;

/// Select the binding rules shared by compatible grammars.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "lowercase")]
pub(in crate::syntax) enum BindingProfile {
    Bash,
    Cpp,
    Go,
    Javascript,
    Kotlin,
    Lua,
    /// Resolve Rust items, patterns and implementation receivers.
    Rust,
    /// Resolve TypeScript and TSX declarations and class receivers.
    Typescript,
}

impl BindingProfile {
    pub(super) fn rules(self) -> &'static Rules {
        match self {
            Self::Bash => &bash::RULES,
            Self::Cpp => &cpp::RULES,
            Self::Go => &go::RULES,
            Self::Javascript => &javascript::RULES,
            Self::Kotlin => &kotlin::RULES,
            Self::Lua => &lua::RULES,
            Self::Rust => &rust::RULES,
            Self::Typescript => &typescript::RULES,
        }
    }
}

/// The shared resolver selects one adapter per comparison, before walking any nodes.
#[derive(Clone, Copy)]
pub(super) struct Rules {
    pub(super) classify: for<'a> fn(Node<'a>) -> Action<'a>,
    pub(super) target: for<'a> fn(Node<'a>, &'a str) -> Option<Target<'a>>,
    constructors: &'static [&'static str],
    local: &'static str,
    type_wrapper: &'static str,
    pub(super) type_name: &'static str,
    pub(super) identifiers: &'static [&'static str],
    pub(super) pattern_names: &'static [&'static str],
    /// References nested in a binding pattern do not introduce names.
    pub(super) pattern_reference: for<'a> fn(Node<'a>) -> bool,
    /// References that simultaneously declare a public key.
    pub(super) shorthand: &'static [&'static str],
}

impl Rules {
    const LEXICAL: Self = Self {
        classify: |_| Action::Visit(Boundary::Same),
        target: |_, _| Some(Target::Lexical(Space::Value)),
        constructors: &[],
        local: "",
        type_wrapper: "",
        type_name: "",
        identifiers: &["identifier"],
        pattern_names: &["identifier"],
        pattern_reference: |_| false,
        shorthand: &[],
    };

    pub(super) fn constructor(&self, node: Node<'_>) -> bool {
        self.constructors.contains(&node.kind())
    }

    pub(super) fn receiver_type<'a>(&self, node: Node<'a>) -> Option<Node<'a>> {
        let ty = node.child_by_field_name("type")?;
        if ty.kind() == self.type_wrapper {
            ty.named_child(0)
        } else {
            Some(ty)
        }
    }

    pub(super) fn initializing(&self, declaration: Node<'_>, usage: Node<'_>) -> bool {
        declaration.kind() == self.local && usage.start_byte() < declaration.end_byte()
    }
}

/// Describe the work a node contributes to the shared binding index.
pub(super) enum Action<'a> {
    /// Ignore this subtree.
    Skip,
    /// Reserve imported names in the value and type namespaces.
    Import,
    /// Look up the identifier after collecting declarations.
    Identifier,
    /// Bind a simple name or mask a destructuring pattern.
    Declare(Option<Node<'a>>, Space, Boundary<'a>),
    /// Qualify a method name by a receiver type or argument type.
    Method { name: Node<'a>, qualifier: Node<'a> },
    /// Mask a pattern in its lexical owner.
    Pattern(Option<Node<'a>>, Boundary<'a>),
    /// Enter a scope or continue in the current one.
    Visit(Boundary<'a>),
}

/// Describe receiver inheritance at a lexical boundary.
pub(super) enum Boundary<'a> {
    /// Continue in the enclosing scope.
    Same,
    /// Open a scope with the enclosing receiver.
    Nested,
    /// Open a function that resets the receiver.
    Detached,
    /// Introduce a class receiver.
    Receiver,
    /// Associate a receiver with the implemented type and signature.
    Implementation {
        /// Type named by the implementation.
        ty: Option<Node<'a>>,
        /// First byte of the implementation body.
        body_start: usize,
        /// Whether the implementation directly contributes members to its type.
        inherent: bool,
    },
}

/// Describe how to locate a reference's declaration.
pub(super) enum Target<'a> {
    /// Search enclosing scopes.
    Lexical(Space),
    /// Search the current receiver.
    Receiver,
    /// Resolve the named receiver before looking up its member.
    Member(&'a str, Space),
    /// Resolve a method in its receiver's declaring scope.
    Method {
        receiver: &'a str,
        argument: Option<&'a str>,
    },
}
