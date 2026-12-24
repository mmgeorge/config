use serde::Deserialize;
use std::{collections::BTreeMap, error::Error, fmt::Write, fs, path::PathBuf};

use forge_rpc_policy as method_policy;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Contract {
    node: NodeContract,
    session: BTreeMap<String, Event>,
    provider: BTreeMap<String, Event>,
    request: BTreeMap<String, Event>,
    document: BTreeMap<String, Event>,
    methods: BTreeMap<String, method_policy::MethodPolicy>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct NodeContract {
    kind: Vec<String>,
    lifecycle: Vec<String>,
    display: Vec<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Event {
    #[serde(rename = "route")]
    _route: Route,
    required: BTreeMap<String, ExpectedType>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Route {
    Handle,
    Refresh,
    Ignore,
    Transport,
    Progress,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
enum ExpectedType {
    String,
    NullableString,
    Integer,
    Object,
    Array,
    Boolean,
}

fn main() -> Result<(), Box<dyn Error>> {
    let source = PathBuf::from("../../../forge/protocol_contract.json");
    println!("cargo:rerun-if-changed={}", source.display());
    let contract: Contract = serde_json::from_slice(&fs::read(source)?)?;
    let NodeContract {
        kind,
        lifecycle,
        display,
    } = contract.node;
    for vocabulary in [kind, lifecycle, display] {
        if vocabulary.is_empty() || vocabulary.iter().any(String::is_empty) {
            return Err("node vocabulary must contain nonempty names".into());
        }
    }
    let mut generated = String::new();
    for name in contract.request.keys() {
        if let Some(method) = name.strip_suffix(".progress")
            && !contract.methods.contains_key(method)
        {
            return Err(format!("progress event has no corresponding method: {name}").into());
        }
    }
    for (channel, events) in [
        ("Request", &contract.request),
        ("Session", &contract.session),
        ("Document", &contract.document),
    ] {
        writeln!(
            generated,
            "/// {channel} event names generated from the shared transport contract."
        )?;
        writeln!(
            generated,
            "#[derive(Clone, Copy, Debug, Eq, PartialEq)]\npub enum {channel}EventName {{"
        )?;
        for name in events.keys() {
            writeln!(generated, "{},", event_variant(name))?;
        }
        writeln!(
            generated,
            "}}\nimpl {channel}EventName {{\n/// Exact event name on the wire.\npub const fn as_str(self) -> &'static str {{ match self {{"
        )?;
        for name in events.keys() {
            writeln!(generated, "Self::{} => {name:?},", event_variant(name))?;
        }
        writeln!(generated, "}} }} }}")?;
    }
    writeln!(
        generated,
        "pub static METHODS: &[(&str, crate::method_policy::MethodPolicy)] = &["
    )?;
    for (name, policy) in contract.methods {
        if name.is_empty() {
            return Err("method names must be nonempty".into());
        }
        let session_access = if name.starts_with("session.active.") {
            if policy.session_context != method_policy::SessionContext::Required {
                return Err(format!("active session method requires a session ID: {name}").into());
            }
            method_policy::SessionAccess::Required
        } else if matches!(
            name.as_str(),
            "session.initialize" | "session.resume" | "session.new"
        ) {
            method_policy::SessionAccess::Acquire
        } else {
            method_policy::SessionAccess::None
        };
        if policy.session_access != session_access {
            return Err(format!("method session access disagrees with its namespace: {name}").into());
        }
        writeln!(
            generated,
            "({name:?}, crate::method_policy::MethodPolicy {{ session_context: crate::method_policy::SessionContext::{:?}, session_access: crate::method_policy::SessionAccess::{:?}, readiness: crate::method_policy::Readiness::{:?}, admission: crate::method_policy::Admission::{:?}, recovery: crate::method_policy::Recovery::{:?} }}),",
            policy.session_context,
            policy.session_access,
            policy.readiness,
            policy.admission,
            policy.recovery
        )?;
    }
    writeln!(generated, "];")?;
    for (channel, events) in [
        ("SESSION", contract.session),
        ("PROVIDER", contract.provider),
        ("REQUEST", contract.request),
        ("DOCUMENT", contract.document),
    ] {
        writeln!(generated, "static {channel}: &[Event] = &[")?;
        for (name, event) in events {
            if name.is_empty() {
                return Err("event names must be nonempty".into());
            }
            let Event {
                _route: _,
                required,
            } = event;
            writeln!(generated, "Event {{ name: {name:?}, required: &[")?;
            for (path, expected) in required {
                let segments = path.split('.').collect::<Vec<_>>();
                if segments.iter().any(|segment| segment.is_empty()) {
                    return Err(format!("invalid required field path: {path:?}").into());
                }
                let label = match expected {
                    ExpectedType::String => "string",
                    ExpectedType::NullableString => "nullable_string",
                    ExpectedType::Integer => "integer",
                    ExpectedType::Object => "object",
                    ExpectedType::Array => "array",
                    ExpectedType::Boolean => "boolean",
                };
                let accepts = match expected {
                    ExpectedType::String => {
                        "|value| value.as_str().is_some_and(|text| !text.is_empty())"
                    }
                    ExpectedType::NullableString => {
                        "|value| value.is_null() || value.as_str().is_some_and(|text| !text.is_empty())"
                    }
                    ExpectedType::Integer => {
                        "|value| value.as_u64().is_some_and(|number| number < (1 << 53))"
                    }
                    ExpectedType::Object => "Value::is_object",
                    ExpectedType::Array => "Value::is_array",
                    ExpectedType::Boolean => "Value::is_boolean",
                };
                writeln!(
                    generated,
                    "RequiredField {{ path: &{segments:?}, label: {path:?}, accepts: {accepts}, description: {label:?} }},"
                )?;
            }
            writeln!(generated, "] }},")?;
        }
        writeln!(generated, "];\n")?;
    }
    fs::write(
        PathBuf::from(std::env::var_os("OUT_DIR").ok_or("Cargo OUT_DIR is missing")?)
            .join("event_contract.rs"),
        generated,
    )?;
    Ok(())
}

fn event_variant(name: &str) -> String {
    // Keep the existing editor event name while naming the Rust variant for the send.
    if name == "status.delivery_timing" {
        return "StatusSendTiming".to_owned();
    }
    name.split(['.', '_'])
        .map(|part| {
            let mut characters = part.chars();
            characters.next().map_or_else(String::new, |first| {
                first.to_uppercase().chain(characters).collect()
            })
        })
        .collect()
}
