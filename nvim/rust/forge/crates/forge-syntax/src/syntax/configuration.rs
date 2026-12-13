use tree_sitter::Parser;

use super::{SyntaxError, SyntaxLanguage};

/// Validates complete configuration documents without rewriting values or layout.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ConfigurationFormat {
    /// Strict JSON values.
    Json,
    /// JSON with comments and trailing commas.
    Jsonc,
    /// TOML tables and values.
    Toml,
    /// YAML documents with block scalars.
    Yaml,
    /// Well-formed XML documents and project manifests.
    Xml,
    /// Git ignore patterns retained verbatim, including comments, escapes, and negation.
    Gitignore,
}

impl ConfigurationFormat {
    /// Decode JSONC values, ignoring one leading encoding marker without changing source text.
    pub fn json_value(text: &str) -> Result<serde_json::Value, SyntaxError> {
        Self::decode_json(text)
    }

    /// Decode a JSONC configuration into the fields a particular tool understands.
    pub fn decode_json<Config: serde::de::DeserializeOwned>(
        text: &str,
    ) -> Result<Config, SyntaxError> {
        jsonc_parser::parse_to_serde_value::<Config>(
            json_source(text),
            &jsonc_parser::ParseOptions::default(),
        )
        .map_err(|error| SyntaxError::Query(error.to_string()))
    }
    /// Select a configuration format by extension or recognized configuration filename.
    pub fn for_path(path: &str) -> Option<Self> {
        let normalized = path.replace('\\', "/").to_ascii_lowercase();
        let name = normalized.rsplit('/').next()?;
        if name == ".gitignore" {
            return Some(Self::Gitignore);
        }
        let extension = name.rsplit_once('.')?.1;
        match extension {
            "json"
                if name == "tsconfig.json"
                    || name.starts_with("tsconfig.")
                    || name == "jsconfig.json"
                    || name.starts_with("jsconfig.")
                    || normalized.starts_with(".vscode/")
                    || normalized.contains("/.vscode/") =>
            {
                Some(Self::Jsonc)
            }
            "json" => Some(Self::Json),
            "jsonc" => Some(Self::Jsonc),
            "toml" => Some(Self::Toml),
            "yaml" | "yml" => Some(Self::Yaml),
            "xml" | "csproj" | "fsproj" | "vbproj" | "props" | "targets" | "resx" | "plist"
            | "xsd" | "xsl" | "xslt" => Some(Self::Xml),
            _ => None,
        }
    }

    /// Return the native inspection filetype independently of grammar availability.
    pub fn name(self) -> &'static str {
        match self {
            Self::Json => "json",
            Self::Jsonc => "jsonc",
            Self::Toml => "toml",
            Self::Yaml => "yaml",
            Self::Xml => "xml",
            Self::Gitignore => "gitignore",
        }
    }

    /// Reject malformed configuration while preserving the caller's exact text.
    pub fn validate(self, path: &str, text: &str) -> Result<(), SyntaxError> {
        let invalid = |error: String| {
            SyntaxError::Query(format!(
                "invalid {} configuration in {path}: {error}",
                self.name()
            ))
        };
        match self {
            Self::Gitignore => {
                if text.contains('\0') {
                    return Err(invalid("NUL is not allowed".into()));
                }
            }
            Self::Json => {
                serde_json::from_str::<serde_json::Value>(json_source(text))
                    .map_err(|error| invalid(error.to_string()))?;
            }
            Self::Jsonc => {
                let text = json_source(text);
                let options = jsonc_parser::ParseOptions {
                    allow_comments: true,
                    allow_trailing_commas: true,
                    allow_loose_object_property_names: false,
                    allow_missing_commas: false,
                    allow_single_quoted_strings: false,
                    allow_hexadecimal_numbers: false,
                    allow_unary_plus_numbers: false,
                    allow_bare_decimal_point_numbers: false,
                    allow_non_finite_numbers: false,
                    allow_extended_string_escapes: false,
                };
                if text.trim().is_empty() {
                    return Err(invalid("expected a JSON value".into()));
                }
                jsonc_parser::parse_to_serde_value::<serde_json::Value>(text, &options)
                    .map_err(|error| invalid(error.to_string()))?;
            }
            Self::Toml => {
                toml::from_str::<toml::Value>(text).map_err(|error| invalid(error.to_string()))?;
            }
            Self::Yaml => {
                let mut parser = Parser::new();
                parser
                    .set_language(&SyntaxLanguage::Yaml.grammar())
                    .map_err(|error| invalid(error.to_string()))?;
                let tree = parser
                    .parse(text, None)
                    .ok_or_else(|| invalid("parsing was cancelled".into()))?;
                if tree.root_node().has_error() {
                    return Err(invalid("invalid YAML syntax".into()));
                }
            }
            Self::Xml => {
                roxmltree::Document::parse_with_options(
                    text,
                    roxmltree::ParsingOptions {
                        allow_dtd: true,
                        ..Default::default()
                    },
                )
                .map_err(|error| invalid(error.to_string()))?;
            }
        }
        Ok(())
    }
}

/// Borrow JSON after one leading encoding marker without rewriting the caller's document.
fn json_source(text: &str) -> &str {
    // RFC 8259 section 8.1 permits parsers to ignore a BOM instead of rejecting the document.
    text.strip_prefix('\u{feff}').unwrap_or(text)
}
