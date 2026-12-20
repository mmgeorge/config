use crate::DeclarationDesign;
use crate::declaration::DeclarationDestination;
use forge_syntax::syntax::DeclarationRole;
use std::path::Path;

pub struct Symbol {
    pub destination: DeclarationDestination,
    pub capture: &'static str,
    qualified: String,
}

#[derive(Default)]
pub struct NarrativeSymbols {
    pub proposed: Vec<Symbol>,
    baseline: Vec<Symbol>,
}

impl NarrativeSymbols {
    pub fn new(design: &DeclarationDesign, workspace: &Path) -> crate::error::Result<Self> {
        Ok(Self {
            proposed: design
                .parsed()?
                .proposed
                .iter()
                .flat_map(|(path, text)| symbols(path, text, workspace))
                .collect(),
            baseline: design
                .baseline
                .iter()
                .flat_map(|(path, file)| symbols(path, &file.text, workspace))
                .collect(),
        })
    }

    pub fn matching(&self, name: &str) -> Vec<&Symbol> {
        let mut found = self
            .proposed
            .iter()
            .filter(|symbol| matches(symbol, name))
            .collect::<Vec<_>>();
        found.sort_by_key(|symbol| {
            (
                &symbol.destination.path,
                symbol.destination.line,
                symbol.destination.column,
            )
        });
        found
    }

    pub fn removed(&self, name: &str) -> bool {
        self.matching(name).is_empty() && self.baseline.iter().any(|symbol| matches(symbol, name))
    }

    /// Prefer the owning file's declaration and leave ambiguous external names unclassified.
    pub fn capture(&self, path: &str, side: &str, name: &str) -> Option<&'static str> {
        let symbols = if side == "baseline" {
            &self.baseline
        } else {
            &self.proposed
        };
        let matching = symbols
            .iter()
            .filter(|symbol| matches(symbol, name))
            .collect::<Vec<_>>();
        let local = matching
            .iter()
            .filter(|symbol| Path::new(&symbol.destination.path) == Path::new(path))
            .collect::<Vec<_>>();
        if !local.is_empty() {
            let capture = local[0].capture;
            return local
                .iter()
                .all(|symbol| symbol.capture == capture)
                .then_some(capture);
        }
        match matching.as_slice() {
            [symbol] => Some(symbol.capture),
            _ => None,
        }
    }
}

fn matches(symbol: &Symbol, name: &str) -> bool {
    let name = name.replace("::", ".");
    symbol.qualified == name || (!name.contains('.') && symbol.destination.name == name)
}

fn symbols(path: &str, text: &str, workspace: &Path) -> Vec<Symbol> {
    let Ok(index) = super::analysis::index(path, text) else {
        return Vec::new();
    };
    index
        .symbol
        .iter()
        .filter(|symbol| !symbol.parameter)
        .map(|symbol| {
            let capture = match symbol.role {
                DeclarationRole::Callable => "@function",
                DeclarationRole::Type => "@type",
                DeclarationRole::Module => "@module",
                DeclarationRole::Property => "@variable.member",
                DeclarationRole::Variant => "@constant",
                DeclarationRole::Value | DeclarationRole::Binding => "@variable",
            };
            let mut qualified = symbol.scope.clone();
            qualified.push(symbol.name.clone());
            Symbol {
                qualified: qualified.join("."),
                capture,
                destination: DeclarationDestination {
                    path: workspace.join(path).to_string_lossy().into_owned(),
                    line: symbol.position.line,
                    column: symbol.position.column,
                    name: symbol.name.clone(),
                    proposed: true,
                    module_file: false,
                },
            }
        })
        .collect()
}
