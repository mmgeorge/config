//! Reserved adapter for TypeScript and JavaScript call analysis.

use forge_call_analysis::{Analysis, CallAnalyzer, Comparison};

pub struct TypeScriptAnalyzer;

impl CallAnalyzer for TypeScriptAnalyzer {
    fn supports(&self, _path: &str) -> bool {
        false
    }

    fn analyze(&self, _comparison: &Comparison) -> Result<Analysis, String> {
        todo!("Implement TypeScript call analysis before enabling dispatch")
    }
}
