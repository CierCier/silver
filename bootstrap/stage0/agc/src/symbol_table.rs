use rustc_hash::FxHashMap as HashMap;

pub type SymbolId = u64;

/// Stable small ids for symbol names, used as map keys by the type checker
/// and code generation.
#[derive(Debug, Default)]
pub struct CompilerSymbolTable {
    ids: HashMap<String, SymbolId>,
}

impl CompilerSymbolTable {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn intern(&mut self, key: String) -> SymbolId {
        let next = self.ids.len() as SymbolId;
        *self.ids.entry(key).or_insert(next)
    }
}
