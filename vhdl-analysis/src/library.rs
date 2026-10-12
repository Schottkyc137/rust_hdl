use std::collections::HashMap;

use vhdl_syntax::latin_1::Latin1String;

use crate::{
    design_unit::{LibraryUnit, PrimaryUnit},
    source::Source,
    symbol::Symbol,
};

/// A logical library under a given name with the provided sources
#[salsa::input]
pub struct Library {
    /// TODO: Should either be a `CasedLatin1String` or private to only compare case-insensitively
    pub name: Latin1String,
    pub files: Vec<Source>,
}

#[salsa::tracked]
impl Library {
    #[salsa::tracked]
    pub fn primary_units_by_name(
        self,
        db: &dyn salsa::Database,
    ) -> HashMap<Symbol<'_>, PrimaryUnit<'_>> {
        let mut units = HashMap::new();
        for &source in self.files(db) {
            let ast = source.parse(db);
            for &unit in ast.library_units(db) {
                match unit {
                    LibraryUnit::Primary(unit) => {
                        units.insert(*unit.name(db), unit);
                    }
                    LibraryUnit::Secondary(_) => {}
                }
            }
        }
        units
    }

    pub fn primary_unit<'db>(
        self,
        db: &'db dyn salsa::Database,
        unit: Symbol<'db>,
    ) -> Option<PrimaryUnit<'db>> {
        self.primary_units_by_name(db).get(&unit).copied()
    }
}
