use std::collections::HashMap;

use crate::{
    design_unit::{file_units, DesignUnitId, UnitKind},
    source::SourceFile,
    symbol::{CasedLatin1, Symbol},
};

/// The set of libraries, as declared by the project configuration.
#[salsa::input(debug)]
pub struct Project {
    #[returns(ref)]
    pub libraries: Vec<Library>,
}

#[salsa::tracked]
impl Project {
    pub fn library(self, db: &dyn salsa::Database, name: Symbol) -> Option<Library> {
        self.libraries(db)
            .iter()
            .find(|lib| Symbol::new(db, lib.name(db)) == name)
            .copied()
    }
}

#[salsa::input(debug)]
pub struct Library {
    /// The name of the library
    #[returns(ref)]
    pub name: Box<CasedLatin1>,
    /// Collection of source files for that library
    #[returns(ref)]
    pub files: Vec<SourceFile>,
}

#[salsa::tracked]
impl Library {
    #[salsa::tracked]
    pub fn primary(
        self,
        db: &'_ dyn salsa::Database,
        name: Symbol<'_>,
    ) -> Option<DesignUnitId<'_>> {
        library_units(db, self).primaries.get(&name).copied()
    }
}

#[derive(Debug, Default, Clone, PartialEq, Eq, salsa::SalsaValue)]
pub struct LibraryIndex<'db> {
    /// Primary entities such as entities, packages, and configurations
    pub primaries: HashMap<Symbol<'db>, DesignUnitId<'db>>,
    /// Secondary entities such as architectures, or package bodies
    pub secondaries: HashMap<(Symbol<'db>, Symbol<'db>), DesignUnitId<'db>>,
    pub duplicates: Vec<DuplicateUnit<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct DuplicateUnit<'db> {
    pub first: DesignUnitId<'db>,
    pub duplicate: DesignUnitId<'db>,
}

#[salsa::tracked(returns(ref))]
pub fn library_units<'db>(db: &'db dyn salsa::Database, library: Library) -> LibraryIndex<'db> {
    let mut index = LibraryIndex::default();
    for &file in library.files(db) {
        for header in file_units(db, file) {
            let id = DesignUnitId::new(db, file, header.index);
            let first = match header.kind {
                UnitKind::Primary { name, .. } => *index.primaries.entry(name).or_insert(id),
                UnitKind::Secondary { name, primary, .. } => {
                    *index.secondaries.entry((primary, name)).or_insert(id)
                }
            };
            if first != id {
                index.duplicates.push(DuplicateUnit {
                    first,
                    duplicate: id,
                });
            }
        }
    }
    index
}
