use std::collections::HashMap;

use crate::{
    design_unit::{Decl, decls_of_design}, source::{SourceFile, parse}, symbol::{CasedLatin1, Symbol},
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

#[derive(Debug, Default, Clone, PartialEq, Eq, salsa::SalsaValue)]
pub struct LibraryIndex<'db> {
    /// Primary entities such as entities, packages, and configurations
    pub primaries: HashMap<Symbol<'db>, Decl<'db>>,
}

pub fn file_units<'db>(db: &'db dyn salsa::Database, file: &SourceFile) -> Vec<Decl<'db>> {
    let p = parse(db, *file).clone();
    decls_of_design(db, p.tree)
}

pub fn library_units<'db>(db: &'db dyn salsa::Database, library: Library) -> Vec<Decl<'db>> {
    library
        .files(db)
        .iter()
        .flat_map(|file| file_units(db, file))
        .collect()
}
