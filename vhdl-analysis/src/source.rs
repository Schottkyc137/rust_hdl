use std::path::PathBuf;

use vhdl_syntax::{parser::error::SyntaxErr, syntax::DesignFileSyntax};

use crate::design_unit::LibraryUnit;

/// A unique source
#[salsa::input]
pub struct Source {
    /// The source-text
    pub text: Box<[u8]>,
    /// The canonical path of this source
    pub canonical_path: PathBuf,
}

#[salsa::tracked]
impl Source {
    #[salsa::tracked(returns(ref))]
    pub fn parse(self, db: &dyn salsa::Database) -> Ast<'_> {
        let (ast, diag) = vhdl_syntax::parser::parse(self.text(db));

        Ast::new(db, ast, self, diag)
    }
}

#[salsa::tracked]
pub struct Ast<'db> {
    #[tracked(returns(ref))]
    pub file: DesignFileSyntax,

    pub source: Source,

    #[tracked(returns(deref))]
    pub syntax_errs: Vec<SyntaxErr>,
}

#[salsa::tracked]
impl<'db> Ast<'db> {
    #[salsa::tracked(returns(ref))]
    pub fn library_units(self, db: &'db dyn salsa::Database) -> Vec<LibraryUnit<'db>> {
        self.file(db)
            .design_units()
            .filter_map(|u| u.library_unit())
            .enumerate()
            .filter_map(|(i, l)| LibraryUnit::from_ast(db, *self.source(db), i as u32, l))
            .collect()
    }
}
