use std::path::PathBuf;

use vhdl_syntax::{
    parser::{self, error::SyntaxErr},
    syntax::DesignFileSyntax,
};

/// A single VHDL source file.
#[salsa::input(debug)]
pub struct SourceFile {
    #[returns(ref)]
    pub path: PathBuf,
    #[returns(ref)]
    pub text: Box<[u8]>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Parse {
    pub tree: DesignFileSyntax,
    pub errors: Vec<SyntaxErr>,
}

#[salsa::tracked(returns(ref))]
pub fn parse(db: &dyn salsa::Database, file: SourceFile) -> Parse {
    let (tree, errors) = parser::parse(file.text(db));
    Parse { tree, errors }
}
