use crate::{
    declaration::{declarations_of_primary, Declaration},
    source::Source,
    symbol::Symbol,
};

use vhdl_syntax::syntax::{
    LibraryUnitSyntax, NameDesignatorSyntax, NameSyntax, NameTailSyntax, PrefixSyntax,
    PrimaryUnitSyntax, SecondaryUnitSyntax, SuffixSyntax, SyntaxToken,
};

#[salsa::tracked]
pub struct PrimaryUnit<'db> {
    pub source: Source,
    index: u32,
    pub name: Symbol<'db>,
    pub kind: PrimaryUnitKind,
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub enum PrimaryUnitKind {
    Entity,
    Configuration,
    Package,
    PackageInstantiation,
    Context,
}

#[salsa::tracked]
pub struct SecondaryUnit<'db> {
    pub name: Symbol<'db>,
    pub kind: SecondaryUnitKind,
    /// The primary unit symbol.
    /// If the name has errors, the primary name is `None`.
    pub primary: Option<Symbol<'db>>,
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub enum SecondaryUnitKind {
    ArchitectureBody,
    PackageBody,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue, salsa::Supertype)]
pub enum LibraryUnit<'db> {
    Primary(PrimaryUnit<'db>),
    Secondary(SecondaryUnit<'db>),
}

impl<'db> LibraryUnit<'db> {
    pub fn from_ast(
        db: &'db dyn salsa::Database,
        source: Source,
        index: u32,
        ast: LibraryUnitSyntax,
    ) -> Option<LibraryUnit<'db>> {
        match ast {
            LibraryUnitSyntax::PrimaryUnit(primary) => {
                map_primary(db, source, primary, index).map(LibraryUnit::Primary)
            }
            LibraryUnitSyntax::SecondaryUnit(SecondaryUnitSyntax::ArchitectureBody(arch)) => {
                let arch_sym =
                    Symbol::from_token(db, &arch.architecture_preamble()?.identifier_token()?);
                let primary_unit = entity_name(db, &arch.architecture_preamble()?.name()?);
                Some(LibraryUnit::Secondary(SecondaryUnit::new(
                    db,
                    arch_sym,
                    SecondaryUnitKind::ArchitectureBody,
                    primary_unit,
                )))
            }
            LibraryUnitSyntax::SecondaryUnit(SecondaryUnitSyntax::SecondaryUnitPackageBody(
                pkg,
            )) => {
                let pkg_sym = Symbol::from_token(
                    db,
                    &pkg.package_body()?.package_body_preamble()?.simple_name()?,
                );
                Some(LibraryUnit::Secondary(SecondaryUnit::new(
                    db,
                    pkg_sym,
                    SecondaryUnitKind::PackageBody,
                    Some(pkg_sym),
                )))
            }
        }
    }
}

#[salsa::tracked]
impl<'db> LibraryUnit<'db> {
    pub fn declarations(self, db: &'db dyn salsa::Database) -> &'db Vec<Declaration<'db>> {
        match self {
            LibraryUnit::Primary(primary_unit) => primary_unit.declarations(db),
            LibraryUnit::Secondary(_secondary_unit) => todo!(),
        }
    }
}

fn token_to_primary<'db>(
    db: &'db dyn salsa::Database,
    source: Source,
    index: u32,
    token: &SyntaxToken,
    kind: PrimaryUnitKind,
) -> Option<PrimaryUnit<'db>> {
    let sym = Symbol::from_token(db, token);
    Some(PrimaryUnit::new(db, source, index, sym, kind))
}

pub fn map_primary(
    db: &dyn salsa::Database,
    source: Source,
    primary_unit: PrimaryUnitSyntax,
    index: u32,
) -> Option<PrimaryUnit<'_>> {
    match primary_unit {
        PrimaryUnitSyntax::EntityDeclaration(entity) => token_to_primary(
            db,
            source,
            index,
            &entity.entity_declaration_preamble()?.identifier_token()?,
            PrimaryUnitKind::Entity,
        ),
        PrimaryUnitSyntax::ConfigurationDeclaration(config) => token_to_primary(
            db,
            source,
            index,
            &config
                .configuration_declaration_preamble()?
                .identifier_token()?,
            PrimaryUnitKind::Configuration,
        ),
        PrimaryUnitSyntax::ContextDeclaration(ctx) => token_to_primary(
            db,
            source,
            index,
            &ctx.context_declaration_preamble()?.identifier_token()?,
            PrimaryUnitKind::Context,
        ),
        PrimaryUnitSyntax::PrimaryUnitPackageDeclaration(pkg) => token_to_primary(
            db,
            source,
            index,
            &pkg.package_declaration()?
                .package_preamble()?
                .identifier_token()?,
            PrimaryUnitKind::Package,
        ),
        PrimaryUnitSyntax::PackageInstantiationDeclarationPrimaryUnit(inst) => token_to_primary(
            db,
            source,
            index,
            &inst
                .package_instantiation_declaration()?
                .package_instantiation_preamble()?
                .identifier_token()?,
            PrimaryUnitKind::PackageInstantiation,
        ),
    }
}

// TODO: Think about constraining this in the AST already.
// Legally, the only allowed names are `lib.ident` or just `ident`
fn entity_name<'db>(db: &'db dyn salsa::Database, name: &NameSyntax) -> Option<Symbol<'db>> {
    if name.range_constraint().is_some() {
        return None;
    }
    match name.prefix()? {
        PrefixSyntax::ExternalName(_) => return None,
        PrefixSyntax::NameDesignatorPrefix(prefix) => match prefix.name_designator()? {
            NameDesignatorSyntax::Identifier(syntax_token) => {
                let mut tail = name.name_tails();
                let Some(element) = tail.next() else {
                    return Some(Symbol::from_token(db, &syntax_token));
                };
                if tail.next().is_some() {
                    return None;
                }
                match element {
                    NameTailSyntax::SelectedName(name) => match name.suffix()? {
                        SuffixSyntax::SimpleName(token) => {
                            return Some(Symbol::from_token(db, &token))
                        }
                        _ => return None,
                    },
                    _ => return None,
                }
            }
            _ => return None,
        },
    }
}

impl<'db> PrimaryUnit<'db> {
    pub fn syntax(self, db: &'db dyn salsa::Database) -> PrimaryUnitSyntax {
        let unit = self
            .source(db)
            .parse(db)
            .file(db)
            .design_units()
            .nth(*self.index(db) as usize)
            .and_then(|u| u.library_unit());
        match unit {
            Some(LibraryUnitSyntax::PrimaryUnit(p)) => p,
            _ => unreachable!("index and kind are derived from the same tree"),
        }
    }
}

#[salsa::tracked]
impl<'db> PrimaryUnit<'db> {
    #[salsa::tracked(returns(ref))]
    pub fn declarations(self, db: &'db dyn salsa::Database) -> Vec<Declaration<'db>> {
        let syntax = self.syntax(db);
        declarations_of_primary(db, syntax, *self.source(db))
    }
}
