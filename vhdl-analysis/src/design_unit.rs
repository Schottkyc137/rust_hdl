use std::collections::HashMap;

use vhdl_syntax::syntax::{
    AliasDeclarationSyntax, AttributeDeclarationSyntax, AttributeSpecificationSyntax,
    ComponentDeclarationSyntax, ConstantDeclarationSyntax, DesignatorSyntax, FileDeclarationSyntax,
    GroupDeclarationSyntax, GroupTemplateDeclarationSyntax, LibraryClauseSyntax, LibraryUnitSyntax,
    NameDesignatorSyntax, NameSyntax, NameTailSyntax, PackageDeclarationItemSyntax,
    PackageDeclarationSyntax, PackageDeclarativeItemSyntax,
    PackageInstantiationDeclarationItemSyntax, PrefixSyntax, PrimaryUnitSyntax,
    SecondaryUnitSyntax, SignalDeclarationSyntax, SubprogramDeclarationSyntax,
    SubprogramInstantiationDeclarationSyntax, SubprogramSpecificationSyntax,
    SubtypeDeclarationSyntax, SyntaxToken, TypeDeclarationSyntax, UseClauseSyntax,
    VariableDeclarationSyntax,
};

use crate::{
    library::{Library, Project},
    source::{parse, SourceFile},
    symbol::Symbol,
};

/// Identifies a design unit
#[salsa::tracked(debug)]
pub struct DesignUnitId<'db> {
    pub file: SourceFile,
    /// Index into [`DesignFileSyntax::design_units`](vhdl_syntax::syntax::DesignFileSyntax::design_units).
    #[tracked(returns(copy))]
    pub index: u32,
}

/// The name-level summary of a design unit.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct UnitHeader<'db> {
    pub index: u32,
    pub kind: UnitKind<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum UnitKind<'db> {
    Primary {
        kind: PrimaryUnitKind,
        name: Symbol<'db>,
    },
    Secondary {
        kind: SecondaryUnitKind,
        name: Symbol<'db>,
        primary: Symbol<'db>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PrimaryUnitKind {
    Entity,
    Configuration,
    Package,
    PackageInstantiation,
    Context,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SecondaryUnitKind {
    Architecture,
    PackageBody,
}

/// The headers of all design units in `file` whose name could be determined.
#[salsa::tracked(returns(ref))]
pub fn file_units<'db>(db: &'db dyn salsa::Database, file: SourceFile) -> Vec<UnitHeader<'db>> {
    parse(db, file)
        .tree
        .design_units()
        .enumerate()
        .filter_map(|(index, unit)| {
            let kind = unit_kind(db, unit.library_unit()?)?;
            Some(UnitHeader {
                index: index as u32,
                kind,
            })
        })
        .collect()
}

fn unit_kind<'db>(db: &'db dyn salsa::Database, unit: LibraryUnitSyntax) -> Option<UnitKind<'db>> {
    let primary = |kind, token: SyntaxToken| UnitKind::Primary {
        kind,
        name: Symbol::from_token(db, &token),
    };
    Some(match unit {
        LibraryUnitSyntax::PrimaryUnit(unit) => match unit {
            PrimaryUnitSyntax::EntityDeclaration(entity) => primary(
                PrimaryUnitKind::Entity,
                entity.entity_declaration_preamble()?.identifier_token()?,
            ),
            PrimaryUnitSyntax::ConfigurationDeclaration(config) => primary(
                PrimaryUnitKind::Configuration,
                config
                    .configuration_declaration_preamble()?
                    .identifier_token()?,
            ),
            PrimaryUnitSyntax::PrimaryUnitPackageDeclaration(pkg) => primary(
                PrimaryUnitKind::Package,
                pkg.package_declaration()?
                    .package_preamble()?
                    .identifier_token()?,
            ),
            PrimaryUnitSyntax::PackageInstantiationDeclarationPrimaryUnit(inst) => primary(
                PrimaryUnitKind::PackageInstantiation,
                inst.package_instantiation_declaration()?
                    .package_instantiation_preamble()?
                    .identifier_token()?,
            ),
            PrimaryUnitSyntax::ContextDeclaration(ctx) => primary(
                PrimaryUnitKind::Context,
                ctx.context_declaration_preamble()?.identifier_token()?,
            ),
        },
        LibraryUnitSyntax::SecondaryUnit(unit) => match unit {
            SecondaryUnitSyntax::ArchitectureBody(arch) => {
                let preamble = arch.architecture_preamble()?;
                UnitKind::Secondary {
                    kind: SecondaryUnitKind::Architecture,
                    name: Symbol::from_token(db, &preamble.identifier_token()?),
                    primary: simple_name(db, &preamble.name()?)?,
                }
            }
            SecondaryUnitSyntax::SecondaryUnitPackageBody(body) => {
                let name = Symbol::from_token(
                    db,
                    &body
                        .package_body()?
                        .package_body_preamble()?
                        .simple_name()?,
                );
                UnitKind::Secondary {
                    kind: SecondaryUnitKind::PackageBody,
                    name,
                    primary: name,
                }
            }
        },
    })
}

/// The symbol of `name` if it is a plain identifier.
fn simple_name<'db>(db: &'db dyn salsa::Database, name: &NameSyntax) -> Option<Symbol<'db>> {
    if name.name_tails().next().is_some() || name.range_constraint().is_some() {
        return None;
    }
    match name.prefix()? {
        PrefixSyntax::NameDesignatorPrefix(prefix) => match prefix.name_designator()? {
            NameDesignatorSyntax::Identifier(token) => Some(Symbol::from_token(db, &token)),
            _ => None,
        },
        PrefixSyntax::ExternalName(_) => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DeclKind {
    Type,
    Subtype,
    Object,
    Interface,
    Alias,
    Attribute,
    Component,
    GroupTemplate,
    Group,
    Entity,
    Configuration,
    Subprogram,
    SubprogramInstantiation,
    Package,
    PackageInstantiation,
    PrimaryUnit,
    ArchitectureBody,
    PslProperty,
    PslSequence,
    EnumerationLiteral,
    PrimaryUnitPhysical,
    SecondaryUnitPhysical,
    RecordElement,
    LoopParameter,
    Label,
    Library,
}

#[derive(Debug, Clone, PartialEq, Eq, salsa::SalsaValue)]
pub struct Decl<'db> {
    designator: Symbol<'db>,
    kind: DeclKind,
    // node: AstPtr
}

impl<'db> Decl<'db> {
    pub fn new(designator: Symbol<'db>, kind: DeclKind) -> Decl<'db> {
        Decl { designator, kind }
    }

    pub fn designator(&self) -> Symbol<'db> {
        self.designator
    }

    pub fn kind(&self) -> DeclKind {
        self.kind
    }
}

#[salsa::tracked]
pub fn decls_of_unit<'db>(db: &'db dyn salsa::Database, unit: DesignUnitId<'db>) -> Vec<Decl<'db>> {
    let ast = parse(db, *unit.file(db));
    let Some(unit) = ast.tree.design_units().nth(*unit.index(db) as usize) else {
        return Vec::default();
    };
    match unit.library_unit() {
        Some(LibraryUnitSyntax::PrimaryUnit(PrimaryUnitSyntax::PrimaryUnitPackageDeclaration(
            package,
        ))) => {
            let Some(package) = package.package_declaration() else {
                return Vec::default();
            };
            decls_of_package(db, package)
        }
        Some(_) => Vec::default(),
        None => Vec::default(),
    }
}

fn decls_of_package<'db>(
    db: &'db dyn salsa::Database,
    package: PackageDeclarationSyntax,
) -> Vec<Decl<'db>> {
    let Some(declarative_part) = package.package_declarative_part() else {
        return Vec::default();
    };
    let mut all_decls = Vec::new();
    for item in declarative_part.package_declarative_items() {
        collect_decls_of_item(db, item, &mut all_decls);
    }
    all_decls
}

fn collect_decls_of_item<'db>(
    db: &'db dyn salsa::Database,
    item: PackageDeclarativeItemSyntax,
    decls: &mut Vec<Decl<'db>>,
) {
    type PDI = PackageDeclarativeItemSyntax;
    match item {
        PDI::SubprogramDeclaration(decl) => {
            decls.extend(subprogram_decl(db, decl));
        }
        PDI::SubprogramInstantiationDeclaration(decl) => {
            decls.extend(subprogram_instantiation_decl(db, decl));
        }
        PDI::PackageDeclarationItem(decl) => {
            decls.extend(package_item_decl(db, decl));
        }
        PDI::PackageInstantiationDeclarationItem(decl) => {
            decls.extend(package_instantiation_decl(db, decl));
        }
        PDI::TypeDeclaration(decl) => {
            decls.extend(type_declaration_decl(db, decl));
        }
        PDI::SubtypeDeclaration(decl) => {
            decls.extend(subtype_declaration_decl(db, decl));
        }
        PDI::ConstantDeclaration(decl) => decls.extend(constant_declaration_decl(db, decl)),
        PDI::SignalDeclaration(decl) => decls.extend(signal_declaration_decl(db, decl)),
        PDI::VariableDeclaration(decl) => decls.extend(variable_declaration_decl(db, decl)),
        PDI::FileDeclaration(decl) => decls.extend(file_declaration_decl(db, decl)),
        PDI::AliasDeclaration(decl) => decls.extend(alias_declaration_decl(db, decl)),
        PDI::ComponentDeclaration(decl) => decls.extend(component_declaration_decl(db, decl)),
        PDI::AttributeDeclaration(decl) => decls.extend(attribute_declaration_decl(db, decl)),
        PDI::AttributeSpecification(decl) => decls.extend(attribute_specification_decl(db, decl)),
        PDI::GroupTemplateDeclaration(decl) => decls.extend(group_template_decl(db, decl)),
        PDI::GroupDeclaration(decl) => decls.extend(group_declaration_decl(db, decl)),
        PDI::DisconnectionSpecification(_) | PDI::UseClauseDeclaration(_) => {}
    }
}

fn group_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: GroupDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(db, item.identifier_token()?, DeclKind::Group))
}

fn group_template_decl<'db>(
    db: &'db dyn salsa::Database,
    item: GroupTemplateDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::GroupTemplate,
    ))
}

fn attribute_specification_decl<'db>(
    db: &'db dyn salsa::Database,
    item: AttributeSpecificationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::Attribute,
    ))
}

fn attribute_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: AttributeDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::Attribute,
    ))
}

fn component_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: ComponentDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.component_declaration_preamble()?.identifier_token()?,
        DeclKind::Component,
    ))
}

fn alias_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: AliasDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.alias_designator()?.raw(),
        DeclKind::Alias,
    ))
}

fn file_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: FileDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object))
        .collect()
}

fn variable_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: VariableDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object))
        .collect()
}

fn signal_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: SignalDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object))
        .collect()
}

fn constant_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: ConstantDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object))
        .collect()
}

fn subtype_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: SubtypeDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(db, item.identifier_token()?, DeclKind::Subtype))
}

fn type_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: TypeDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(match item {
        TypeDeclarationSyntax::FullTypeDeclaration(type_decl) => {
            tok_to_decl(db, type_decl.identifier_token()?, DeclKind::Type)
        }
        TypeDeclarationSyntax::IncompleteTypeDeclaration(type_decl) => {
            tok_to_decl(db, type_decl.identifier_token()?, DeclKind::Type)
        }
    })
}

fn package_instantiation_decl<'db>(
    db: &'db dyn salsa::Database,
    item: PackageInstantiationDeclarationItemSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.package_instantiation_declaration()?
            .package_instantiation_preamble()?
            .identifier_token()?,
        DeclKind::PackageInstantiation,
    ))
}

fn package_item_decl<'db>(
    db: &'db dyn salsa::Database,
    item: PackageDeclarationItemSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.package_declaration()?
            .package_preamble()?
            .identifier_token()?,
        DeclKind::Package,
    ))
}

fn subprogram_decl<'db>(
    db: &'db dyn salsa::Database,
    decl: SubprogramDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(match decl.subprogram_specification()? {
        SubprogramSpecificationSyntax::ProcedureSpecification(spec) => {
            designator_to_decl(db, spec.designator()?, DeclKind::Subprogram)
        }
        SubprogramSpecificationSyntax::FunctionSpecification(spec) => {
            designator_to_decl(db, spec.designator()?, DeclKind::Subprogram)
        }
    })
}

fn subprogram_instantiation_decl<'db>(
    db: &'db dyn salsa::Database,
    decl: SubprogramInstantiationDeclarationSyntax,
) -> Option<Decl<'db>> {
    decl.subprogram_instantiation_declaration_preamble()?
        .identifier_token()
        .map(|ident| tok_to_decl(db, ident, DeclKind::SubprogramInstantiation))
}

fn tok_to_decl<'db>(db: &'db dyn salsa::Database, tok: SyntaxToken, kind: DeclKind) -> Decl<'db> {
    Decl::new(Symbol::from_token(db, &tok), kind)
}

fn designator_to_decl<'db>(
    db: &'db dyn salsa::Database,
    designator: DesignatorSyntax,
    kind: DeclKind,
) -> Decl<'db> {
    tok_to_decl(db, designator.raw(), kind)
}

fn resolve_library_clause<'db>(
    db: &'db dyn salsa::Database,
    project: &Project,
    work: Library,
    library: LibraryClauseSyntax,
) -> Vec<Library> {
    let mut libs = Vec::new();
    for name in library
        .logical_name_list()
        .iter()
        .flat_map(|list| list.logical_names())
    {
        let lib_sym = Symbol::from_token(db, &name);
        if lib_sym == Symbol::from_latin1(db, b"work") {
            libs.push(work);
        } else {
            let Some(lib) = project.library(db, lib_sym) else {
                todo!("Error handling");
            };
            libs.push(lib);
        }
    }
    libs
}

pub enum UsedName<'db> {
    Single(Decl<'db>),
    AllWithin(Decl<'db>),
}

#[derive(Debug, Clone)]
struct Scope<'db> {
    direct: HashMap<Symbol<'db>, Decl<'db>>,
    parent: Option<Box<Scope<'db>>>,
}

impl<'db> Scope<'db> {
    fn get(&self, sym: Symbol<'db>) -> Option<Decl<'db>> {
        self.direct
            .get(&sym)
            .cloned()
            .or_else(|| self.parent.as_ref().and_then(|parent| parent.get(sym)))
    }

    fn nest(&self) -> Scope<'db> {
        Scope {
            direct: HashMap::new(),
            parent: Some(Box::new(self.clone())),
        }
    }
}

fn resolve_name<'db>(
    db: &'db dyn salsa::Database,
    project: &Project,
    work: &Library,
    scope: &Scope,
    name: NameSyntax,
) -> Option<UsedName<'db>> {
    let prefix = match name.prefix()? {
        PrefixSyntax::ExternalName(_) => todo!("Error handling"),
        PrefixSyntax::NameDesignatorPrefix(designator) => match designator.name_designator()? {
            NameDesignatorSyntax::Identifier(tok)
            | NameDesignatorSyntax::StringLiteral(tok)
            | NameDesignatorSyntax::CharacterLiteral(tok) => {
                scope.get(Symbol::from_token(db, &tok))
            }
        },
    };
    let Some(prefix) = prefix else {
        todo!("Error handling");
    };
    for tail in name.name_tails() {
        // selected name: decls_of(decl) -> Vec<Decl<'db>>
        match tail {
            NameTailSyntax::SelectedName(selected) => todo!(),
            NameTailSyntax::ParenthesizedName(parenthesized) => todo!("Error handling"),
            NameTailSyntax::AttributeName(attribute) => todo!("Error handling"),
        }
    }
    todo!()
}

fn resolve_use_clause<'db>(
    db: &'db dyn salsa::Database,
    project: Project,
    work: Library,
    scope: &Scope,
    use_clause: UseClauseSyntax,
) -> Vec<UsedName<'db>> {
    let mut names = Vec::new();
    for name in use_clause
        .name_list()
        .iter()
        .flat_map(|name_list| name_list.names())
    {
        names.extend(resolve_name(db, &project, &work, scope, name));
    }
    names
}
