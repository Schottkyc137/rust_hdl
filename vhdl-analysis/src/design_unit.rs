use vhdl_syntax::syntax::{
    ptr::SyntaxNodePtr, AliasDeclarationSyntax, AstNode, AttributeDeclarationSyntax,
    ComponentDeclarationSyntax, ConfigurationDeclarationSyntax, ConstantDeclarationSyntax,
    ContextDeclarationSyntax, DesignFileSyntax, DesignatorSyntax, EntityDeclarationSyntax,
    FileDeclarationSyntax, GroupDeclarationSyntax, GroupTemplateDeclarationSyntax,
    LibraryUnitSyntax, PackageDeclarationItemSyntax, PackageDeclarationSyntax,
    PackageDeclarativeItemSyntax, PackageInstantiationDeclarationSyntax,
    PrimaryUnitPackageDeclarationSyntax, PrimaryUnitSyntax, ProcessStatementSyntax,
    ProtectedTypeBodySyntax, ProtectedTypeDeclarationSyntax, SignalDeclarationSyntax,
    SubprogramBodySyntax, SubprogramDeclarationSyntax, SubprogramInstantiationDeclarationSyntax,
    SubprogramSpecificationSyntax, SubtypeDeclarationSyntax, SyntaxNode, SyntaxToken,
    TypeDeclarationSyntax, VariableDeclarationSyntax,
};

use crate::{
    library::{library_units, Project},
    symbol::Symbol,
};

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
    node: SyntaxNodePtr,
}

impl<'db> Decl<'db> {
    pub fn new(designator: Symbol<'db>, kind: DeclKind, node: &SyntaxNode) -> Decl<'db> {
        Decl {
            designator,
            kind,
            node: SyntaxNodePtr::new(node),
        }
    }

    pub fn designator(&self) -> Symbol<'db> {
        self.designator
    }

    pub fn kind(&self) -> DeclKind {
        self.kind
    }

    pub fn node(&self, root: &SyntaxNode) -> SyntaxNode {
        self.node.to_node(root)
    }
}

// MARK: decls_of

pub fn decls_of_design<'db>(
    db: &'db dyn salsa::Database,
    file: DesignFileSyntax,
) -> Vec<Decl<'db>> {
    let mut decls = Vec::new();
    for unit in file.design_units() {
        let Some(library_unit) = unit.library_unit() else {
            continue;
        };
        decls.extend(library_unit_decl(db, library_unit));
    }
    decls
}

fn decls_of_package<'db>(
    db: &'db dyn salsa::Database,
    package: PackageDeclarationSyntax,
) -> Vec<Decl<'db>> {
    let Some(declarative_part) = package.package_declarative_part() else {
        return Vec::default();
    };
    let mut decls = Vec::new();
    for item in declarative_part.package_declarative_items() {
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
                if let Some(instantiation) = decl.package_instantiation_declaration() {
                    decls.extend(package_instantiation_decl(db, instantiation));
                }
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
            PDI::GroupTemplateDeclaration(decl) => decls.extend(group_template_decl(db, decl)),
            PDI::GroupDeclaration(decl) => decls.extend(group_declaration_decl(db, decl)),
            PDI::DisconnectionSpecification(_)
            | PDI::UseClauseDeclaration(_)
            | PDI::AttributeSpecification(_) => {}
        }
    }
    decls
}

fn decls_of_process<'db>(
    db: &'db dyn salsa::Database,
    process: ProcessStatementSyntax,
) -> Vec<Decl<'db>> {
    todo!()
}

fn decls_of_protected_type<'db>(
    db: &'db dyn salsa::Database,
    prot_type: ProtectedTypeDeclarationSyntax,
) -> Vec<Decl<'db>> {
    todo!()
}

fn decls_of_protected_type_body<'db>(
    db: &'db dyn salsa::Database,
    prot_body: ProtectedTypeBodySyntax,
) -> Vec<Decl<'db>> {
    todo!()
}

fn decls_of_subprogram<'db>(
    db: &'db dyn salsa::Database,
    subpgm: SubprogramBodySyntax,
) -> Vec<Decl<'db>> {
    todo!()
}

// ...

// MARK: x_decl

fn library_unit_decl<'db>(
    db: &'db dyn salsa::Database,
    item: LibraryUnitSyntax,
) -> Option<Decl<'db>> {
    match item {
        LibraryUnitSyntax::PrimaryUnit(primary_unit) => primary_unit_decl(db, primary_unit),
        LibraryUnitSyntax::SecondaryUnit(_) => None,
    }
}

fn primary_unit_decl<'db>(
    db: &'db dyn salsa::Database,
    item: PrimaryUnitSyntax,
) -> Option<Decl<'db>> {
    match item {
        PrimaryUnitSyntax::EntityDeclaration(entity_declaration) => {
            entity_decl(db, entity_declaration)
        }
        PrimaryUnitSyntax::ConfigurationDeclaration(config_declaration) => {
            configuration_decl(db, config_declaration)
        }
        PrimaryUnitSyntax::PrimaryUnitPackageDeclaration(pkg_declaration) => {
            package_decl(db, pkg_declaration)
        }
        PrimaryUnitSyntax::PackageInstantiationDeclarationPrimaryUnit(pkg_instantiation) => {
            package_instantiation_decl(db, pkg_instantiation.package_instantiation_declaration()?)
        }
        PrimaryUnitSyntax::ContextDeclaration(context_declaration) => {
            context_decl(db, context_declaration)
        }
    }
}

fn entity_decl<'db>(
    db: &'db dyn salsa::Database,
    item: EntityDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.entity_declaration_preamble()?.identifier_token()?,
        DeclKind::Entity,
        &item,
    ))
}

fn configuration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: ConfigurationDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.configuration_declaration_preamble()?
            .identifier_token()?,
        DeclKind::Entity,
        &item,
    ))
}

fn package_decl<'db>(
    db: &'db dyn salsa::Database,
    item: PrimaryUnitPackageDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.package_declaration()?
            .package_preamble()?
            .identifier_token()?,
        DeclKind::Entity,
        &item,
    ))
}

fn context_decl<'db>(
    db: &'db dyn salsa::Database,
    item: ContextDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.context_declaration_preamble()?.identifier_token()?,
        DeclKind::Entity,
        &item,
    ))
}

fn group_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: GroupDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::Group,
        &item,
    ))
}

fn group_template_decl<'db>(
    db: &'db dyn salsa::Database,
    item: GroupTemplateDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::GroupTemplate,
        &item,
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
        &item,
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
        &item,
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
        &item,
    ))
}

fn file_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: FileDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object, &item))
        .collect()
}

fn variable_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: VariableDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object, &item))
        .collect()
}

fn signal_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: SignalDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object, &item))
        .collect()
}

fn constant_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: ConstantDeclarationSyntax,
) -> Vec<Decl<'db>> {
    item.identifier_list()
        .iter()
        .flat_map(|list| list.identifier_token())
        .map(|ident| tok_to_decl(db, ident, DeclKind::Object, &item))
        .collect()
}

fn subtype_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: SubtypeDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.identifier_token()?,
        DeclKind::Subtype,
        &item,
    ))
}

fn type_declaration_decl<'db>(
    db: &'db dyn salsa::Database,
    item: TypeDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(match item {
        TypeDeclarationSyntax::FullTypeDeclaration(type_decl) => tok_to_decl(
            db,
            type_decl.identifier_token()?,
            DeclKind::Type,
            &type_decl,
        ),
        TypeDeclarationSyntax::IncompleteTypeDeclaration(type_decl) => tok_to_decl(
            db,
            type_decl.identifier_token()?,
            DeclKind::Type,
            &type_decl,
        ),
    })
}

fn package_instantiation_decl<'db>(
    db: &'db dyn salsa::Database,
    item: PackageInstantiationDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(tok_to_decl(
        db,
        item.package_instantiation_preamble()?.identifier_token()?,
        DeclKind::PackageInstantiation,
        &item,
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
        &item,
    ))
}

fn subprogram_decl<'db>(
    db: &'db dyn salsa::Database,
    decl: SubprogramDeclarationSyntax,
) -> Option<Decl<'db>> {
    Some(match decl.subprogram_specification()? {
        SubprogramSpecificationSyntax::ProcedureSpecification(spec) => {
            designator_to_decl(db, spec.designator()?, DeclKind::Subprogram, &decl)
        }
        SubprogramSpecificationSyntax::FunctionSpecification(spec) => {
            designator_to_decl(db, spec.designator()?, DeclKind::Subprogram, &decl)
        }
    })
}

fn subprogram_instantiation_decl<'db>(
    db: &'db dyn salsa::Database,
    decl: SubprogramInstantiationDeclarationSyntax,
) -> Option<Decl<'db>> {
    decl.subprogram_instantiation_declaration_preamble()?
        .identifier_token()
        .map(|ident| tok_to_decl(db, ident, DeclKind::SubprogramInstantiation, &decl))
}

fn tok_to_decl<'db>(
    db: &'db dyn salsa::Database,
    tok: SyntaxToken,
    kind: DeclKind,
    node: &SyntaxNode,
) -> Decl<'db> {
    Decl::new(Symbol::from_token(db, &tok), kind, node)
}

fn designator_to_decl<'db>(
    db: &'db dyn salsa::Database,
    designator: DesignatorSyntax,
    kind: DeclKind,
    node: &SyntaxNode,
) -> Decl<'db> {
    tok_to_decl(db, designator.raw(), kind, node)
}

fn resolve_selected_name<'db>(
    db: &'db dyn salsa::Database,
    project: Project,
    start: Decl<'db>,
    rest: impl Iterator<Item = Symbol<'db>>,
) -> Option<Decl<'db>> {
    let mut current = start;
    for symbol in rest {
        match current.kind() {
            DeclKind::Package => {
                let package_ast = PackageDeclarationSyntax::cast(current.node(root))?;
                let entries = decls_of_package(db, package_ast);
            }
            DeclKind::Library => {
                // TODO: missing
                let libs = library_units(db, project.library(db, current.designator())?);
                current = libs.into_iter().find(|decl| decl.designator() == symbol)?;
            }
            _ => return None, // TODO: unimplemented
        }
    }
    Some(current)
}
