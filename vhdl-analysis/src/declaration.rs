use vhdl_syntax::{
    parser::error::Span,
    syntax::{
        ConfigurationDeclarationSyntax, DesignatorSyntax, EntityDeclarationSyntax,
        GenericClauseSyntax, IdentifierListSyntax, InterfaceDeclarationSyntax,
        InterfaceObjectClassSyntax, InterfaceSubprogramSpecificationSyntax, PortClauseSyntax,
        PrimaryUnitSyntax, SyntaxToken,
    },
};

use crate::{source::Source, symbol::Symbol};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct Designator<'db>(Symbol<'db>);

impl<'db> Designator<'db> {
    fn from_token(db: &'db dyn salsa::Database, token: &SyntaxToken) -> Designator<'db> {
        Designator(Symbol::from_token(db, token))
    }
}

#[cfg(test)]
impl<'db> Designator<'db> {
    fn from_latin1(
        db: &'db dyn salsa::Database,
        latin1: impl AsRef<vhdl_syntax::latin_1::Latin1Str>,
    ) -> Designator<'db> {
        Designator(Symbol::from_latin1(db, latin1.as_ref()))
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub enum ObjClass {
    Constant,
    Signal,
    Variable { is_shared: bool },
    File,
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub enum DeclarationKind {
    Type,
    Subtype,
    Object(ObjClass),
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
    ArchitectureBody,
    // PslProperty,
    // PslSequence,
    EnumerationLiteral,
    PrimaryUnit,
    SecondaryUnit,
    RecordElement,
    ParameterSpecification,
    Label,
    Library,
}

#[salsa::tracked]
pub struct Declaration<'db> {
    designator: Designator<'db>,
    kind: DeclarationKind,
    // OPT: Use stable IDs that are derived from the declaration (e.g., designator + index + kind)
    // instead of a span
    span: Span,
    source: Source,
}

#[derive(Debug, Clone, Copy)]
enum InterfaceKind {
    Generic,
    Port,
    Parameter,
}

#[derive(Debug, Clone, Copy)]
enum InterfaceObjClass {
    Constant,
    Signal,
    Variable,
}

impl InterfaceObjClass {
    fn from_declaration(
        obj: Option<InterfaceObjectClassSyntax>,
        kind: InterfaceKind,
    ) -> InterfaceObjClass {
        match obj {
            Some(InterfaceObjectClassSyntax::Constant(_)) => InterfaceObjClass::Constant,
            Some(InterfaceObjectClassSyntax::Signal(_)) => InterfaceObjClass::Signal,
            Some(InterfaceObjectClassSyntax::Variable(_)) => InterfaceObjClass::Variable,
            None => match kind {
                InterfaceKind::Generic => InterfaceObjClass::Constant,
                InterfaceKind::Port => InterfaceObjClass::Signal,
                InterfaceKind::Parameter => InterfaceObjClass::Constant,
            },
        }
    }

    fn into_declaration_kind(self) -> DeclarationKind {
        match self {
            InterfaceObjClass::Constant => DeclarationKind::Object(ObjClass::Constant),
            InterfaceObjClass::Signal => DeclarationKind::Object(ObjClass::Signal),
            InterfaceObjClass::Variable => {
                DeclarationKind::Object(ObjClass::Variable { is_shared: false })
            }
        }
    }
}

fn declare<'db>(
    db: &'db dyn salsa::Database,
    declarations: &mut Vec<Declaration<'db>>,
    kind: DeclarationKind,
    ident: SyntaxToken,
    source: Source,
) {
    declarations.push(Declaration::new(
        db,
        Designator::from_token(db, &ident),
        kind,
        ident.range(),
        source,
    ));
}

fn declare_all<'db>(
    db: &'db dyn salsa::Database,
    declarations: &mut Vec<Declaration<'db>>,
    kind: DeclarationKind,
    list: Option<IdentifierListSyntax>,
    source: Source,
) {
    list.iter()
        .flat_map(|l| l.identifier_token())
        .for_each(|ident| declare(db, declarations, kind, ident, source));
}

fn collect_interface_declaration_syntax<'db>(
    db: &'db dyn salsa::Database,
    declarations: &mut Vec<Declaration<'db>>,
    syntax: &InterfaceDeclarationSyntax,
    kind: InterfaceKind,
    source: Source,
) {
    match syntax {
        InterfaceDeclarationSyntax::InterfaceObjectDeclaration(obj) => {
            let cls = InterfaceObjClass::from_declaration(obj.interface_object_class(), kind);
            declare_all(
                db,
                declarations,
                cls.into_declaration_kind(),
                obj.identifier_list(),
                source,
            );
        }
        InterfaceDeclarationSyntax::InterfaceFileDeclaration(file) => {
            declare_all(
                db,
                declarations,
                DeclarationKind::Object(ObjClass::File),
                file.identifier_list(),
                source,
            );
        }
        InterfaceDeclarationSyntax::InterfaceTypeDeclaration(typ) => {
            if let Some(ident) = typ.identifier_token() {
                declare(db, declarations, DeclarationKind::Type, ident, source);
            }
        }
        InterfaceDeclarationSyntax::InterfaceSubprogramDeclaration(subprogram) => {
            let Some(spec) = subprogram.interface_subprogram_specification() else {
                return;
            };
            let designator = match spec {
                InterfaceSubprogramSpecificationSyntax::InterfaceFunctionSpecification(func) => {
                    func.designator()
                }
                InterfaceSubprogramSpecificationSyntax::InterfaceProcedureSpecification(proc) => {
                    proc.designator()
                }
            };
            let token = match designator {
                Some(DesignatorSyntax::Identifier(token)) => token,
                Some(DesignatorSyntax::OperatorSymbol(token)) => token,
                None => return,
            };
            declare(db, declarations, DeclarationKind::Subprogram, token, source);
        }
        InterfaceDeclarationSyntax::InterfacePackageDeclaration(package) => {
            let Some(token) = package
                .interface_package_declaration_preamble()
                .and_then(|preamble| preamble.identifier_token())
            else {
                return;
            };
            declare(db, declarations, DeclarationKind::Package, token, source);
        }
    }
}

fn collect_declarations_of_generic_clause<'db>(
    db: &'db dyn salsa::Database,
    declarations: &mut Vec<Declaration<'db>>,
    generic: GenericClauseSyntax,
    source: Source,
) {
    for element in generic
        .generic_list()
        .iter()
        .flat_map(|list| list.interface_elements())
    {
        collect_interface_declaration_syntax(
            db,
            declarations,
            &element,
            InterfaceKind::Generic,
            source,
        );
    }
}

fn collect_declarations_of_port_clause<'db>(
    db: &'db dyn salsa::Database,
    declarations: &mut Vec<Declaration<'db>>,
    port: PortClauseSyntax,
    source: Source,
) {
    for element in port
        .port_list()
        .iter()
        .flat_map(|list| list.interface_elements())
    {
        collect_interface_declaration_syntax(
            db,
            declarations,
            &element,
            InterfaceKind::Port,
            source,
        );
    }
}

pub(crate) fn declarations_of_primary<'db>(
    db: &'db dyn salsa::Database,
    primary: PrimaryUnitSyntax,
    source: Source,
) -> Vec<Declaration<'db>> {
    match primary {
        PrimaryUnitSyntax::EntityDeclaration(entity) => declarations_of_entity(db, entity, source),
        PrimaryUnitSyntax::ConfigurationDeclaration(configuration) => {
            declarations_of_configuration(db, configuration, source)
        }
        PrimaryUnitSyntax::PrimaryUnitPackageDeclaration(_package) => todo!(),
        PrimaryUnitSyntax::PackageInstantiationDeclarationPrimaryUnit(_package_instantiation) => {
            todo!()
        }
        // Contexts only aggregate; they don't declare anything
        PrimaryUnitSyntax::ContextDeclaration(_) => Vec::default(),
    }
}

pub(crate) fn declarations_of_entity<'db>(
    db: &'db dyn salsa::Database,
    entity_declaration: EntityDeclarationSyntax,
    source: Source,
) -> Vec<Declaration<'db>> {
    let mut declarations = Vec::new();
    if let Some(hdr) = entity_declaration.entity_header() {
        if let Some(generic) = hdr.generic_clause() {
            collect_declarations_of_generic_clause(db, &mut declarations, generic, source);
        }
        if let Some(port) = hdr.port_clause() {
            collect_declarations_of_port_clause(db, &mut declarations, port, source);
        }
    }
    if let Some(_declarative_part) = entity_declaration.entity_declarative_part() {
        // TODO: immediate declarations
    }
    declarations
}

pub(crate) fn declarations_of_configuration<'db>(
    db: &'db dyn salsa::Database,
    config_declaration: ConfigurationDeclarationSyntax,
    source: Source,
) -> Vec<Declaration<'db>> {
    let mut declarations = Vec::new();
    if let Some(_declarative_part) = config_declaration.configuration_declarative_part() {
        // TODO: immediate declarations
    }
    declarations
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use super::{DeclarationKind, ObjClass};
    use crate::{db::Db, declaration::Designator, design_unit::LibraryUnit, source::Source};

    #[test]
    fn entity_declares_generics_and_ports() {
        let db = Db::default();
        let source = Source::new(
            &db,
            Box::new(
                *b"\
entity foo is
    generic (
        width : natural := 8;
        constant depth : natural;
        type t;
        function f return t
    );
    port (
        clk, rst : in bit;
        q : out bit_vector(width - 1 downto 0)
    );
end foo;",
            ),
            PathBuf::from("<inline>"),
        );
        let ast = source.parse(&db);
        assert!(ast.syntax_errs(&db).is_empty());

        let [LibraryUnit::Primary(entity)] = ast.library_units(&db)[..] else {
            panic!("expected a single primary unit");
        };
        let declarations: Vec<_> = entity
            .declarations(&db)
            .into_iter()
            .map(|decl| (*decl.designator(&db), *decl.kind(&db)))
            .collect();
        let expected: Vec<_> = [
            (&b"width"[..], DeclarationKind::Object(ObjClass::Constant)),
            (b"depth", DeclarationKind::Object(ObjClass::Constant)),
            (b"t", DeclarationKind::Type),
            (b"f", DeclarationKind::Subprogram),
            (b"clk", DeclarationKind::Object(ObjClass::Signal)),
            (b"rst", DeclarationKind::Object(ObjClass::Signal)),
            (b"q", DeclarationKind::Object(ObjClass::Signal)),
        ]
        .into_iter()
        .map(|(id, kind)| (Designator::from_latin1(&db, id), kind))
        .collect();
        assert_eq!(declarations, expected);
    }
}
