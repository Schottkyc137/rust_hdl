use std::{
    path::PathBuf,
    sync::{Arc, Mutex},
};

use salsa::Setter;
use vhdl_syntax::latin_1::Latin1Str;

use crate::{
    design_unit::{file_units, DesignUnitId, PrimaryUnitKind, SecondaryUnitKind, UnitKind},
    library::{library_units, DuplicateUnit, Library},
    source::SourceFile,
    symbol::{CasedLatin1, Symbol},
};

/// A database that records which queries executed.
#[salsa::db]
#[derive(Clone)]
struct TestDb {
    storage: salsa::Storage<Self>,
    executed: Arc<Mutex<Vec<String>>>,
}

impl Default for TestDb {
    fn default() -> Self {
        let executed = Arc::<Mutex<Vec<String>>>::default();
        let log = executed.clone();
        Self {
            storage: salsa::Storage::new(Some(Box::new(move |event| {
                if let salsa::EventKind::WillExecute { database_key } = event.kind {
                    log.lock().unwrap().push(format!("{database_key:?}"));
                }
            }))),
            executed,
        }
    }
}

#[salsa::db]
impl salsa::Database for TestDb {}

impl TestDb {
    fn file(&self, path: &str, text: &str) -> SourceFile {
        SourceFile::new(self, PathBuf::from(path), text.as_bytes().into())
    }

    fn library(&self, name: &str, files: Vec<SourceFile>) -> Library {
        let name: Box<CasedLatin1> = Latin1Str::new(name.as_bytes()).into();
        Library::new(self, name, files)
    }

    fn sym(&self, name: &str) -> Symbol<'_> {
        Symbol::from_latin1(self, Latin1Str::new(name.as_bytes()))
    }

    /// Takes the names of the queries executed since the last call.
    fn take_executed(&self) -> Vec<String> {
        std::mem::take(&mut *self.executed.lock().unwrap())
    }

    fn executed(&self, query: &str) -> bool {
        self.take_executed()
            .iter()
            .any(|key| key.starts_with(query))
    }
}

#[test]
fn file_units_lists_primary_and_secondary_units() {
    let db = TestDb::default();
    let file = db.file(
        "units.vhd",
        "\
entity ent is end entity;
architecture rtl of ent is begin end architecture;
package pkg is end package;
package body pkg is end package body;
context ctx is end context;
",
    );

    let kinds: Vec<_> = file_units(&db, file)
        .iter()
        .map(|h| (h.index, h.kind))
        .collect();
    assert_eq!(
        kinds,
        [
            (
                0,
                UnitKind::Primary {
                    kind: PrimaryUnitKind::Entity,
                    name: db.sym("ent")
                }
            ),
            (
                1,
                UnitKind::Secondary {
                    kind: SecondaryUnitKind::Architecture,
                    name: db.sym("rtl"),
                    primary: db.sym("ent"),
                }
            ),
            (
                2,
                UnitKind::Primary {
                    kind: PrimaryUnitKind::Package,
                    name: db.sym("pkg")
                }
            ),
            (
                3,
                UnitKind::Secondary {
                    kind: SecondaryUnitKind::PackageBody,
                    name: db.sym("pkg"),
                    primary: db.sym("pkg"),
                }
            ),
            (
                4,
                UnitKind::Primary {
                    kind: PrimaryUnitKind::Context,
                    name: db.sym("ctx")
                }
            ),
        ]
    );
}

#[test]
fn library_units_are_case_insensitive() {
    let db = TestDb::default();
    let entity = db.file("ent.vhd", "entity Foo is end entity;");
    let arch = db.file("arch.vhd", "architecture RTL of FOO is begin end;");
    let lib = db.library("work", vec![entity, arch]);

    let index = library_units(&db, lib);
    assert_eq!(
        index.primaries.get(&db.sym("foo")),
        Some(&DesignUnitId::new(&db, entity, 0))
    );
    assert_eq!(
        index.secondaries.get(&(db.sym("foo"), db.sym("rtl"))),
        Some(&DesignUnitId::new(&db, arch, 0))
    );
    assert!(index.duplicates.is_empty());
}

#[test]
fn library_units_reports_duplicates_in_file_order() {
    let db = TestDb::default();
    let a = db.file("a.vhd", "entity ent is end entity;");
    let b = db.file(
        "b.vhd",
        "package pkg is end package; entity ENT is end entity;",
    );
    let lib = db.library("work", vec![a, b]);

    let index = library_units(&db, lib);
    assert_eq!(
        index.duplicates,
        [DuplicateUnit {
            first: DesignUnitId::new(&db, a, 0),
            duplicate: DesignUnitId::new(&db, b, 1),
        }]
    );
}

#[test]
fn editing_a_unit_body_does_not_invalidate_the_library_index() {
    let mut db = TestDb::default();
    let file = db.file(
        "arch.vhd",
        "architecture rtl of ent is begin end architecture;",
    );
    let lib = db.library("work", vec![file]);

    library_units(&db, lib);
    assert!(db.executed("library_units"));

    file.set_text(&mut db).to(
        b"architecture rtl of ent is signal s : bit; begin s <= '1'; end architecture;"
            .as_slice()
            .into(),
    );
    library_units(&db, lib);
    let executed = db.take_executed();
    assert!(
        executed.iter().any(|key| key.starts_with("file_units")),
        "file_units should re-run: {executed:?}"
    );
    assert!(
        !executed.iter().any(|key| key.starts_with("library_units")),
        "library_units should be backdated: {executed:?}"
    );

    file.set_text(&mut db)
        .to(b"architecture rtl2 of ent is begin end architecture;"
            .as_slice()
            .into());
    library_units(&db, lib);
    assert!(db.executed("library_units"));
}
