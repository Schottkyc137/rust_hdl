#[salsa::db]
#[derive(Default)]
pub struct Db {
    storage: salsa::Storage<Self>,
}

#[salsa::db]
impl salsa::Database for Db {}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use crate::{db::Db, source::Source};

    #[test]
    fn create_db() {
        let db = Db::default();
        let source = Source::new(
            &db,
            Box::new(
                *b"\
entity foo is
end foo;",
            ),
            PathBuf::from("<inline>"),
        );
        let ast = source.parse(&db);

        let errs = ast.syntax_errs(&db);
        assert!(errs.is_empty());
    }
}
