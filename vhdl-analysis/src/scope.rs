use crate::declaration::Declaration;

pub struct Scope<'db> {
    declarations: Vec<Declaration<'db>>,
    parent: Option<Box<Scope<'db>>>,
}

impl<'db> Scope<'db> {
    pub fn root() -> Scope<'db> {
        Scope {
            declarations: Vec::new(),
            parent: None,
        }
    }

    pub fn nest(self) -> Scope<'db> {
        Scope {
            declarations: Vec::new(),
            parent: Some(Box::new(self)),
        }
    }

    pub fn push(&mut self, decl: &Declaration<'db>) {
        self.declarations.push(*decl);
    }
}
