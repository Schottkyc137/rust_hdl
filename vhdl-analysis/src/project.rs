use crate::library::Library;

#[salsa::input]
pub struct Project {
    libraries: Vec<Library>,
}
