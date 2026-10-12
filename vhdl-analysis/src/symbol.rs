use std::fmt;
use std::hash::Hash;

use vhdl_syntax::{
    latin_1::{latin1_char_lowercased, Latin1Str},
    syntax::SyntaxToken,
};

#[repr(transparent)]
pub struct CasedLatin1(Latin1Str);

impl CasedLatin1 {
    pub fn new(value: &Latin1Str) -> &CasedLatin1 {
        // SAFETY: `CasedLatin1` is `repr(transparent)` over `Latin1Str`.
        unsafe { &*(value as *const Latin1Str as *const CasedLatin1) }
    }

    pub fn as_latin1_str(&self) -> &Latin1Str {
        &self.0
    }
}

impl PartialEq for CasedLatin1 {
    fn eq(&self, other: &Self) -> bool {
        if self.0.starts_with(b"\\") || other.0.starts_with(b"\\") {
            self.0.eq(&other.0)
        } else {
            self.0.eq_ignore_case(&other.0)
        }
    }
}

impl Eq for CasedLatin1 {}

impl Hash for CasedLatin1 {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        for ch in &self.0 {
            state.write_u8(latin1_char_lowercased(*ch));
        }
    }
}

impl fmt::Debug for CasedLatin1 {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.0, f)
    }
}

impl fmt::Display for CasedLatin1 {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.0, f)
    }
}

impl From<Box<Latin1Str>> for Box<CasedLatin1> {
    fn from(value: Box<Latin1Str>) -> Self {
        // SAFETY: `CasedLatin1` is `repr(transparent)` over `Latin1Str`.
        unsafe { Box::from_raw(Box::into_raw(value) as *mut CasedLatin1) }
    }
}

impl From<&Latin1Str> for Box<CasedLatin1> {
    fn from(value: &Latin1Str) -> Self {
        Box::<Latin1Str>::from(value).into()
    }
}

impl Clone for Box<CasedLatin1> {
    fn clone(&self) -> Self {
        self.as_latin1_str().into()
    }
}

#[salsa::interned(debug)]
pub struct Symbol {
    value: Box<CasedLatin1>,
}

impl<'db> Symbol<'db> {
    pub(crate) fn from_token(db: &'db dyn salsa::Database, token: &SyntaxToken) -> Symbol<'db> {
        Symbol::from_latin1(db, token.text())
    }

    pub(crate) fn from_latin1(
        db: &'db dyn salsa::Database,
        latin1: impl AsRef<Latin1Str>,
    ) -> Symbol<'db> {
        // TODO: avoid Box::from and pass `latin1.as_ref()` directly
        Symbol::new(db, Box::<CasedLatin1>::from(latin1.as_ref()))
    }
}
