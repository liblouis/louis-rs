//! Where the parser gets the text of a table from (ADR-0029).

use std::{
    fs, io,
    path::{Path, PathBuf},
};

use search_path::SearchPath;

/// Supplies the text of braille tables by file name, for an application that carries its
/// tables with it instead of reading them from a directory.
///
/// Give it to [`Translator::with_provider`](crate::Translator::with_provider) or
/// [`BrailleEncoding::with_provider`](crate::BrailleEncoding::with_provider). It is asked
/// for the tables named there and for every table or hyphenation dictionary (`.dic`) they
/// `include`.
///
/// ```
/// use std::collections::HashMap;
/// use louis::{Direction, TableProvider, Translator};
///
/// struct MyTables(HashMap<String, String>);
///
/// impl TableProvider for MyTables {
///     fn table(&self, name: &str) -> Option<String> {
///         self.0.get(name).cloned()
///     }
/// }
///
/// let tables = MyTables(HashMap::from([
///     ("main.ctb".into(), "include letters.cti\nalways ab 12\n".into()),
///     ("letters.cti".into(), "lowercase a 1\nlowercase b 2\n".into()),
/// ]));
/// let translator = Translator::with_provider(&["main.ctb"], Direction::Forward, &tables)?;
/// assert_eq!(translator.translate("aba"), "⠃⠁");
/// # Ok::<(), louis::Error>(())
/// ```
pub trait TableProvider {
    /// The text of the table or dictionary called `name`, or `None` if there is none.
    ///
    /// `name` is as the caller or the `include` wrote it.
    fn table(&self, name: &str) -> Option<String>;
}

/// The liblouis tables that come with louis-rs, built into the binary (feature `tables`).
///
/// [`Index::bundled`](crate::metadata::Index::bundled) finds them by their metadata.
///
/// ```
/// use louis::{BundledTables, Direction, Translator};
///
/// let translator =
///     Translator::with_provider(&["en-us-g1.ctb"], Direction::Forward, &BundledTables)?;
/// assert_eq!(translator.translate("hello world"), "⠓⠑⠇⠇⠕⠀⠺⠕⠗⠇⠙");
/// # Ok::<(), louis::Error>(())
/// ```
#[cfg(feature = "tables")]
#[derive(Debug, Clone, Copy)]
pub struct BundledTables;

#[cfg(feature = "tables")]
impl TableProvider for BundledTables {
    fn table(&self, name: &str) -> Option<String> {
        louis_tables::get(name)
    }
}

/// What the parser reads tables through: a search path or a [`TableProvider`].
///
/// Not public API. That [`SearchPath`] implements it, and not `TableProvider`, keeps the
/// `search_path` crate out of the public API, and lets a file that cannot be read be told
/// from one that is missing.
pub trait TableSource {
    /// The path to name the table `file` by in errors, and its text. `None` if there is no
    /// such table.
    fn read(&self, file: &Path) -> Option<(PathBuf, io::Result<String>)>;
}

impl TableSource for SearchPath {
    fn read(&self, file: &Path) -> Option<(PathBuf, io::Result<String>)> {
        let path = self.find_file(file)?;
        let text = fs::read_to_string(&path);
        Some((path, text))
    }
}

impl<P: TableProvider> TableSource for P {
    fn read(&self, file: &Path) -> Option<(PathBuf, io::Result<String>)> {
        let text = self.table(file.to_str()?)?;
        Some((file.into(), Ok(text)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BrailleEncoding, Direction, Error, TableError, Translator};

    /// Tables as pairs of name and text
    struct Tables(&'static [(&'static str, &'static str)]);

    impl TableProvider for Tables {
        fn table(&self, name: &str) -> Option<String> {
            let (_, text) = self.0.iter().find(|(n, _)| *n == name)?;
            Some((*text).to_string())
        }
    }

    /// The errors of compiling `a.ctb`
    fn errors(tables: &'static [(&'static str, &'static str)]) -> Vec<TableError> {
        match Translator::with_provider(&["a.ctb"], Direction::Forward, &Tables(tables)) {
            Err(Error::Table(errors)) => errors,
            other => panic!("expected table errors, got {other:?}"),
        }
    }

    #[test]
    fn includes_come_from_the_provider() {
        let tables = Tables(&[
            (
                "a.ctb",
                "include b.cti\ninclude h.dic\nnocross always ab 12\n",
            ),
            ("b.cti", "lowercase a 1\nlowercase b 2\n"),
            ("h.dic", "UTF-8\na1b\n"),
        ]);
        let translator =
            Translator::with_provider(&["a.ctb"], Direction::Forward, &tables).unwrap();
        // the dictionary hyphenates between a and b, so the contraction does not apply
        assert_eq!(translator.translate("ab"), "⠁⠂");
    }

    #[test]
    fn a_display_table_comes_from_the_provider() {
        let tables = Tables(&[("a.dis", "include b.dis\n"), ("b.dis", "display A 1\n")]);
        let encoding = BrailleEncoding::with_provider("a.dis", &tables).unwrap();
        assert_eq!(encoding.encoder().encode("⠁"), "A");
    }

    #[test]
    fn a_missing_table_is_not_found() {
        assert!(matches!(
            errors(&[]).as_slice(),
            [TableError::NotFound(name)] if name == Path::new("a.ctb")
        ));
        assert!(matches!(
            errors(&[("a.ctb", "include b.cti\n")]).as_slice(),
            [TableError::NotFound(name)] if name == Path::new("b.cti")
        ));
        assert!(matches!(
            errors(&[("a.ctb", "include h.dic\n")]).as_slice(),
            [TableError::HyphenationNotFound(name)] if name == Path::new("h.dic")
        ));
    }

    #[test]
    fn an_error_names_the_included_table_and_line() {
        let errors = errors(&[
            ("a.ctb", "include b.cti\n"),
            ("b.cti", "lowercase a 1\nfoo b 2\n"),
        ]);
        assert_eq!(
            errors[0].to_string(),
            "b.cti:2: opcode expected, got Some(\"foo\")"
        );
    }

    #[test]
    fn a_cycle_is_found_under_another_name_too() {
        assert!(matches!(
            errors(&[("a.ctb", "include ./a.ctb\n"), ("./a.ctb", "include ./a.ctb\n")]).as_slice(),
            [TableError::CircularInclude(names)]
                if *names == ["a.ctb", "./a.ctb", "./a.ctb"].map(PathBuf::from)
        ));
    }
}
