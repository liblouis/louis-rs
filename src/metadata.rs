//! Find tables by the `#+key: value` metadata they carry, instead of by file name.
//!
//! An [`Index`] holds the metadata of the tables on a search path, and [`Index::find`]
//! answers a [`Query`] with the tables to give to a [`Translator`](crate::Translator):
//!
//! ```no_run
//! use louis::{Direction, Translator, metadata::{Index, Query}};
//!
//! let index = Index::new()?;
//! let query: Query = "language:de-CH grade:2".parse()?;
//! let tables = index.find(&query);
//! let best = tables.first().ok_or("no table found")?;
//! let translator = Translator::new(&[best], Direction::Forward)?;
//! # Ok::<(), Box<dyn std::error::Error>>(())
//! ```
//!
//! Building an index reads every file on the search path, so keep it for further queries.

use crate::collections::HashMap;
use std::{
    fmt, fs,
    path::{Path, PathBuf},
    str::FromStr,
};

/// Why an [`Index`] could not be built or a [`Query`] parsed.
#[derive(thiserror::Error, Debug)]
#[non_exhaustive]
pub enum MetadataError {
    /// A directory on the search path could not be read
    #[error(transparent)]
    Io(#[from] std::io::Error),
    /// A part of the query is not a `key:value` pair
    #[error("{0:?} is not a key:value pair")]
    InvalidQuery(String),
}

use search_path::SearchPath;

/// A query into the metadata, i.e. a list of `key:value` pairs. See [`Index::find`] for
/// how they are matched.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Query(Vec<(String, String)>);

impl FromStr for Query {
    type Err = MetadataError;

    /// Parse a query in liblouis's syntax, `key:value` pairs separated by whitespace, such
    /// as `language:de grade:2`.
    fn from_str(query: &str) -> Result<Self, MetadataError> {
        query
            .split_whitespace()
            .map(|pair| match pair.split_once(':') {
                Some((k, v)) if !k.is_empty() && !v.is_empty() => {
                    Ok((k.to_string(), v.to_string()))
                }
                _ => Err(MetadataError::InvalidQuery(pair.to_string())),
            })
            .collect::<Result<Vec<_>, _>>()
            .map(Self)
    }
}

impl FromIterator<(String, String)> for Query {
    fn from_iter<I: IntoIterator<Item = (String, String)>>(pairs: I) -> Self {
        Self(pairs.into_iter().collect())
    }
}

impl fmt::Display for Query {
    /// Sorted, so that an error message naming a query does not depend on the order
    /// the pairs happened to be collected in.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut pairs: Vec<_> = self.0.iter().map(|(k, v)| format!("{k}:{v}")).collect();
        pairs.sort();
        write!(f, "{}", pairs.join(" "))
    }
}

/// The pairs in lowercase, as case makes no difference, and `locale` as the `language` and
/// `region` it is short for.
fn normalize(key: &str, value: &str) -> Vec<(String, String)> {
    let (key, value) = (key.to_lowercase(), value.to_lowercase());
    if key == "locale" {
        vec![("language".into(), value.clone()), ("region".into(), value)]
    } else {
        vec![(key, value)]
    }
}

/// How far the language tag `tag` of a query is from the language range `range` of a
/// table, or `None` if the range doesn't cover it: the number of subtags only the tag has.
/// So `de` covers `de` (0) and `de-CH` (1), but `de-CH` doesn't cover `de`, and `*` covers
/// every language.
///
/// This is the extended filtering of [RFC 4647, section 3.3.2][rfc].
///
/// [rfc]: https://datatracker.ietf.org/doc/html/rfc4647#section-3.3.2
fn language_distance(range: &str, tag: &str) -> Option<usize> {
    let (mut range, mut tag) = (range.split('-'), tag.split('-'));
    let (language, wanted) = (range.next()?, tag.next()?);
    let mut distance = match language {
        "*" => 1,
        _ if language == wanted => 0,
        _ => return None,
    };
    for subtag in range {
        loop {
            match tag.next()? {
                t if t == subtag => break,
                // a singleton such as the `x` of `de-x-foo` starts an extension, which a
                // range has to name
                t if t.len() == 1 => return None,
                _ => distance += 1,
            }
        }
    }
    Some(distance + tag.count())
}

/// The metadata of a table: the values of each key, which may be given more than once
#[derive(Debug, Clone)]
struct Table {
    path: PathBuf,
    metadata: HashMap<String, Vec<String>>,
}

/// How well a table matches a query. The smallest is the best match; the fields are
/// compared in the order they are declared.
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Distance {
    /// Keys of the query the table says nothing about
    unstated: usize,
    /// How much more specific the languages and regions asked for are than the table's
    language: usize,
    /// Languages the table claims: a table for one language goes before a table for many
    languages: usize,
    /// Keys the table states that the query didn't ask for, such as `variant:detailed`:
    /// the plain table goes first
    extra: usize,
}

impl Table {
    /// Read the metadata in the header of a table, the comments and empty lines before its
    /// first rule. `None` if there is none.
    fn new(path: PathBuf, content: &str) -> Option<Self> {
        let mut metadata: HashMap<String, Vec<String>> = HashMap::default();
        for line in content
            .lines()
            .take_while(|line| line.starts_with('#') || line.trim().is_empty())
        {
            let Some((key, value)) = line.strip_prefix("#+").and_then(|l| l.split_once(':')) else {
                continue;
            };
            let (key, value) = (key.trim(), value.trim());
            let is_valid = |c: char| c.is_ascii_alphanumeric() || "-._".contains(c);
            if !key.is_empty()
                && !value.is_empty()
                && key.chars().all(is_valid)
                && value.chars().all(|c| is_valid(c) || c == '*')
            {
                for (key, value) in normalize(key, value) {
                    metadata.entry(key).or_default().push(value);
                }
            }
        }
        (!metadata.is_empty()).then_some(Self { path, metadata })
    }

    /// The values of `key`. A table that states no region is for the region its first
    /// language names.
    fn values(&self, key: &str) -> Option<&[String]> {
        match (self.metadata.get(key), key) {
            (Some(values), _) => Some(values),
            (None, "region") => self.metadata.get("language").map(|l| &l[..1]),
            _ => None,
        }
    }

    /// How well the table matches the normalized `query`, or `None` if it doesn't: it
    /// contradicts the query, or leaves at least as many of its keys open as it matches.
    fn distance(&self, query: &[(String, String)]) -> Option<Distance> {
        let (mut unstated, mut language) = (0, 0);
        for (key, wanted) in query {
            match self.values(key) {
                None => unstated += 1,
                Some(ranges) if key == "language" || key == "region" => {
                    language += ranges
                        .iter()
                        .filter_map(|range| language_distance(range, wanted))
                        .min()?;
                }
                Some(values) if values.contains(wanted) => {}
                Some(_) => return None,
            }
        }
        let matched = query.len() - unstated;
        (matched > unstated).then(|| Distance {
            unstated,
            language,
            languages: self.metadata.get("language").map_or(0, Vec::len),
            extra: self
                .metadata
                .keys()
                .filter(|key| !query.iter().any(|(k, _)| k == *key))
                .count(),
        })
    }
}

/// The metadata of the tables on the search path, to find tables by.
#[derive(Debug, Clone)]
pub struct Index(Vec<Table>);

impl Index {
    /// Index the tables in the `LOUIS_TABLE_PATH` search path. Use [`Self::with_search_path`]
    /// to supply the directories instead.
    ///
    /// # Errors
    ///
    /// If a directory on the search path cannot be read.
    pub fn new() -> Result<Self, MetadataError> {
        Self::build(&SearchPath::new_or("LOUIS_TABLE_PATH", "."))
    }

    /// Like [`Self::new`], but indexing the tables in `search_path` instead.
    ///
    /// # Errors
    ///
    /// If a directory on the search path cannot be read.
    pub fn with_search_path(
        search_path: impl IntoIterator<Item = impl Into<PathBuf>>,
    ) -> Result<Self, MetadataError> {
        let search_path: Vec<PathBuf> = search_path.into_iter().map(Into::into).collect();
        Self::build(&SearchPath::from(search_path))
    }

    /// Index the tables that come with louis-rs, to load from
    /// [`BundledTables`](crate::BundledTables) (feature `tables`).
    ///
    /// Tables have no directory there, so [`Self::find`] returns their names, such as
    /// `de-g2.ctb`.
    ///
    /// ```
    /// use louis::{BundledTables, Direction, Translator, metadata::{Index, Query}};
    ///
    /// let index = Index::bundled();
    /// let query: Query = "language:de grade:2".parse()?;
    /// let tables = index.find(&query);
    /// let best = tables.first().ok_or("no table found")?;
    /// let translator = Translator::with_provider(&[best], Direction::Forward, &BundledTables)?;
    /// # Ok::<(), Box<dyn std::error::Error>>(())
    /// ```
    #[cfg(feature = "tables")]
    pub fn bundled() -> Self {
        let tables = louis_tables::headers().iter();
        Self(
            tables
                .filter_map(|(name, header)| Table::new(name.into(), header))
                .collect(),
        )
    }

    /// The tables matching the query, best match first, like liblouis's `lou_findTables`.
    ///
    /// A table matches if it contradicts none of the query's pairs and matches more of them
    /// than it says nothing about. `language` and `region` are language tags, which a more
    /// general table matches too: a table for `de` is found by `language:de-CH`. `locale`
    /// is short for both. Case makes no difference.
    ///
    /// Of the tables that match, first come those that leave the fewest pairs open, then
    /// those closest in language, then those for the fewest languages, then those with the
    /// fewest keys the query doesn't ask for. Tables equal in all that are sorted by path.
    ///
    /// The paths of files are absolute, also for a relative search path, so that
    /// [`Translator::new`](crate::Translator::new) finds the tables by them.
    pub fn find(&self, query: &Query) -> Vec<&Path> {
        let query: Vec<_> = query.0.iter().flat_map(|(k, v)| normalize(k, v)).collect();
        let mut found: Vec<_> = self
            .0
            .iter()
            .filter_map(|table| Some((table.distance(&query)?, table.path.as_path())))
            .collect();
        found.sort();
        found.into_iter().map(|(_, path)| path).collect()
    }

    /// Derive the index by walking the whole of `search_path` and reading the
    /// metadata out of every table on it.
    fn build(search_path: &SearchPath) -> Result<Self, MetadataError> {
        let mut tables = Vec::new();
        for dir in search_path.iter() {
            // a table is looked up on the search path, where a relative path that has the
            // directory in it already would be looked for in `dir/dir`
            for entry in fs::read_dir(std::path::absolute(dir)?)? {
                let path = entry?.path();
                // a directory, for one, can't be read
                if let Ok(content) = fs::read(&path) {
                    tables.extend(Table::new(path, &String::from_utf8_lossy(&content)));
                }
            }
        }
        Ok(Self(tables))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The names of the tables `query` finds among `tables`, given as name and metadata
    fn find(tables: &[(&str, &str)], query: &str) -> Vec<String> {
        let tables = tables
            .iter()
            .filter_map(|(name, metadata)| {
                let header: String = metadata
                    .split_whitespace()
                    .map(|pair| format!("#+{pair}\n"))
                    .collect();
                Table::new(name.into(), &header)
            })
            .collect();
        Index(tables)
            .find(&query.parse().unwrap())
            .into_iter()
            .map(|path| path.display().to_string())
            .collect()
    }

    #[test]
    fn index_reads_the_tables_on_the_search_path() {
        let dir = std::env::temp_dir().join(format!("louis-metadata-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("b.utb"), "# B\n\n#+language: de\n#+grade: 2\n").unwrap();
        fs::write(dir.join("a.utb"), "#+language: de\n#+grade:2\n").unwrap();
        fs::write(dir.join("c.utb"), "#+language: de\n#+grade: 1\n").unwrap();
        let index = Index::with_search_path(vec![dir.clone()]).unwrap();
        let found = index.find(&"language:de grade:2".parse().unwrap());
        assert_eq!(found, [dir.join("a.utb"), dir.join("b.utb")]);
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_table_found_on_a_relative_search_path_loads() {
        let dir = PathBuf::from(format!("target/louis-metadata-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("a.utb"), "#+language: de\nlowercase a 1\n").unwrap();
        let index = Index::with_search_path([&dir]).unwrap();
        let found = index.find(&"language:de".parse().unwrap());
        let translator =
            crate::Translator::with_search_path(&found, crate::Direction::Forward, [&dir]);
        fs::remove_dir_all(&dir).unwrap();
        assert_eq!(translator.unwrap().translate("a"), "⠁");
    }

    #[test]
    fn queries_are_key_value_pairs() {
        assert!("language=de".parse::<Query>().is_err());
        assert!("language:".parse::<Query>().is_err());
        // an empty query finds nothing, rather than everything
        assert!(find(&[("de", "language:de")], "").is_empty());
    }

    #[test]
    fn metadata_after_the_first_rule_is_none() {
        let table = Table::new("a".into(), "#+language: de\nspace \\s 0\n#+grade: 2\n").unwrap();
        assert_eq!(table.values("grade"), None);
        assert!(Table::new("a".into(), "space \\s 0\n#+grade: 2\n").is_none());
    }

    #[test]
    fn a_contradiction_rules_a_table_out_but_an_unstated_key_does_not() {
        let tables = [
            ("stated", "language:de grade:2 dots:6"),
            ("unstated", "language:de grade:2"),
            ("other", "language:de grade:2 dots:8"),
        ];
        assert_eq!(
            find(&tables, "language:de grade:2 dots:6"),
            ["stated", "unstated"]
        );
        // as much left open as matched is no match
        assert!(find(&tables, "language:de contraction:full").is_empty());
    }

    #[test]
    fn a_table_serves_the_more_specific_languages() {
        let tables = [("de", "language:de"), ("de-CH", "language:de-CH")];
        assert_eq!(find(&tables, "language:de"), ["de"]);
        assert_eq!(find(&tables, "language:de-CH"), ["de-CH", "de"]);
        assert_eq!(find(&tables, "LANGUAGE:DE-ch"), ["de-CH", "de"]);
        assert!(find(&tables, "language:fr").is_empty());
    }

    #[test]
    fn language_ranges_cover_tags() {
        assert_eq!(language_distance("de", "de"), Some(0));
        assert_eq!(language_distance("de", "de-ch-1996"), Some(2));
        assert_eq!(language_distance("de-1996", "de-ch-1996"), Some(1));
        assert_eq!(language_distance("*", "de"), Some(1));
        assert_eq!(language_distance("*-ch", "de-ch"), Some(1));
        assert_eq!(language_distance("de-ch", "de"), None);
        assert_eq!(language_distance("de-foo", "de-x-foo"), None);
        assert_eq!(language_distance("de", "den"), None);
    }

    #[test]
    fn a_locale_is_a_language_and_a_region() {
        // grc-international-es.utb
        let tables = [
            ("es", "locale:grc region:es"),
            ("en", "language:grc region:en"),
        ];
        assert_eq!(find(&tables, "language:grc region:es"), ["es"]);
        let tables = [("us", "language:en region:en-US"), ("gb", "locale:en-GB")];
        assert_eq!(find(&tables, "locale:en-US"), ["us"]);
        assert_eq!(find(&tables, "language:en-GB region:en-GB"), ["gb"]);
        // without one, the region is the language's
        assert_eq!(find(&[("de", "language:de")], "locale:de-CH"), ["de"]);
    }

    #[test]
    fn the_plain_table_for_one_language_goes_first() {
        let tables = [
            ("many", "language:akk language:hit"),
            ("detailed", "language:akk variant:detailed"),
            ("plain", "language:akk"),
        ];
        assert_eq!(find(&tables, "language:akk"), ["plain", "detailed", "many"]);
    }
}
