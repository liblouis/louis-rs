//! Find tables by the `#+key: value` metadata they carry, instead of by file name.

use std::{
    collections::{HashMap, HashSet},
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

/// A query into the metadata, i.e. a list of `key:value` pairs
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

impl Query {
    fn is_empty(&self) -> bool {
        self.0.is_empty()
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

/// Maps each `#+key: value` metadata pair found on the search path to the tables
/// that carry it.
#[derive(Debug, Clone)]
pub struct Index(HashMap<PathBuf, HashMap<String, HashSet<String>>>);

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

    /// Positive-scoring candidates, best first, using C lou_findTable's
    /// non-fuzzy feature penalties and implied Unicode-range preference.
    /// Ties use lexical path order. Locale supplies language/region defaults.
    pub fn find(&self, query: &Query) -> Vec<&Path> {
        if query.is_empty() {
            return Vec::new();
        }
        let mut requested: HashMap<String, String> = query
            .0
            .iter()
            .map(|(key, value)| (key.to_ascii_lowercase(), value.to_ascii_lowercase()))
            .collect();
        requested
            .entry("unicode-range".into())
            .or_insert_with(|| "ucs4".into());
        let mut found: Vec<_> = self
            .0
            .iter()
            .filter_map(|(path, features)| {
                let mut score = 0i32;
                for (key, value) in &requested {
                    score += match features.get(key) {
                        None => -20,
                        Some(values) if values.contains(value) => 10,
                        Some(values)
                            if key == "unicode-range"
                                && value == "ucs4"
                                && values.contains("ucs2") =>
                        {
                            9
                        }
                        Some(values)
                            if (key == "language" || key == "region")
                                && values.iter().any(|range| {
                                    value
                                        .strip_prefix(range)
                                        .is_some_and(|tail| tail.starts_with('-'))
                                }) =>
                        {
                            10
                        }
                        Some(_) => -100,
                    };
                }
                score -= features
                    .keys()
                    .filter(|key| !requested.contains_key(*key))
                    .count() as i32;
                (score > 0).then_some((score, path.as_path()))
            })
            .collect();
        found.sort_by(|(a_score, a_path), (b_score, b_path)| {
            b_score.cmp(a_score).then_with(|| a_path.cmp(b_path))
        });
        found.into_iter().map(|(_, path)| path).collect()
    }

    /// Derive the index by walking the whole of `search_path` and reading the
    /// metadata out of every table on it.
    fn build(search_path: &SearchPath) -> Result<Self, MetadataError> {
        let mut index: HashMap<PathBuf, HashMap<String, HashSet<String>>> = HashMap::new();

        for dir in search_path.iter() {
            for entry in fs::read_dir(dir)? {
                let path = entry?.path();

                if let Ok(content) = fs::read_to_string(&path) {
                    for line in content.lines() {
                        if let Some(line) = line.strip_prefix("#+")
                            && let Some((key, value)) = line.split_once(':')
                        {
                            let k = key.trim();
                            let v = value.trim();
                            if !k.is_empty()
                                && !v.is_empty()
                                && k.chars().all(|c| c.is_ascii_alphanumeric() || c == '-')
                                && v.chars().all(|c| c.is_ascii_graphic())
                            {
                                index
                                    .entry(path.clone())
                                    .or_default()
                                    .entry(k.to_ascii_lowercase())
                                    .or_default()
                                    .insert(v.to_ascii_lowercase());
                            }
                        }
                    }
                }
            }
        }
        for features in index.values_mut() {
            if let Some(locale) = features.get("locale").cloned() {
                features
                    .entry("language".into())
                    .or_insert_with(|| locale.clone());
                features.entry("region".into()).or_insert(locale);
                features.remove("locale");
            }
            if let Some(language) = features.get("language").cloned() {
                features.entry("region".into()).or_insert(language);
            }
            features
                .entry("unicode-range".into())
                .or_insert_with(|| HashSet::from(["ucs2".into()]));
        }
        Ok(Self(index))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn explicit_unicode_range_outranks_the_ucs2_default() {
        let dir = std::env::temp_dir().join(format!("louis-metadata-range-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(
            dir.join("a.utb"),
            "#+language: qqq\n#+unicode-range: ucs2\n",
        )
        .unwrap();
        fs::write(
            dir.join("z.utb"),
            "#+language: qqq\n#+unicode-range: ucs4\n",
        )
        .unwrap();
        let index = Index::with_search_path(vec![dir.clone()]).unwrap();
        assert_eq!(
            index.find(&"language:qqq".parse().unwrap()),
            [dir.join("z.utb"), dir.join("a.utb")]
        );
        assert_eq!(
            index.find(&"language:qqq unicode-range:ucs2".parse().unwrap()),
            [dir.join("a.utb")]
        );
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn find_returns_the_tables_carrying_every_pair_sorted() {
        let dir = std::env::temp_dir().join(format!("louis-metadata-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("b.utb"), "#+language: de\n#+grade: 2\n").unwrap();
        fs::write(dir.join("a.utb"), "#+language: de\n#+grade: 2\n").unwrap();
        fs::write(dir.join("c.utb"), "#+language: de\n#+grade: 1\n").unwrap();
        let index = Index::with_search_path(vec![dir.clone()]).unwrap();
        let found = index.find(&"language:de grade:2".parse().unwrap());
        assert_eq!(found, [dir.join("a.utb"), dir.join("b.utb")]);
        assert!(index.find(&"language:fr".parse().unwrap()).is_empty());
        assert!("language=de".parse::<Query>().is_err());
        assert!("language:".parse::<Query>().is_err());
        fs::remove_dir_all(&dir).unwrap();
    }
}
