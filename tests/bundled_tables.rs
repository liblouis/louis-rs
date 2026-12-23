//! The tables of the `tables` feature load, with no directory on disk.

use std::fs;

use louis::{
    BrailleEncoding, BundledTables, Direction, TableProvider, Translator, metadata::Index,
};
use rayon::prelude::*;

const TABLES: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/louis-tables/tables");

/// Every table that is used on its own compiles in both directions, like `louis check-table`.
#[test]
fn every_table_compiles() {
    // it-it-comp6.utb needs liblouis#2196, th-g2.ctb liblouis#2197 and ht-g1.utb liblouis#2261
    let known_failures = ["ht-g1.utb", "it-it-comp6.utb", "th-g2.ctb"];

    let names: Vec<String> = fs::read_dir(TABLES)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .filter(|name| [".ctb", ".utb", ".tbl"].iter().any(|e| name.ends_with(e)))
        .collect();
    let compiles = |name: &String| {
        [Direction::Forward, Direction::Backward]
            .into_iter()
            .all(|direction| Translator::with_provider(&[name], direction, &BundledTables).is_ok())
    };
    // in parallel, as compiling them all takes long in a debug build
    let mut failures: Vec<_> = names.par_iter().filter(|name| !compiles(name)).collect();
    failures.sort_unstable();
    assert_eq!(failures, known_failures);
}

/// The index built from the header lines the build script collects finds what the one built
/// from the files finds.
#[test]
fn the_index_finds_what_an_index_of_the_files_finds() {
    let bundled = Index::bundled();
    let files = Index::with_search_path([TABLES]).unwrap();
    for query in [
        "language:de grade:2",
        "language:de-CH contraction:full",
        "language:no",
        "type:literary",
        "type:computer",
        "direction:forward",
        "dots:8",
    ] {
        let query = query.parse().unwrap();
        let expected: Vec<_> = files
            .find(&query)
            .iter()
            .map(|path| path.strip_prefix(TABLES).unwrap())
            .collect();
        assert!(!expected.is_empty(), "{query}");
        assert_eq!(bundled.find(&query), expected, "{query}");
        assert!(BundledTables.table(expected[0].to_str().unwrap()).is_some());
    }
}

#[test]
fn every_table_in_the_index_has_a_display_name() {
    let index = Index::bundled();
    assert!(index.tables().count() > 200);
    for table in index.tables() {
        let path = table.path().display();
        assert!(table.values("display-name").next().is_some(), "{path}");
    }
}

#[test]
fn a_braille_encoding_loads() {
    let encoding = BrailleEncoding::with_provider("en-us-brf.dis", &BundledTables).unwrap();
    assert_eq!(encoding.encoder().encode("⠮"), "!");
}
