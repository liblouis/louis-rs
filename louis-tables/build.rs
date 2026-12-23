//! Generates `tables.rs`, which `lib.rs` includes: the files in `tables/`, each compressed on
//! its own, and the metadata lines of those that have some. The tables stay plain text in git;
//! only what goes into the binary is compressed.

use std::{env, fmt::Write, fs, path::Path};

/// The `#+key: value` and `#-key: value` lines in the header of a table, the comments and
/// empty lines before its first rule. What they mean is up to louis-rs.
fn metadata(text: &str) -> String {
    text.lines()
        .take_while(|line| line.starts_with('#') || line.trim().is_empty())
        .filter(|line| (line.starts_with("#+") || line.starts_with("#-")) && line.contains(':'))
        .fold(String::new(), |lines, line| lines + line + "\n")
}

fn main() {
    println!("cargo::rerun-if-changed=build.rs");
    println!("cargo::rerun-if-changed=tables");
    let out = env::var("OUT_DIR").unwrap();
    let out = Path::new(&out);

    let mut names: Vec<String> = fs::read_dir("tables")
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect();
    // sorted, so that a name can be found by binary search
    names.sort();

    let (mut tables, mut headers) = (String::new(), String::new());
    for (i, name) in names.iter().enumerate() {
        let text = fs::read_to_string(Path::new("tables").join(name))
            .unwrap_or_else(|error| panic!("{name}: {error}"));
        let compressed = miniz_oxide::deflate::compress_to_vec(text.as_bytes(), 9);
        fs::write(out.join(format!("{i}.z")), compressed).unwrap();
        writeln!(
            tables,
            r#"({name:?}, include_bytes!(concat!(env!("OUT_DIR"), "/{i}.z"))),"#
        )
        .unwrap();
        let header = metadata(&text);
        if !header.is_empty() {
            writeln!(headers, "({name:?}, {header:?}),").unwrap();
        }
    }
    let code = format!(
        "static TABLES: &[(&str, &[u8])] = &[\n{tables}];\n\
         static HEADERS: &[(&str, &str)] = &[\n{headers}];\n"
    );
    fs::write(out.join("tables.rs"), code).unwrap();
}
