#![doc = include_str!("../README.md")]

include!(concat!(env!("OUT_DIR"), "/tables.rs"));

/// The text of the table or `.dic` file called `name`, or `None` if there is none.
pub fn get(name: &str) -> Option<String> {
    let i = TABLES.binary_search_by_key(&name, |(n, _)| n).ok()?;
    let text = miniz_oxide::inflate::decompress_to_vec(TABLES[i].1)
        .expect("the build script compressed it");
    Some(String::from_utf8(text).expect("the build script read it as UTF-8"))
}

/// The name of each table that has metadata, and its `#+key: value` and `#-key: value` lines.
pub fn headers() -> &'static [(&'static str, &'static str)] {
    HEADERS
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_file_comes_back_as_it_is() {
        for (name, _) in TABLES {
            let on_disk = std::fs::read_to_string(format!("tables/{name}")).unwrap();
            assert_eq!(get(name).as_deref(), Some(on_disk.as_str()), "{name}");
        }
    }

    #[test]
    fn an_unknown_name_is_none() {
        assert_eq!(get("no-such-table.ctb"), None);
    }
}
