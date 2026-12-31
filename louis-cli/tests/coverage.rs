//! Exercise coverage through the same YAML and command-line interfaces as check.

use std::{env, fs, process::Command};

fn coverage(name: &str, yaml: &str, summary: bool) -> String {
    let path = env::temp_dir().join(format!("louis-{}-{name}.yaml", std::process::id()));
    fs::write(&path, yaml).unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_louis"));
    command
        .arg("coverage")
        .env("LOUIS_TABLE_PATH", env::temp_dir());
    if summary {
        command.arg("--summary");
    }
    let result = command.arg(&path).output().unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    String::from_utf8(result.stdout).unwrap()
}

#[test]
fn an_included_table_shares_its_hits_with_the_same_file_used_directly() {
    let table = format!("louis-{}-shared.utb", std::process::id());
    let path = env::temp_dir().join(&table);
    fs::write(&path, "letter a 1\nletter b 12\nletter c 14\n").unwrap();
    let yaml = format!(
        "table: {table}
tests:
  - [a, ⠁]
table: |
  include {table}
tests:
  - [b, ⠃]
"
    );
    let report = coverage("shared", &yaml, false);
    fs::remove_file(path).unwrap();
    assert_eq!(report.lines().count(), 2, "{report}");
    assert!(report.contains(&format!("{table}:3 letter c ")), "{report}");
}

#[test]
fn repeated_tests_share_rules_but_separate_inline_tables_do_not() {
    let yaml = "table: |
  letter a 1
  letter b 12
  letter c 14
tests:
  - [aa, ⠁⠁]
  - [c, ⠉, {maxOutputLength: 1}]
tests:
  - [b, wrong, {xfail: true}]
table: |
  letter d 145
  letter e 15
tests:
  - [e, ⠑]
";
    let report = coverage("inline", yaml, false);
    let lines: Vec<_> = report.lines().skip(1).collect();
    assert_eq!(lines.len(), 2, "{report}");
    assert!(lines[0].contains(":3 letter c "), "{report}");
    assert!(lines[1].contains(":1 letter d "), "{report}");

    let summary = coverage("inline", yaml, true);
    let counts: Vec<_> = summary
        .lines()
        .find(|s| s.contains("Total"))
        .unwrap()
        .split('│')
        .filter_map(|s| s.trim().parse::<usize>().ok())
        .collect();
    assert_eq!(counts, [5, 2], "{summary}");
}

#[test]
fn both_directions_uses_the_display_table_without_counting_its_rules() {
    // The display mapping and the unused letter c are both on line 3.
    let yaml = "display: |
  display A 1
  display C 14
  display B 12
table: |
  letter a 1
  letter b 12
  letter c 14
flags: {testmode: bothDirections}
tests:
  - [a, B, {xfail: true}]
";
    let report = coverage("display", yaml, false);
    let forward_only = option_env!("LOUIS_TEST_FORWARD_ONLY").is_some();
    assert_eq!(
        report.lines().count(),
        if forward_only { 3 } else { 2 },
        "{report}"
    );
    assert_eq!(report.contains(":2 letter b "), forward_only, "{report}");
    assert!(report.contains(":3 letter c "), "{report}");
}

#[test]
fn cursor_options_apply_and_control_characters_stay_on_one_line() {
    let yaml = r"table: |
  letter a 1
  letter b 12
  word ab 123
  space \x000a 0
  space \x001b 0
tests:
  - [ab, ⠁⠃, {mode: [compbrlAtCursor], cursorPos: [0, 0]}]
";
    let report = coverage("cursor", yaml, false);
    assert_eq!(report.lines().count(), 4, "{report:?}");
    assert!(report.contains(":3 word ab "), "{report:?}");
    assert!(report.contains(r":4 space \n "), "{report:?}");
    assert!(!report.contains('\x1b'));
}
