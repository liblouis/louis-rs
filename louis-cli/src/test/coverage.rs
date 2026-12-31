//! Rule coverage for YAML tests. The unit is a source line, even when a
//! table is included more than once or used in both directions.

use std::collections::{BTreeMap, HashMap};
use std::fmt::Write;
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::atomic::{AtomicBool, Ordering};

use louis::internals::translator::TranslationStage;
use rayon::prelude::*;
use tabled::{
    Table, Tabled,
    settings::{Border, Style, object::Rows},
};

use super::{AnchoredRule, Table as TestTable, Test, TranslationPipeline};

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum Source {
    File(PathBuf),
    // An inline table has no path and its own line numbers start at 1. Identify
    // it by the line of the table key, which stays the same across tests blocks.
    Inline(usize),
}

struct Usage {
    hit: bool,
    text: String,
}

#[derive(Default)]
struct Coverage {
    rules: BTreeMap<(Source, usize), Usage>,
    errors: Vec<String>,
}

impl Coverage {
    fn record(
        &mut self,
        table: &TestTable,
        rules: &[AnchoredRule],
        pipeline: &TranslationPipeline,
        tests: &[Test],
        summary: bool,
    ) {
        // Keep one flag per rule, not a set of paths per test. The trace owns
        // its origins, so look them up by borrowed path before dropping it.
        let hits: HashMap<_, _> = rules
            .iter()
            .map(|r| ((r.path(), r.line()), AtomicBool::new(false)))
            .collect();
        tests.par_iter().filter(|t| !t.skipped).for_each(|test| {
            let trace = pipeline.trace_with_options(&test.input, &test.options());
            for step in trace.iter().flatten() {
                // The display table encodes the braille. It is separate from
                // the translation table, even if both are inline.
                if step.stage() != TranslationStage::Display
                    && let Some(rule) = step.origin()
                    && let Some(hit) = hits.get(&(rule.path(), rule.line()))
                {
                    hit.store(true, Ordering::Relaxed);
                }
            }
        });

        for rule in rules {
            let source = match (rule.path(), table) {
                (Some(path), _) => Source::File(path.to_owned()),
                (None, TestTable::Inline { line, .. }) => Source::Inline(*line),
                (None, _) => continue,
            };
            let hit = hits[&(rule.path(), rule.line())].load(Ordering::Relaxed);
            self.rules
                .entry((source, rule.line()))
                .and_modify(|usage| usage.hit |= hit)
                .or_insert_with(|| Usage {
                    hit,
                    text: if summary || hit {
                        String::new()
                    } else {
                        rule.rule.to_string()
                    },
                });
        }
    }
}

#[derive(Default, Tabled)]
struct Summary {
    #[tabled(rename = "YAML File")]
    file: String,
    #[tabled(rename = "Rules")]
    rules: usize,
    #[tabled(rename = "Not Exercised")]
    missing: usize,
}

struct Report {
    row: Summary,
    details: String,
    errors: Vec<String>,
}

fn measure(path: &Path, summary: bool) -> Result<Report, String> {
    let mut coverage = Coverage::default();
    crate::yaml_parser(path)?
        .for_each_matrix(|suite| {
            let result = suite.for_each_table(|table, rules, pipeline, _, tests| {
                coverage.record(table, rules, pipeline, tests, summary);
            });
            if let Err(error) = result {
                coverage.errors.push(error.to_string());
            }
        })
        .map_err(|e| format!("{}: {e}", path.display()))?;

    // Reduce each file to its output before collecting all the results.
    let mut row = Summary {
        file: path
            .file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .into_owned(),
        rules: coverage.rules.len(),
        missing: 0,
    };
    let mut details = String::new();
    for ((source, line), usage) in coverage.rules {
        if usage.hit {
            continue;
        }
        row.missing += 1;
        if !summary {
            let name = match source {
                Source::File(path) => path.display().to_string(),
                Source::Inline(n) => format!("<inline at YAML line {n}>"),
            };
            // A space rule can itself define a newline or a control character.
            writeln!(details, "  {name}:{line} {}", usage.text.escape_debug()).unwrap();
        }
    }
    Ok(Report {
        row,
        details,
        errors: coverage.errors,
    })
}

pub fn report(paths: &[PathBuf], summary: bool) -> ExitCode {
    eprintln!("warning: coverage is experimental");
    let reports: Vec<_> = paths
        .par_iter()
        .map(|path| measure(path, summary))
        .collect();
    let mut status = ExitCode::SUCCESS;
    let mut rows = Vec::new();
    let mut total = Summary {
        file: "Total".into(),
        ..Summary::default()
    };
    for (path, result) in paths.iter().zip(reports) {
        let Report {
            row,
            details,
            errors,
        } = match result {
            Ok(report) => report,
            Err(error) => {
                eprintln!("{error}");
                status = ExitCode::FAILURE;
                continue;
            }
        };
        for error in errors {
            eprintln!("{}: {error}", path.display());
        }
        if summary {
            total.rules += row.rules;
            total.missing += row.missing;
            rows.push(row);
        } else {
            print!("{}:\n{details}", row.file);
        }
    }
    if summary {
        rows.sort_by_key(|row| row.rules);
        rows.push(total);
        let mut table = Table::new(rows);
        table.with(Style::sharp());
        table.modify(Rows::last(), Border::inherit(Style::sharp()));
        println!("{table}");
    }
    status
}
