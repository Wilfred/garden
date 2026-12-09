use serde::Serialize;
use std::io::IsTerminal;
use std::path::{Path, PathBuf};
use std::rc::Rc;

use crate::checks::check_toplevel_items_in_env;
use crate::diagnostics::{format_diagnostic, Autofix, Diagnostic, Severity};
use crate::parser::ast::IdGenerator;
use crate::parser::diagnostics::ErrorMessage;
use crate::parser::diagnostics::MessagePart::*;
use crate::parser::position::Position;
use crate::parser::vfs::{to_project_relative, Vfs};
use crate::parser::{parse_toplevel_items, ParseError};
use crate::{load_toplevel_items, Env};

/// A diagnostic that can be serialized. Messages and positions are
/// stored in an IDE friendly format.
///
/// See also `Diagnostic`.
#[derive(Debug, Serialize)]
struct CheckDiagnostic {
    #[serde(skip)]
    position: Position,
    #[serde(skip)]
    notes: Vec<(ErrorMessage, Position)>,
    path: PathBuf,
    // TODO: Could we just use Position here? The only downside of
    // using Position directly is that a file with a large number of
    // errors will repeat the same file name many times in the JSON
    // output.
    /// 1-indexed.
    line_number: usize,
    end_line_number: usize,
    column: usize,
    end_column: usize,
    message: String,
    severity: Severity,
}

/// Apply fixes to the source code, returning the modified source.
fn apply_fixes(src: &str, fixes: &[Autofix]) -> String {
    let mut fixes = fixes.to_vec();

    // Sort fixes by start offset in descending order so we can apply
    // them from the end without invalidating earlier offsets.
    fixes.sort_by_key(|b| std::cmp::Reverse(b.position.start_offset));

    let mut result = src.to_owned();
    let mut next_start = src.len();
    for fix in fixes {
        let start = fix.position.start_offset;
        let end = fix.position.end_offset;
        // Overlapping fixes refer to source that has already been edited.
        if end > next_start {
            continue;
        }
        next_start = start;
        result = format!("{}{}{}", &result[..start], fix.new_text, &result[end..]);
    }
    result
}

pub(crate) fn check(
    path: &Path,
    src: &str,
    json: bool,
    fix: bool,
    stdout: bool,
    ignore_warnings: bool,
    original_path: &Path,
) {
    let use_color = std::io::stdout().is_terminal() && !json && !fix;

    let mut diagnostics = vec![];
    let mut all_fixes: Vec<Autofix> = vec![];

    let mut id_gen = IdGenerator::default();
    let (vfs, vfs_path) = Vfs::singleton(path.to_owned(), src.to_owned());

    let (items, errors) = parse_toplevel_items(&vfs_path, src, &mut id_gen);

    let mut env = Env::new(id_gen, vfs);

    for e in errors.into_iter() {
        match e {
            ParseError::Invalid {
                position,
                message,
                notes,
                fixes,
            } => {
                all_fixes.extend(fixes);

                // Expose line numbers as 1-indexed.
                diagnostics.push(CheckDiagnostic {
                    path: to_project_relative(&position.path, &env.project_root),
                    position: position.clone(),
                    line_number: position.line_number + 1,
                    end_line_number: position.end_line_number + 1,
                    column: position.column,
                    end_column: position.end_column,
                    message: if use_color {
                        message.as_styled_string()
                    } else {
                        message.as_string()
                    },
                    severity: Severity::Error,
                    notes,
                });
            }
            ParseError::Incomplete {
                message, position, ..
            } => {
                diagnostics.push(CheckDiagnostic {
                    path: to_project_relative(&position.path, &env.project_root),
                    position: position.clone(),
                    line_number: position.line_number + 1,
                    end_line_number: position.end_line_number + 1,
                    column: position.column,
                    end_column: position.end_column,
                    message: if use_color {
                        message.as_styled_string()
                    } else {
                        message.as_string()
                    },
                    severity: Severity::Error,
                    notes: vec![],
                });
            }
        };
    }

    // If we have syntax errors, don't bother checking anything else,
    // as it has a high false positive rate and it's hard to see what
    // needs fixing next.
    if diagnostics.is_empty() {
        let ns = env.get_or_create_namespace(path);
        let (mut raw_diagnostics, _) = load_toplevel_items(&items, &mut env, Rc::clone(&ns));
        raw_diagnostics.extend(check_toplevel_items_in_env(&vfs_path, &items, &env, ns));

        for Diagnostic {
            message,
            position,
            severity,
            notes,
            fixes,
        } in raw_diagnostics
        {
            all_fixes.extend(fixes);

            diagnostics.push(CheckDiagnostic {
                path: to_project_relative(&position.path, &env.project_root),
                position: position.clone(),
                line_number: position.line_number + 1,
                end_line_number: position.end_line_number + 1,
                column: position.column,
                end_column: position.end_column,
                message: if use_color {
                    message.as_styled_string()
                } else {
                    message.as_string()
                },
                severity,
                notes,
            });
        }
    }

    if ignore_warnings {
        diagnostics.retain(|d| d.severity != Severity::Warning);
    }

    if fix {
        if all_fixes.is_empty() {
            // No fixes to apply.
            if stdout {
                print!("{}", src);
            }
            return;
        }

        let fixed_src = apply_fixes(src, &all_fixes);
        if stdout {
            print!("{}", fixed_src);
        } else {
            std::fs::write(original_path, &fixed_src).expect("Failed to write fixed file");
        }
        return;
    }

    for (i, diagnostic) in diagnostics.iter().enumerate() {
        let s = if json {
            serde_json::to_string(diagnostic).expect("TODO: can this ever fail?")
        } else {
            format_diagnostic(
                &ErrorMessage(vec![Text(diagnostic.message.clone())]),
                &diagnostic.position,
                &env.project_root,
                diagnostic.severity,
                &diagnostic.notes,
                &env.vfs,
            )
        };

        println!("{}{}", if i == 0 { "" } else { "\n" }, s);
    }

    if !diagnostics.is_empty() {
        if !json && !all_fixes.is_empty() {
            let num_fixable = all_fixes.len();
            eprintln!(
                "\n{} {} can be fixed automatically (use `--fix`).",
                num_fixable,
                if num_fixable == 1 { "issue" } else { "issues" }
            );
        }
        std::process::exit(1);
    }
}
