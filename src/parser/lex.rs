use lazy_static::lazy_static;
use line_numbers::LinePositions;
use regex::Regex;
use std::rc::Rc;

use crate::parser::diagnostics::ErrorMessage;
use crate::parser::position::Position;
use crate::{msgcode, msgtext, ParseError};

use super::vfs::VfsPathBuf;

lazy_static! {
    pub(crate) static ref FLOAT_RE: Regex = Regex::new(r"^-?[0-9][0-9_]*\.[0-9][0-9_]*").unwrap();
    pub(crate) static ref INTEGER_RE: Regex = Regex::new(r"^-?[0-9][0-9_]*").unwrap();
    pub(crate) static ref STRING_RE: Regex = Regex::new(r#"^"(\\.|[^"])*("|\z)"#).unwrap();
    pub(crate) static ref SYMBOL_RE: Regex = Regex::new(r"^[a-zA-Z_][a-zA-Z0-9_]*").unwrap();
}

/// Three character binary operators.
const THREE_CHAR_OPERATORS: &[&str] = &["<=.", ">=."];

/// Two character binary operators.
const TWO_CHAR_OPERATORS: &[&str] = &[
    "==", "!=", ">=", "<=", "&&", "||", "+=", "-=", "**", "+.", "-.", "*.", "/.", "<.", ">.",
];

/// Lexemes that aren't infix operators.
const TWO_CHAR_TOKENS: &[&str] = &["=>", "::"];

/// Single character binary operators. Note that some of these
/// operators can occur in other syntactic positions, specifically `<`
/// and `>` can be used in type annotations.
const ONE_CHAR_OPERATORS: &[char] = &['+', '-', '*', '/', '%', '^', '=', '<', '>', '&', '|'];

// Lexemes that aren't infix operators.
const ONE_CHAR_TOKENS: &[char] = &['(', ')', '{', '}', ',', '[', ']', '.', ':'];

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Token<'a> {
    pub(crate) position: Position,
    pub(crate) text: &'a str,
    /// Comments before this token.
    pub(crate) preceding_comments: Vec<(Position, &'a str)>,
}

#[derive(Debug, Clone)]
pub(crate) struct TokenStream<'a> {
    pub(crate) vfs_path: VfsPathBuf,
    tokens: Vec<Token<'a>>,
    /// The index of our current position in the underlying vec.
    pub(crate) idx: usize,
    /// Comments after the last token in the file.
    pub(crate) trailing_comments: Vec<(Position, &'a str)>,
}

impl<'a> TokenStream<'a> {
    pub(crate) fn is_empty(&self) -> bool {
        self.tokens.get(self.idx).is_none()
    }

    /// Get the next token in this stream.
    pub(crate) fn pop(&mut self) -> Option<Token<'a>> {
        match self.tokens.get(self.idx) {
            Some(token) => {
                self.idx += 1;
                Some(token.clone())
            }
            None => None,
        }
    }

    pub(crate) fn unpop(&mut self) {
        assert!(self.idx > 0);
        self.idx -= 1;
    }

    pub(crate) fn peek(&self) -> Option<Token<'a>> {
        self.tokens.get(self.idx).cloned()
    }

    pub(crate) fn peek_at(&self, offset: usize) -> Option<Token<'a>> {
        self.tokens.get(self.idx + offset).cloned()
    }

    pub(crate) fn peek_two(&self) -> Option<(Token<'a>, Token<'a>)> {
        match (self.tokens.get(self.idx), self.tokens.get(self.idx + 1)) {
            (Some(token1), Some(token2)) => Some((token1.clone(), token2.clone())),
            _ => None,
        }
    }

    pub(crate) fn prev(&self) -> Option<Token<'a>> {
        if self.idx == 0 {
            return None;
        }

        self.tokens.get(self.idx - 1).cloned()
    }
}

pub(crate) fn lex_between<'a>(
    vfs_path: &VfsPathBuf,
    s: &'a str,
    offset: usize,
    end_offset: usize,
) -> (TokenStream<'a>, Vec<ParseError>) {
    assert!(end_offset <= s.len());

    let vfs_path = vfs_path.clone();

    let lp = LinePositions::from(s);
    let mut tokens: Vec<Token<'a>> = vec![];
    let mut errors: Vec<ParseError> = vec![];

    let mut preceding_comments = vec![];
    let mut offset = offset;

    // Skip shebang if present at the beginning of the file.
    if offset == 0 && s.starts_with('#') {
        offset = s.find('\n').unwrap_or(s.len());
    }

    'outer: while offset < end_offset {
        let s = &s[offset..];

        // Skip over comments.
        if s.starts_with("//") {
            let (line_number, column) = lp.from_offset(offset);
            if let Some(i) = s.find('\n') {
                preceding_comments.push((
                    Position {
                        start_offset: offset,
                        end_offset: offset + i,
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + i,
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    &s[0..i + 1],
                ));
                offset += i + 1;
            } else {
                // Comment at EOF without a trailing newline.
                preceding_comments.push((
                    Position {
                        start_offset: offset,
                        end_offset: offset + s.len(),
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + s.len(),
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    s,
                ));
                offset += s.len();
            }
            continue;
        }

        // Skip over other whitespace.
        let Some(first_char) = s.chars().next() else {
            break;
        };
        if first_char.is_whitespace() {
            offset += first_char.len_utf8();
            continue;
        }

        // Two character binary operators.
        for token_str in THREE_CHAR_OPERATORS
            .iter()
            .chain(TWO_CHAR_OPERATORS.iter())
            .chain(TWO_CHAR_TOKENS.iter())
        {
            if s.starts_with(token_str) {
                let (line_number, column) = lp.from_offset(offset);

                tokens.push(Token {
                    position: Position {
                        start_offset: offset,
                        end_offset: offset + token_str.len(),
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + token_str.len(),
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    text: &s[0..token_str.len()],
                    preceding_comments,
                });
                preceding_comments = vec![];

                offset += token_str.len();
                continue 'outer;
            }
        }

        // Match floats before integers, so 1.5 is treated as a float,
        // not integer 1 followed by .5.
        if let Some(float_match) = FLOAT_RE.find(s) {
            let (line_number, column) = lp.from_offset(offset);

            tokens.push(Token {
                position: Position {
                    start_offset: offset,
                    end_offset: offset + float_match.end(),
                    line_number: line_number.as_usize(),
                    end_line_number: line_number.as_usize(),
                    column,
                    end_column: column + float_match.end(),
                    path: Rc::clone(&vfs_path.path),
                    vfs_path: vfs_path.clone(),
                },
                text: float_match.as_str(),
                preceding_comments,
            });
            preceding_comments = vec![];

            offset += float_match.end();
            continue;
        }

        // Match integers before binary operators, so -1 is treated as
        // a single integer literal, not the token - followed by 1.
        if let Some(integer_match) = INTEGER_RE.find(s) {
            let (line_number, column) = lp.from_offset(offset);

            tokens.push(Token {
                position: Position {
                    start_offset: offset,
                    end_offset: offset + integer_match.end(),
                    line_number: line_number.as_usize(),
                    end_line_number: line_number.as_usize(),
                    column,
                    end_column: column + integer_match.end(),
                    path: Rc::clone(&vfs_path.path),
                    vfs_path: vfs_path.clone(),
                },
                text: integer_match.as_str(),
                preceding_comments,
            });
            preceding_comments = vec![];

            offset += integer_match.end();
            continue;
        }

        // One character operators and lexemes.
        for token_char in ONE_CHAR_OPERATORS.iter().chain(ONE_CHAR_TOKENS.iter()) {
            if s.starts_with(*token_char) {
                let (line_number, column) = lp.from_offset(offset);

                tokens.push(Token {
                    position: Position {
                        start_offset: offset,
                        end_offset: offset + 1,
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + 1,
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    text: &s[0..1],
                    preceding_comments,
                });
                preceding_comments = vec![];

                offset += 1;
                continue 'outer;
            }
        }
        if let Some(string_match) = STRING_RE.find(s) {
            let text = string_match.as_str();
            let (line_number, column) = lp.from_offset(offset);
            if text.ends_with('"') {
                // Well-formed string literal.
                tokens.push(Token {
                    position: Position {
                        start_offset: offset,
                        end_offset: offset + string_match.end(),
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + string_match.end(),
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    text,
                    preceding_comments,
                });

                offset += string_match.end();
            } else {
                // String literal without a closing
                // doublequote. Consume up to the end of the line.
                //
                // This is particularly important when syntax
                // highlighting partially written code, such as REPL
                // snippets.
                let text_content = match text.split_once("\n") {
                    Some((before, _after)) => before,
                    None => text,
                };

                errors.push(ParseError::Invalid {
                    position: Position {
                        start_offset: offset,
                        end_offset: offset + text_content.len(),
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + text_content.len(),
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    message: ErrorMessage(vec![msgtext!("Unclosed string literal.")]),
                    // TODO: include previous string position, which
                    // was probably not closed correctly.
                    notes: vec![],
                    fixes: vec![],
                });

                tokens.push(Token {
                    position: Position {
                        start_offset: offset,
                        end_offset: offset + text_content.len(),
                        line_number: line_number.as_usize(),
                        end_line_number: line_number.as_usize(),
                        column,
                        end_column: column + text_content.len(),
                        path: Rc::clone(&vfs_path.path),
                        vfs_path: vfs_path.clone(),
                    },
                    text: text_content,
                    preceding_comments,
                });

                offset += text_content.len();
            }

            preceding_comments = vec![];
        } else if let Some(variable_match) = SYMBOL_RE.find(s) {
            let (line_number, column) = lp.from_offset(offset);

            tokens.push(Token {
                position: Position {
                    start_offset: offset,
                    end_offset: offset + variable_match.end(),
                    line_number: line_number.as_usize(),
                    end_line_number: line_number.as_usize(),
                    column,
                    end_column: column + variable_match.end(),
                    path: Rc::clone(&vfs_path.path),
                    vfs_path: vfs_path.clone(),
                },
                text: variable_match.as_str(),
                preceding_comments,
            });
            preceding_comments = vec![];

            offset += variable_match.end();
        } else {
            let (line_number, column) = lp.from_offset(offset);
            let position = Position {
                start_offset: offset,
                end_offset: offset + first_char.len_utf8(),
                line_number: line_number.as_usize(),
                end_line_number: line_number.as_usize(),
                column,
                end_column: column + first_char.len_utf8(),
                path: Rc::clone(&vfs_path.path),
                vfs_path: vfs_path.clone(),
            };

            let mut message = vec![msgtext!("Unrecognized syntax "), msgcode!("{}", first_char)];
            let mut fixes = vec![];

            if first_char == '!' {
                message.extend([
                    msgtext!(". For logical negation, use "),
                    msgcode!("not(value)"),
                    msgtext!("."),
                ]);
            } else if first_char == ';' {
                message.push(msgtext!(". Remove the semicolon."));

                fixes.push(crate::diagnostics::Autofix {
                    description: "Remove this.".to_owned(),
                    position: position.clone(),
                    new_text: "".to_owned(),
                })
            }

            errors.push(ParseError::Invalid {
                position,
                message: ErrorMessage(message),
                notes: vec![],
                fixes,
            });

            offset += first_char.len_utf8();
        }
    }

    (
        TokenStream {
            vfs_path: vfs_path.clone(),
            tokens,
            idx: 0,
            trailing_comments: preceding_comments,
        },
        errors,
    )
}

pub(crate) fn lex<'a>(vfs_path: &VfsPathBuf, s: &'a str) -> (TokenStream<'a>, Vec<ParseError>) {
    lex_between(vfs_path, s, 0, s.len())
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;
    use std::rc::Rc;

    use crate::parser::vfs::VfsId;

    use super::*;

    #[test]
    fn test_lex_no_offset() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        let tokens = lex(&vfs_path, "1").0;
        assert_eq!(
            tokens.peek(),
            Some(Token {
                position: Position {
                    start_offset: 0,
                    end_offset: 1,
                    line_number: 0,
                    end_line_number: 0,
                    column: 0,
                    end_column: 1,
                    path: PathBuf::from("__test.gdn").into(),
                    vfs_path
                },
                text: "1",
                preceding_comments: vec![],
            })
        );
    }

    #[test]
    fn test_lex_with_offset() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        let tokens = lex(&vfs_path, " a").0;
        assert_eq!(
            tokens.peek(),
            Some(Token {
                position: Position {
                    start_offset: 1,
                    end_offset: 2,
                    line_number: 0,
                    end_line_number: 0,
                    column: 1,
                    end_column: 2,
                    path: PathBuf::from("__test.gdn").into(),
                    vfs_path: VfsPathBuf {
                        path: Rc::new(PathBuf::from("__test.gdn")),
                        id: VfsId(1)
                    }
                },
                text: "a",
                preceding_comments: vec![],
            })
        );
    }

    #[test]
    fn test_lex_spaces() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        assert_eq!(
            lex(&vfs_path, "1 + 2")
                .0
                .tokens
                .iter()
                .map(|token| token.text)
                .collect::<Vec<_>>(),
            vec!["1", "+", "2"]
        );
    }

    #[test]
    fn test_lex_no_spaces() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        assert_eq!(
            lex(&vfs_path, "1+2")
                .0
                .tokens
                .iter()
                .map(|token| token.text)
                .collect::<Vec<_>>(),
            vec!["1", "+", "2"]
        );
    }

    #[test]
    fn test_lex_comment() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        let tokens = lex(&vfs_path, "// 2\n1").0;
        assert_eq!(
            tokens.peek(),
            Some(Token {
                position: Position {
                    start_offset: 5,
                    end_offset: 6,
                    line_number: 1,
                    end_line_number: 1,
                    column: 0,
                    end_column: 1,
                    path: PathBuf::from("__test.gdn").into(),
                    vfs_path: VfsPathBuf {
                        path: Rc::new(PathBuf::from("__test.gdn")),
                        id: VfsId(1)
                    }
                },
                text: "1",
                preceding_comments: vec![(
                    Position {
                        start_offset: 0,
                        end_offset: 4,
                        line_number: 0,
                        end_line_number: 0,
                        column: 0,
                        end_column: 4,
                        path: PathBuf::from("__test.gdn").into(),
                        vfs_path: VfsPathBuf {
                            path: Rc::new(PathBuf::from("__test.gdn")),
                            id: VfsId(1)
                        }
                    },
                    "// 2\n"
                )],
            })
        );
    }

    #[test]
    fn test_lex_indented_comment_end_column() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        // A comment that does not start at column 0 should have an
        // end column relative to the start column, not the comment
        // length.
        let tokens = lex(&vfs_path, "  // 2\n1").0;
        assert_eq!(
            tokens.peek(),
            Some(Token {
                position: Position {
                    start_offset: 7,
                    end_offset: 8,
                    line_number: 1,
                    end_line_number: 1,
                    column: 0,
                    end_column: 1,
                    path: PathBuf::from("__test.gdn").into(),
                    vfs_path: VfsPathBuf {
                        path: Rc::new(PathBuf::from("__test.gdn")),
                        id: VfsId(1)
                    }
                },
                text: "1",
                preceding_comments: vec![(
                    Position {
                        start_offset: 2,
                        end_offset: 6,
                        line_number: 0,
                        end_line_number: 0,
                        column: 2,
                        end_column: 6,
                        path: PathBuf::from("__test.gdn").into(),
                        vfs_path: VfsPathBuf {
                            path: Rc::new(PathBuf::from("__test.gdn")),
                            id: VfsId(1)
                        }
                    },
                    "// 2\n"
                )],
            })
        );
    }

    #[test]
    fn test_lex_comment_not_touching() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        let tokens = lex(&vfs_path, "// 2\n\n1").0;
        assert_eq!(
            tokens.peek(),
            Some(Token {
                position: Position {
                    start_offset: 6,
                    end_offset: 7,
                    line_number: 2,
                    end_line_number: 2,
                    column: 0,
                    end_column: 1,
                    path: PathBuf::from("__test.gdn").into(),
                    vfs_path: VfsPathBuf {
                        path: Rc::new(PathBuf::from("__test.gdn")),
                        id: VfsId(1)
                    }
                },
                text: "1",
                preceding_comments: vec![(
                    Position {
                        start_offset: 0,
                        end_offset: 4,
                        line_number: 0,
                        end_line_number: 0,
                        column: 0,
                        end_column: 4,
                        path: PathBuf::from("__test.gdn").into(),
                        vfs_path: VfsPathBuf {
                            path: Rc::new(PathBuf::from("__test.gdn")),
                            id: VfsId(1)
                        }
                    },
                    "// 2\n"
                )],
            })
        );
    }

    #[test]
    fn test_lex_comment_leading_newline() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        assert!(lex(&vfs_path, "\n// 2").0.is_empty());
    }

    #[test]
    fn test_lex_standalone_comment() {
        let vfs_path = VfsPathBuf {
            path: Rc::new(PathBuf::from("__test.gdn")),
            id: VfsId(1),
        };

        assert!(lex(&vfs_path, "// foo").0.is_empty());
    }
}
