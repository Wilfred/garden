use std::path::Path;

use rustc_hash::{FxHashMap, FxHashSet};

use crate::parser::ast::{
    Block, Expression, Expression_, FunInfo, IdGenerator, MethodInfo, ParenthesizedArguments,
    ToplevelItem,
};
use crate::parser::lex::lex_between;
use crate::parser::parse_toplevel_items;
use crate::parser::vfs::Vfs;
use crate::parser::visitor::Visitor;

/// Format a Garden source file by fixing indentation, spacing, and type annotations.
///
/// This formatter fixes the indentation of top-level expressions in
/// blocks and function bodies, using 2 spaces per nesting level.
/// Single-line blocks are formatted to have exactly one space after
/// `{` and before `}`.
///
/// It also ensures there's always a space after `:` in type annotations,
/// e.g. `x:Int` becomes `x: Int`.
///
/// Function and method signatures longer than
/// `MAX_SIGNATURE_LINE_LEN` characters are wrapped onto multiple
/// lines, with one parameter per line.
const MAX_SIGNATURE_LINE_LEN: usize = 100;

pub(crate) fn format(src: &str, path: &Path) -> String {
    // Phase 0: Wrap long single-line function/method signatures onto
    // multiple lines before any other formatting. This requires
    // re-parsing afterwards because line numbers and offsets shift.
    let src_owned = wrap_long_signatures(src, path);
    let src_owned = split_struct_fields(&src_owned, path);
    let src_owned = split_loop_bodies(&src_owned, path);
    let src = src_owned.as_str();

    let mut id_gen = IdGenerator::default();
    let (_vfs, vfs_path) = Vfs::singleton(path.to_owned(), src.to_owned());

    let (items, _errors) = parse_toplevel_items(&vfs_path, src, &mut id_gen);

    // Phase 1 & 2: Collect expression edits via visitor
    let mut visitor = IndentationVisitor {
        current_depth: 0,
        line_edits: vec![],
        processed_lines: FxHashSet::default(),
        span_edits: vec![],
        src: src.to_owned(),
        toplevel_start_lines: vec![],
        toplevel_type_end_lines: vec![],
    };

    for item in &items {
        visitor.visit_toplevel_item(item);
    }

    // Phase 3: Collect comment edits
    collect_comment_edits(
        src,
        &vfs_path,
        &mut visitor.line_edits,
        &mut visitor.processed_lines,
    );

    // Phase 4: Apply span edits first (single-line block spacing)
    let src_after_spans = apply_span_edits(src, &mut visitor.span_edits);

    // Phase 5: Apply indentation edits
    let src_after_indent = apply_indentation_edits(&src_after_spans, &visitor.line_edits);

    // Phase 6: Normalize blank lines
    let src_after_blanks = normalize_blank_lines(
        &src_after_indent,
        &visitor.toplevel_start_lines,
        &visitor.toplevel_type_end_lines,
    );

    // Phase 7: Fix type annotation spacing
    let src_after_types = fix_type_annotation_spacing(&src_after_blanks, &vfs_path);

    // Phase 8: Normalize spacing around commas, `=>` arrows,
    // compound-assignment operators, and control-flow keywords.
    let mut result = normalize_token_spacing(&src_after_types, &vfs_path);

    // Phase 9: Ensure non-empty output ends with exactly one newline.
    while result.ends_with("\n\n") {
        result.pop();
    }
    if !result.is_empty() && !result.ends_with('\n') {
        result.push('\n');
    }

    result
}

/// Represents an indentation edit for a specific line.
#[derive(Debug)]
struct LineEdit {
    line_number: usize,
    new_indent: usize,
}

/// Represents a span replacement edit for fixing spacing within a line.
#[derive(Debug)]
struct SpanEdit {
    start_offset: usize,
    end_offset: usize,
    replacement: String,
}

/// Visitor that tracks nesting depth and collects indentation edits.
struct IndentationVisitor {
    current_depth: usize,
    line_edits: Vec<LineEdit>,
    processed_lines: FxHashSet<usize>,
    span_edits: Vec<SpanEdit>,
    src: String,
    /// Line numbers where toplevel definitions start (for blank line
    /// enforcement). Imports are excluded so that consecutive imports
    /// can stay grouped together without blank lines.
    toplevel_start_lines: Vec<usize>,
    toplevel_type_end_lines: Vec<usize>,
}

impl IndentationVisitor {
    /// Fix spacing inside a single-line block to ensure exactly one space
    /// after `{` and before `}`.
    fn fix_single_line_block_spacing(&mut self, block: &Block) {
        if block.exprs.is_empty() {
            return;
        }

        let open_end = block.open_brace.end_offset;
        let close_start = block.close_brace.start_offset;

        // Some blocks (e.g., braceless match arms) don't have actual braces,
        // so skip them.
        if open_end >= close_start {
            return;
        }

        // Find first non-whitespace position after `{`
        let after_open = &self.src[open_end..close_start];
        let leading_ws_len = after_open.len() - after_open.trim_start().len();

        // Find last non-whitespace position before `}`
        let trailing_ws_len = after_open.len() - after_open.trim_end().len();

        // Fix leading space (after `{`)
        if leading_ws_len != 1 || !after_open.starts_with(' ') {
            self.span_edits.push(SpanEdit {
                start_offset: open_end,
                end_offset: open_end + leading_ws_len,
                replacement: " ".to_owned(),
            });
        }

        // Fix trailing space (before `}`)
        if trailing_ws_len != 1 || !after_open.ends_with(' ') {
            self.span_edits.push(SpanEdit {
                start_offset: close_start - trailing_ws_len,
                end_offset: close_start,
                replacement: " ".to_owned(),
            });
        }
    }

    fn fix_space_before_block(&mut self, block: &Block) {
        let open_start = block.open_brace.start_offset;
        if open_start == 0 {
            return;
        }

        let before = &self.src[..open_start];
        let last_char = before.as_bytes()[before.len() - 1];
        if last_char != b' ' && last_char != b'\n' && last_char != b'\r' && last_char != b'\t' {
            self.span_edits.push(SpanEdit {
                start_offset: open_start,
                end_offset: open_start,
                replacement: " ".to_owned(),
            });
        }
    }

    fn fix_binary_operator_spacing(
        &mut self,
        lhs: &Expression,
        op: &crate::parser::ast::BinaryOperatorSymbol,
        rhs: &Expression,
    ) {
        let lhs_end = lhs.position.end_offset;
        let op_start = op.position.start_offset;
        let op_end = op.position.end_offset;
        let rhs_start = rhs.position.start_offset;

        if lhs_end > op_start || op_end > rhs_start {
            return;
        }

        let before_op = &self.src[lhs_end..op_start];
        if before_op != " " && !before_op.contains('\n') {
            self.span_edits.push(SpanEdit {
                start_offset: lhs_end,
                end_offset: op_start,
                replacement: " ".to_owned(),
            });
        }

        let after_op = &self.src[op_end..rhs_start];
        if after_op != " " && !after_op.contains('\n') {
            self.span_edits.push(SpanEdit {
                start_offset: op_end,
                end_offset: rhs_start,
                replacement: " ".to_owned(),
            });
        }
    }

    fn fix_equals_spacing(&mut self, left_end: usize, expr_start: usize) {
        if left_end >= expr_start {
            return;
        }

        let between = &self.src[left_end..expr_start];
        if let Some(eq_offset) = between.find('=') {
            let eq_abs = left_end + eq_offset;

            let before_eq = &self.src[left_end..eq_abs];
            if before_eq != " " {
                self.span_edits.push(SpanEdit {
                    start_offset: left_end,
                    end_offset: eq_abs,
                    replacement: " ".to_owned(),
                });
            }

            let after_eq = &self.src[eq_abs + 1..expr_start];
            if after_eq != " " && !after_eq.contains('\n') {
                self.span_edits.push(SpanEdit {
                    start_offset: eq_abs + 1,
                    end_offset: expr_start,
                    replacement: " ".to_owned(),
                });
            }
        }
    }

    fn fix_let_spacing(
        &mut self,
        dest: &crate::parser::ast::LetDestination,
        hint: Option<&crate::parser::ast::TypeHint>,
        expr: &Expression,
    ) {
        let dest_end = match dest {
            crate::parser::ast::LetDestination::Symbol(sym) => sym.position.end_offset,
            crate::parser::ast::LetDestination::Destructure(syms) => {
                if let Some(last) = syms.last() {
                    let after_last = last.position.end_offset;
                    match self.src[after_last..].find(')') {
                        Some(offset) => after_last + offset + 1,
                        None => return,
                    }
                } else {
                    return;
                }
            }
        };

        let after_dest = if let Some(h) = hint {
            h.position.end_offset
        } else {
            dest_end
        };

        self.fix_equals_spacing(after_dest, expr.position.start_offset);
    }

    fn fix_assign_spacing(&mut self, sym: &crate::parser::ast::Symbol, expr: &Expression) {
        self.fix_equals_spacing(sym.position.end_offset, expr.position.start_offset);
    }

    /// Visit each argument expression in a call, increasing depth only
    /// while visiting nested expressions that don't carry their own
    /// block. A function literal argument's body is a `Block`, and
    /// `visit_block` already increases depth for its contents, so
    /// incrementing here too would over-indent the lambda body by an
    /// extra level.
    fn visit_call_arguments(&mut self, arguments: &[crate::parser::ast::ExpressionWithComma]) {
        for arg in arguments {
            let bumps_own_depth = matches!(arg.expr.expr_, Expression_::FunLiteral(_));
            if !bumps_own_depth {
                self.current_depth += 1;
            }
            self.visit_expr(&arg.expr);
            if !bumps_own_depth {
                self.current_depth -= 1;
            }
        }
    }

    /// Fix indentation of function call arguments that span multiple lines.
    /// Arguments on lines after the opening parenthesis are indented one level
    /// deeper than the call expression itself.
    fn fix_function_argument_indentation(&mut self, paren_args: &ParenthesizedArguments) {
        // Only process multiline function calls
        if paren_args.open_paren.line_number == paren_args.close_paren.line_number {
            return;
        }

        // Target indentation for arguments is one level deeper than current depth
        let target_indent = (self.current_depth + 1) * 2;

        for arg in &paren_args.arguments {
            let line_num = arg.expr.position.line_number;

            // Skip arguments on the same line as the opening paren
            if line_num == paren_args.open_paren.line_number {
                continue;
            }

            // Avoid processing the same line twice
            if !self.processed_lines.contains(&line_num) {
                let current_indent = arg.expr.position.column;

                // Only adjust indentation if it's less than the target
                // (don't reduce indentation if already more indented)
                if current_indent < target_indent {
                    self.line_edits.push(LineEdit {
                        line_number: line_num,
                        new_indent: target_indent,
                    });
                }

                self.processed_lines.insert(line_num);
            }
        }

        // Also indent the closing paren at the base depth
        let close_line = paren_args.close_paren.line_number;
        if close_line != paren_args.open_paren.line_number
            && !self.processed_lines.contains(&close_line)
        {
            let current_indent = paren_args.close_paren.column;
            let target_close_indent = self.current_depth * 2;

            if current_indent < target_close_indent {
                self.line_edits.push(LineEdit {
                    line_number: close_line,
                    new_indent: target_close_indent,
                });
            }

            self.processed_lines.insert(close_line);
        }
    }
}

impl Visitor for IndentationVisitor {
    fn visit_toplevel_item(&mut self, item: &ToplevelItem) {
        // Track the starting line of toplevel definitions (not expressions) for blank line enforcement
        let start_line = match item {
            ToplevelItem::Fun(_, fun_info, _) => Some(fun_info.pos.line_number),
            ToplevelItem::Method(method_info, _) => Some(method_info.pos.line_number),
            ToplevelItem::Test(test_info) => Some(test_info.name_sym.position.line_number),
            ToplevelItem::Enum(enum_info) => Some(enum_info.name_sym.position.line_number),
            ToplevelItem::Struct(struct_info) => Some(struct_info.name_sym.position.line_number),
            // Imports don't require a blank line before them, so consecutive
            // imports stay grouped together.
            ToplevelItem::Import(_) => None,
            // Toplevel expressions and blocks don't require blank lines between them
            ToplevelItem::Expr(_) | ToplevelItem::Block(_) => None,
        };
        if let Some(line) = start_line {
            self.toplevel_start_lines.push(line);
        }

        if matches!(item, ToplevelItem::Struct(_) | ToplevelItem::Enum(_)) {
            self.toplevel_type_end_lines
                .push(item.position().end_line_number);
        }

        // Continue with default visitor behavior
        self.visit_toplevel_item_default(item);
    }

    fn visit_toplevel_expr(&mut self, toplevel_expr: &crate::parser::ast::ToplevelExpression) {
        let expr = &toplevel_expr.0;
        let line_num = expr.position.line_number;

        if !self.processed_lines.contains(&line_num) {
            let current_indent = expr.position.column;

            if current_indent != 0 {
                self.line_edits.push(LineEdit {
                    line_number: line_num,
                    new_indent: 0,
                });
            }

            self.processed_lines.insert(line_num);
        }

        // Continue visiting nested expressions (e.g., if blocks)
        self.visit_expr(expr);
    }

    fn visit_block(&mut self, block: &Block) {
        self.fix_space_before_block(block);

        // Handle single-line blocks: enforce exactly one space inside
        if block.open_brace.line_number == block.close_brace.line_number {
            self.fix_single_line_block_spacing(block);
            // Still recurse into nested expressions within the block
            for expr in &block.exprs {
                self.visit_expr(expr);
            }
            return;
        }

        self.current_depth += 1;

        for expr in &block.exprs {
            let line_num = expr.position.line_number;

            // Avoid processing the same line twice
            if !self.processed_lines.contains(&line_num) {
                let target_indent = self.current_depth * 2;
                let current_indent = expr.position.column;

                if current_indent != target_indent {
                    self.line_edits.push(LineEdit {
                        line_number: line_num,
                        new_indent: target_indent,
                    });
                }

                self.processed_lines.insert(line_num);
            }

            self.visit_expr(expr);
        }

        self.current_depth -= 1;

        // Format the closing brace at the same level as the block
        let close_line = block.close_brace.line_number;
        if !self.processed_lines.contains(&close_line) {
            let target_indent = self.current_depth * 2;
            let current_indent = block.close_brace.column;

            if current_indent != target_indent {
                self.line_edits.push(LineEdit {
                    line_number: close_line,
                    new_indent: target_indent,
                });
            }

            self.processed_lines.insert(close_line);
        }
    }

    fn visit_expr(&mut self, expr: &Expression) {
        // Handle match expressions specially to access the full expression position
        if let Expression_::Match(scrutinee, cases) = &expr.expr_ {
            let match_end_line = expr.position.end_line_number;

            // Visit the scrutinee expression first
            self.visit_expr(scrutinee);

            self.current_depth += 1;

            // Track the last case's end line
            let mut last_case_end_line = 0;

            // Process each match arm
            for (pattern, case_block) in cases {
                // Format the pattern line (e.g., "Some(v) => " or "None =>")
                let pattern_line = pattern.variant_sym.position.line_number;
                if !self.processed_lines.contains(&pattern_line) {
                    let target_indent = self.current_depth * 2;
                    let current_indent = pattern.variant_sym.position.column;

                    if current_indent != target_indent {
                        self.line_edits.push(LineEdit {
                            line_number: pattern_line,
                            new_indent: target_indent,
                        });
                    }

                    self.processed_lines.insert(pattern_line);
                }

                // Visit the block for this match arm
                self.visit_block(case_block);

                // Track the last case's end position
                last_case_end_line = case_block.close_brace.line_number;
            }

            self.current_depth -= 1;

            // Format the closing brace of the match expression
            // The closing brace is on a different line from the last case
            if last_case_end_line < match_end_line
                && !self.processed_lines.contains(&match_end_line)
            {
                let target_indent = self.current_depth * 2;
                self.line_edits.push(LineEdit {
                    line_number: match_end_line,
                    new_indent: target_indent,
                });
                self.processed_lines.insert(match_end_line);
            }
        } else {
            // For all other expressions, use the default visitor behavior
            self.visit_expr_(&expr.expr_);
        }
    }

    fn visit_expr_(&mut self, expr_: &Expression_) {
        // Handle function calls specially to format multiline argument lists
        if let Expression_::FunctionCall(recv, paren_args) = expr_ {
            self.visit_expr(recv);
            self.fix_function_argument_indentation(paren_args);

            self.visit_call_arguments(&paren_args.arguments);
        } else if let Expression_::MethodCall(recv, meth_name, paren_args) = expr_ {
            self.visit_symbol(meth_name);
            self.visit_expr(recv);
            self.fix_function_argument_indentation(paren_args);

            self.visit_call_arguments(&paren_args.arguments);
        } else {
            // For all other expression types, delegate to the visitor's default behavior
            // which handles recursion into nested expressions
            match expr_ {
                Expression_::Match(scrutinee, cases) => {
                    self.visit_expr_match(scrutinee, cases);
                }
                Expression_::If(cond, then_body, else_body) => {
                    self.visit_expr_if(cond, then_body, else_body.as_ref());
                }
                Expression_::While(cond, body) => {
                    self.visit_expr_while(cond, body);
                }
                Expression_::ForIn(sym, expr, body) => {
                    self.visit_expr_for_in(sym, expr, body);
                }
                Expression_::Try(try_body, catch_sym, catch_body) => {
                    self.visit_expr_try(try_body, catch_sym, catch_body);
                }
                Expression_::Break => {}
                Expression_::Continue => {}
                Expression_::Assign(sym, expr) => {
                    self.fix_assign_spacing(sym, expr);
                    self.visit_expr_assign(sym, expr);
                }
                Expression_::AssignUpdate(sym, _, expr) => {
                    self.visit_expr_assign_update(sym, expr);
                }
                Expression_::Let(dest, hint, expr) => {
                    self.fix_let_spacing(dest, hint.as_ref(), expr);
                    self.visit_expr_let(dest, hint.as_ref(), expr);
                }
                Expression_::Return(expr) => {
                    if let Some(expr) = expr {
                        self.visit_expr(expr);
                    }
                }
                Expression_::ListLiteral(exprs) => {
                    for expr in exprs {
                        self.visit_expr(&expr.expr);
                    }
                }
                Expression_::DictLiteral(pairs) => {
                    for pair in pairs {
                        self.visit_expr(&pair.key);
                        self.visit_expr(&pair.value);
                    }
                }
                Expression_::TupleLiteral(exprs) => {
                    for expr in exprs {
                        self.visit_expr(expr);
                    }
                }
                Expression_::StructLiteral(name_sym, field_exprs) => {
                    self.visit_expr_struct_literal(name_sym, field_exprs);
                }
                Expression_::BinaryOperator(lhs, op, rhs) => {
                    self.fix_binary_operator_spacing(lhs, op, rhs);
                    self.visit_expr(lhs);
                    self.visit_expr(rhs);
                }
                Expression_::Variable(var) => {
                    self.visit_expr_variable(var);
                }
                Expression_::FunctionCall(_, _) | Expression_::MethodCall(_, _, _) => {
                    // Already handled above
                    unreachable!()
                }
                Expression_::FunLiteral(fun_info) => {
                    self.visit_expr_fun_literal(fun_info);
                }
                Expression_::IntLiteral(_) => {}
                Expression_::FloatLiteral(_) => {}
                Expression_::StringLiteral(_) => {}
                Expression_::DotAccess(recv, field_sym) => {
                    self.visit_symbol(field_sym);
                    self.visit_expr(recv);
                }
                Expression_::NamespaceAccess(recv, sym) => {
                    self.visit_symbol(sym);
                    self.visit_expr(recv);
                }
                Expression_::Assert(expr) | Expression_::Negate(expr) => {
                    self.visit_expr(expr);
                }
                Expression_::Parentheses(paren) => {
                    self.visit_expr(&paren.expr);
                }
                Expression_::Invalid => {}
            }
        }
    }
}

/// Collect indentation edits for comments in the source.
///
/// Comments are not part of the AST, so we need to process them
/// separately from the token stream. Comments are aligned with the
/// indentation of the token they precede.
fn collect_comment_edits(
    src: &str,
    vfs_path: &crate::parser::vfs::VfsPathBuf,
    line_edits: &mut Vec<LineEdit>,
    processed_lines: &mut FxHashSet<usize>,
) {
    let (mut token_stream, _) = lex_between(vfs_path, src, 0, src.len());

    // Build a map of corrected indents for expressions
    let mut corrected_indents: FxHashMap<usize, usize> = FxHashMap::default();
    for edit in line_edits.iter() {
        corrected_indents.insert(edit.line_number, edit.new_indent);
    }

    // Process comments before each token by iterating through the stream
    while let Some(token) = token_stream.pop() {
        for (comment_pos, _comment_text) in &token.preceding_comments {
            let line_num = comment_pos.line_number;

            if !processed_lines.contains(&line_num) {
                // Use the corrected indent of the following token, or its original column
                let mut target_indent = corrected_indents
                    .get(&token.position.line_number)
                    .copied()
                    .unwrap_or(token.position.column);

                // Comments before a closing brace should be indented at the
                // block's inner level, not at the brace's level.
                if token.text == "}" {
                    target_indent += 2;
                }

                let current_indent = comment_pos.column;

                if current_indent != target_indent {
                    line_edits.push(LineEdit {
                        line_number: line_num,
                        new_indent: target_indent,
                    });
                }

                processed_lines.insert(line_num);
            }
        }
    }

    // Process trailing comments (at end of file)
    // Trailing comments should be at depth 0
    for (comment_pos, _) in &token_stream.trailing_comments {
        let line_num = comment_pos.line_number;

        if !processed_lines.contains(&line_num) {
            let current_indent = comment_pos.column;

            if current_indent != 0 {
                line_edits.push(LineEdit {
                    line_number: line_num,
                    new_indent: 0,
                });
            }

            processed_lines.insert(line_num);
        }
    }
}

/// Apply indentation edits to the source while preserving blank lines.
fn apply_indentation_edits(src: &str, line_edits: &[LineEdit]) -> String {
    let lines: Vec<&str> = src.lines().collect();
    let mut result = String::with_capacity(src.len());

    // Create a map for O(1) lookup
    let mut edits_map: FxHashMap<usize, &LineEdit> = FxHashMap::default();
    for edit in line_edits {
        edits_map.insert(edit.line_number, edit);
    }

    for (line_num, line) in lines.iter().enumerate() {
        if let Some(edit) = edits_map.get(&line_num) {
            // Strip existing indentation and add correct amount
            let trimmed = line.trim_start();

            // Empty line stays empty (preserves blank lines)
            if trimmed.is_empty() {
                result.push('\n');
                continue;
            }

            let new_indent = " ".repeat(edit.new_indent);
            result.push_str(&new_indent);
            result.push_str(trimmed);
        } else {
            // Keep line unchanged
            result.push_str(line);
        }

        // Add newline (except for last line if original didn't have one)
        if line_num < lines.len() - 1 {
            result.push('\n');
        }
    }

    // Preserve final newline if original had one
    if src.ends_with('\n') && !result.ends_with('\n') {
        result.push('\n');
    }

    result
}

/// Apply span edits to the source string.
///
/// Span edits are applied in reverse order of start_offset to avoid
/// invalidating later offsets when earlier edits change the string length.
fn apply_span_edits(src: &str, span_edits: &mut [SpanEdit]) -> String {
    if span_edits.is_empty() {
        return src.to_owned();
    }

    // Sort by start_offset in descending order so we can apply from end to start
    span_edits.sort_by_key(|b| std::cmp::Reverse(b.start_offset));

    let mut result = src.to_owned();
    for edit in span_edits.iter() {
        result.replace_range(edit.start_offset..edit.end_offset, &edit.replacement);
    }

    result
}

/// Normalize blank lines in the formatted source.
///
/// - Before non-import toplevel definitions: exactly one blank line
/// - After toplevel types: one blank line before subsequent content
/// - Inside blocks: at most one blank line between lines
fn normalize_blank_lines(
    src: &str,
    toplevel_start_lines: &[usize],
    toplevel_type_end_lines: &[usize],
) -> String {
    let lines: Vec<&str> = src.lines().collect();
    if lines.is_empty() {
        return src.to_owned();
    }

    let toplevel_lines: FxHashSet<usize> = toplevel_start_lines.iter().copied().collect();
    let type_end_lines: FxHashSet<usize> = toplevel_type_end_lines.iter().copied().collect();
    let mut result = String::with_capacity(src.len());

    let mut i = 0;
    while i < lines.len() {
        let line = lines[i];

        // If this line is blank
        if line.trim().is_empty() {
            // Count consecutive blank lines
            while i < lines.len() && lines[i].trim().is_empty() {
                i += 1;
            }

            // If there's a next line, emit at most one blank line
            if i < lines.len() {
                result.push('\n');
            }
            // If we're at the end, don't add trailing blank lines
            continue;
        }

        // This line is not blank - add it
        result.push_str(line);
        result.push('\n');
        i += 1;

        // Separate types from following content and definitions from preceding
        // content. Keep comments attached to the definition they precede.
        if i < lines.len()
            && !lines[i].trim().is_empty()
            && (type_end_lines.contains(&(i - 1))
                || (toplevel_lines.contains(&i) && !line.trim_start().starts_with("//")))
        {
            result.push('\n');
        }
    }

    // Preserve final newline if original had one, but remove if we already have it
    if src.ends_with('\n') && !result.ends_with('\n') {
        result.push('\n');
    }

    result
}

/// Fix spacing after type annotation colons.
///
/// Ensures there's always a space after `:` in type annotations like
/// `x: Int`, `fun foo(a: String): Bool`, etc.
///
/// This function works by:
/// 1. Tokenizing the source
/// 2. Finding `:` tokens that are not part of `::`
/// 3. Checking if they're followed by a type (uppercase letter)
/// 4. Adding a space after the `:` if there isn't one already
fn fix_type_annotation_spacing(src: &str, vfs_path: &crate::parser::vfs::VfsPathBuf) -> String {
    let (token_stream, _) = lex_between(vfs_path, src, 0, src.len());

    // Build a list of character positions where we need to insert spaces
    let mut insert_positions: Vec<usize> = vec![];

    // Convert source to a Vec<char> to handle multi-byte characters correctly
    let chars: Vec<char> = src.chars().collect();

    // Iterate through tokens to find type annotation colons
    let tokens: Vec<_> = {
        let mut ts = token_stream;
        let mut result = vec![];
        while let Some(token) = ts.pop() {
            result.push(token);
        }
        result
    };

    for i in 0..tokens.len() {
        let token = &tokens[i];

        // Check if this is a colon
        if token.text != ":" {
            continue;
        }

        // Skip if this is part of :: (namespace separator)
        if i + 1 < tokens.len() && tokens[i + 1].text == ":" {
            continue;
        }
        if i > 0 && tokens[i - 1].text == ":" {
            continue;
        }

        // Check if the next token looks like a type name
        // Type names start with uppercase letters or are known types
        if i + 1 < tokens.len() {
            let next_token = &tokens[i + 1];
            if is_likely_type_name(next_token.text) {
                // Use the end_offset from the token position (right after the colon)
                let byte_offset_after_colon = token.position.end_offset;

                // Check if there's already a space after the colon
                let char_after_offset = get_char_offset(&chars, byte_offset_after_colon);
                if char_after_offset < chars.len() {
                    let char_after = chars[char_after_offset];
                    if char_after != ' ' && !char_after.is_whitespace() {
                        // Need to insert a space after this colon
                        insert_positions.push(byte_offset_after_colon);
                    }
                }
            }
        }
    }

    // Sort positions in reverse order so we can insert from the end
    insert_positions.sort_unstable();
    insert_positions.reverse();
    insert_positions.dedup();

    // Apply insertions
    let mut result = src.to_owned();
    for pos in insert_positions {
        result.insert(pos, ' ');
    }

    result
}

/// Control-flow keywords that should be separated from a following `(`
/// by a single space, e.g. `if(x)` becomes `if (x)`. Function-call-style
/// constructs such as `assert(...)` are deliberately excluded.
const SPACED_BEFORE_PAREN: &[&str] = &["if", "while", "for", "match", "return"];

/// Normalize whitespace around commas, parentheses, `=>` arrows,
/// compound-assignment operators (`+=`, `-=`), and control-flow keywords.
///
/// This works on the gaps between adjacent tokens produced by the lexer,
/// so it never touches whitespace inside string literals. Gaps that span
/// a newline or contain a comment are left untouched, which preserves
/// intentional line breaks (such as wrapped argument lists with trailing
/// commas) and comment placement.
///
/// The rules are:
/// - No space before a comma (`a ,b` -> `a,b`).
/// - Exactly one space after a comma, unless the comma is immediately
///   followed by a closing delimiter (a trailing comma).
/// - Exactly one space on each side of a `=>` arrow.
/// - Exactly one space on each side of a `+=` or `-=` operator.
/// - A single space between a control-flow keyword and a following `(`.
/// - No space after `(` or before `)`.
fn normalize_token_spacing(src: &str, vfs_path: &crate::parser::vfs::VfsPathBuf) -> String {
    let (mut token_stream, _) = lex_between(vfs_path, src, 0, src.len());

    let mut tokens = vec![];
    while let Some(token) = token_stream.pop() {
        tokens.push(token);
    }

    let mut edits: Vec<SpanEdit> = vec![];

    for pair in tokens.windows(2) {
        let prev = &pair[0];
        let next = &pair[1];

        let gap_start = prev.position.end_offset;
        let gap_end = next.position.start_offset;
        if gap_start > gap_end {
            continue;
        }
        let gap = &src[gap_start..gap_end];

        // Preserve comments and intentional line breaks. A `/` in an
        // inter-token gap can only be the start of a comment, since
        // division operators are tokens in their own right.
        if gap.contains('/') || gap.contains('\n') {
            continue;
        }

        let desired: Option<&str> = if next.text == "," {
            // No space before a comma.
            Some("")
        } else if prev.text == "," {
            // One space after a comma, but not before a closing delimiter.
            if matches!(next.text, ")" | "]" | "}") {
                Some("")
            } else {
                Some(" ")
            }
        } else if prev.text == "(" || next.text == ")" {
            Some("")
        } else if prev.text == "=>"
            || next.text == "=>"
            || matches!(prev.text, "+=" | "-=")
            || matches!(next.text, "+=" | "-=")
            || (SPACED_BEFORE_PAREN.contains(&prev.text) && next.text == "(")
        {
            Some(" ")
        } else {
            None
        };

        if let Some(desired) = desired {
            if gap != desired {
                edits.push(SpanEdit {
                    start_offset: gap_start,
                    end_offset: gap_end,
                    replacement: desired.to_owned(),
                });
            }
        }
    }

    apply_span_edits(src, &mut edits)
}

/// Put struct declaration fields and closing braces on separate lines.
fn split_struct_fields(src: &str, path: &Path) -> String {
    let mut id_gen = IdGenerator::default();
    let (_vfs, vfs_path) = Vfs::singleton(path.to_owned(), src.to_owned());
    let (items, _errors) = parse_toplevel_items(&vfs_path, src, &mut id_gen);
    let mut edits = vec![];

    for item in &items {
        let ToplevelItem::Struct(info) = item else {
            continue;
        };
        if info.fields.is_empty() {
            continue;
        }

        let (mut tokens, _) =
            lex_between(&vfs_path, src, info.pos.start_offset, info.pos.end_offset);
        while let Some(token) = tokens.pop() {
            let is_field = info
                .fields
                .iter()
                .any(|field| field.sym.position.start_offset == token.position.start_offset);
            let is_close = token.text == "}" && token.position.end_offset == info.pos.end_offset;
            if !is_field && !is_close {
                continue;
            }

            for (comment_pos, _) in &token.preceding_comments {
                put_on_separate_line(src, comment_pos.start_offset, 2, &mut edits);
            }
            put_on_separate_line(
                src,
                token.position.start_offset,
                if is_close { 0 } else { 2 },
                &mut edits,
            );
        }
    }

    apply_span_edits(src, &mut edits)
}

/// Put the contents and closing brace of single-line `while` and
/// `for` loop bodies on separate lines, for loops at the start of a
/// line.
fn split_loop_bodies(src: &str, path: &Path) -> String {
    let mut id_gen = IdGenerator::default();
    let (_vfs, vfs_path) = Vfs::singleton(path.to_owned(), src.to_owned());
    let (items, _errors) = parse_toplevel_items(&vfs_path, src, &mut id_gen);

    let mut visitor = LoopBodyVisitor { src, edits: vec![] };
    for item in &items {
        visitor.visit_toplevel_item(item);
    }

    apply_span_edits(src, &mut visitor.edits)
}

struct LoopBodyVisitor<'a> {
    src: &'a str,
    edits: Vec<SpanEdit>,
}

impl LoopBodyVisitor<'_> {
    fn split_body(&mut self, body: &Block) {
        let Some(first) = body.exprs.first() else {
            return;
        };
        if body.open_brace.line_number != body.close_brace.line_number {
            return;
        }

        // Indentation is corrected by later formatting phases.
        put_on_separate_line(self.src, first.position.start_offset, 0, &mut self.edits);
        put_on_separate_line(self.src, body.close_brace.start_offset, 0, &mut self.edits);
    }
}

impl Visitor for LoopBodyVisitor<'_> {
    fn visit_expr(&mut self, expr: &Expression) {
        if let Expression_::While(_, body) | Expression_::ForIn(_, _, body) = &expr.expr_ {
            // Only split loops that start their own line, as nested
            // loops (e.g. call arguments) don't indent well when split.
            let line_start = self.src[..expr.position.start_offset]
                .rfind('\n')
                .map_or(0, |i| i + 1);
            if self.src[line_start..expr.position.start_offset]
                .trim()
                .is_empty()
            {
                self.split_body(body);
            }
        }
        self.visit_expr_(&expr.expr_);
    }
}

fn put_on_separate_line(src: &str, offset: usize, indent: usize, edits: &mut Vec<SpanEdit>) {
    let before = &src[..offset];
    let whitespace_start = before.trim_end().len();
    // Preserve existing line breaks, replacing only the indentation after the last one.
    let start = before[whitespace_start..]
        .rfind('\n')
        .map_or(whitespace_start, |i| whitespace_start + i);
    let replacement = format!("\n{}", " ".repeat(indent));
    if src[start..offset] != replacement {
        edits.push(SpanEdit {
            start_offset: start,
            end_offset: offset,
            replacement,
        });
    }
}

/// Wrap function and method signatures that fit on a single line
/// but exceed `MAX_SIGNATURE_LINE_LEN` characters onto multiple lines,
/// with one parameter per line and the closing `)` on its own line.
fn wrap_long_signatures(src: &str, path: &Path) -> String {
    let mut id_gen = IdGenerator::default();
    let (_vfs, vfs_path) = Vfs::singleton(path.to_owned(), src.to_owned());
    let (items, _errors) = parse_toplevel_items(&vfs_path, src, &mut id_gen);

    let mut signatures: Vec<SignatureInfo> = vec![];
    collect_signatures(&items, &mut signatures);

    let lines: Vec<&str> = src.lines().collect();
    let mut edits: Vec<(usize, usize, String)> = vec![];

    for sig in &signatures {
        // Only wrap signatures that are currently on a single line.
        if sig.open_paren.line_number != sig.close_paren.line_number {
            continue;
        }

        let line_idx = sig.open_paren.line_number;
        let Some(line) = lines.get(line_idx) else {
            continue;
        };

        if line.chars().count() <= MAX_SIGNATURE_LINE_LEN {
            continue;
        }

        // Skip signatures with no parameters: there's nothing useful
        // to wrap.
        if sig.params.is_empty() {
            continue;
        }

        let leading_ws_len = line.len() - line.trim_start().len();
        let outer_indent = " ".repeat(leading_ws_len);
        let inner_indent = " ".repeat(leading_ws_len + 2);

        let mut replacement = String::from("(\n");
        for param in &sig.params {
            replacement.push_str(&inner_indent);
            replacement.push_str(param);
            replacement.push_str(",\n");
        }
        replacement.push_str(&outer_indent);
        replacement.push(')');

        edits.push((
            sig.open_paren.start_offset,
            sig.close_paren.end_offset,
            replacement,
        ));
    }

    if edits.is_empty() {
        return src.to_owned();
    }

    edits.sort_by_key(|e| std::cmp::Reverse(e.0));
    let mut result = src.to_owned();
    for (start, end, replacement) in edits {
        result.replace_range(start..end, &replacement);
    }
    result
}

/// A function or method signature's parenthesised parameter list,
/// extracted from the AST so we can reconstruct it on multiple lines.
struct SignatureInfo<'a> {
    open_paren: &'a crate::parser::position::Position,
    close_paren: &'a crate::parser::position::Position,
    /// Each parameter rendered as it should appear in the wrapped
    /// signature (e.g. `"foo: Int"`).
    params: Vec<String>,
}

fn collect_signatures<'a>(items: &'a [ToplevelItem], out: &mut Vec<SignatureInfo<'a>>) {
    for item in items {
        match item {
            ToplevelItem::Fun(_, fun_info, _) => {
                out.push(signature_from_fun(fun_info, None));
            }
            ToplevelItem::Method(method_info, _) => {
                if let Some(fi) = method_info.fun_info() {
                    // Methods strip the receiver from `params.params`
                    // during parsing, so we need to put it back when
                    // rebuilding the signature.
                    out.push(signature_from_fun(fi, Some(method_info)));
                }
            }
            _ => {}
        }
    }
}

fn signature_from_fun<'a>(
    fun_info: &'a FunInfo,
    method_info: Option<&'a MethodInfo>,
) -> SignatureInfo<'a> {
    let mut params: Vec<String> = vec![];

    if let Some(mi) = method_info {
        let mut s = mi.receiver_sym.name.text.to_string();
        if !mi.receiver_hint.sym.is_placeholder() {
            s.push_str(": ");
            s.push_str(&mi.receiver_hint.as_src());
        }
        params.push(s);
    }

    for param in &fun_info.params.params {
        let mut s = param.symbol.name.text.to_string();
        if let Some(hint) = &param.hint {
            s.push_str(": ");
            s.push_str(&hint.as_src());
        }
        params.push(s);
    }

    SignatureInfo {
        open_paren: &fun_info.params.open_paren,
        close_paren: &fun_info.params.close_paren,
        params,
    }
}

/// Check if a token text looks like a type name.
/// Type names typically start with an uppercase letter or are tuple types (starting with '(').
fn is_likely_type_name(text: &str) -> bool {
    if text.is_empty() {
        return false;
    }

    // Type names start with uppercase or '(' for tuple types
    let first_char = text.chars().next().unwrap();
    first_char.is_uppercase() || first_char == '('
}

/// Get the character offset (index in Vec<char>) from a byte offset.
fn get_char_offset(chars: &[char], byte_offset: usize) -> usize {
    let mut current_byte = 0;

    for (i, &ch) in chars.iter().enumerate() {
        if current_byte == byte_offset {
            return i;
        }
        current_byte += ch.len_utf8();
    }

    chars.len()
}
