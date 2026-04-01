#!/usr/bin/env python3
"""Build a LispKit-facing SCMUtils working copy from the vendored upstream tree."""

from __future__ import annotations

import argparse
import os
import re
import shutil
from dataclasses import dataclass
from pathlib import Path


BUNDLE_ROOT = Path(__file__).resolve().parent.parent
UPSTREAM_ROOT = BUNDLE_ROOT / "Upstream" / "scmutils-20230902"
LISPKIT_ROOT = BUNDLE_ROOT / "LispKit" / "scmutils-20230902"
OVERLAY_ROOT = BUNDLE_ROOT / "Overlays" / "LispKit" / "scmutils-20230902"

SKIP_DIRS = {".git", ".hg", ".svn", "__pycache__", "scmutils-20230902"}
SKIP_FILES = {".DS_Store", "mechanics.com"}
SKIP_SUFFIXES = {".bci"}

DECLARE_LINE = re.compile(r"^(\s*)\(declare\b.*\)\s*$")
SIMPLE_SIGNATURE = re.compile(r"^(\s*)\((define|lambda)\s+\(")
BARE_DEFINE = re.compile(r"^(\s*)\(define\s+([^\s()]+)\s*\)\s*$")
FIXED_REPLACEMENTS = {
    '"\\Omega"': '"Ω"',
    '"\\mu"': '"μ"',
    '"$^\\\\circ$"': '"°"',
    "(let ((table) (memo-hits) (memo-misses))":
        "(let ((table #f) (memo-hits #f) (memo-misses #f))",
    "(let* ((memory) (lookup) (not-found?) (store!)\n         (hits) (misses)":
        "(let* ((memory #f) (lookup #f) (not-found? #f) (store! #f)\n         (hits #f) (misses #f)",
    "(let ((auxiliary-variable-table) (reverse-table) (uorder) (priority))":
        "(let ((auxiliary-variable-table #f) (reverse-table #f) (uorder #f) (priority #f))",
    """(define (stirling-first-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (define lp
    (linear-memoize
     (lambda (n k)
       (cond ((int:= n 0)
\t      (if (int:= k 0) 1 0))
\t     (else
\t      (let ((np (int:- n 1)))
\t\t(int:+ (lp np (int:- k 1))
\t\t       (int:* np
\t\t\t      (lp np k)))))))
     0))
  (lp n k))""":
        """(define (stirling-first-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
\t       (cond ((int:= n 0)
\t\t      (if (int:= k 0) 1 0))
\t\t     (else
\t\t      (let ((np (int:- n 1)))
\t\t\t(int:+ (lp np (int:- k 1))
\t\t\t       (int:* np
\t\t\t\t      (lp np k)))))))
             0)))
    (lp n k)))""",
    """(define (stirling-second-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (define lp
    (linear-memoize
     (lambda (n k)
       (cond ((int:= k 1) 1)
\t     ((int:= n k) 1)
\t     (else
\t      (let ((np (int:- n 1)))
\t\t(int:+ (* k (lp np k))
\t\t       (lp np (int:- k 1)))))))
     0))
  (lp n k))""":
        """(define (stirling-second-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
\t       (cond ((int:= k 1) 1)
\t\t     ((int:= n k) 1)
\t\t     (else
\t\t      (let ((np (int:- n 1)))
\t\t\t(int:+ (* k (lp np k))
\t\t\t       (lp np (int:- k 1)))))))
             0)))
    (lp n k)))""",
    """  system-name)""":
        """  (environment-lookup scmutils-base-environment system-name))""",
    """(load "SI-units"   generic-environment)""":
        """(load "SI-units"   scmutils-base-environment)""",
}
FIXED_REPLACEMENT_PATTERNS = [
    (
        re.compile(r"\(lambda\s+\(x\s+#!optional\s+y\)\s+"),
        "(opt*-lambda (x (y scmutils:default-object)) ",
    ),
    (
        re.compile(
            r"\(define \(vector->column-matrix v\)\s+"
            r"\(assert \(vector\? v\)\)\s+"
            r"\(define \(vector->column-array v\)\s+"
            r"\(make-initialized-vector \(vector-length v\)\s+"
            r"\(lambda \(i\)\s+"
            r"\(vector \(vector-ref v i\)\)\)\)\)\s+"
            r"\(tag-matrix \(vector-length v\) 1 \(vector->column-array v\)\)\)",
            re.DOTALL,
        ),
        """(define (vector->column-matrix v)
  (assert (vector? v))
  (tag-matrix
   (vector-length v)
   1
   (make-initialized-vector (vector-length v)
                            (lambda (i)
                              (vector (vector-ref v i))))))""",
    ),
    (
        re.compile(r"\(let\s+\(\(ran\?\s+#f\)\s+\(value\)\)"),
        "(let ((ran? #f) (value #f))",
    ),
    (
        re.compile(
            r"(?m)^(\s*)\(define\s+([^\s()]+)\s*$\n^\1\s+\(access\s+\2\b.*\)\s*$"
        ),
        lambda match: (
            f"{match.group(1)};; [scmutils-lispkit] stripped MIT self-access alias for "
            f"{match.group(2)}"
        ),
    ),
    (
        re.compile(
            r"\(define \(stirling-first-kind n k\)\s+"
            r"\(assert \(and \(int:<= 1 k\) \(int:<= k n\)\)\)\s+"
            r"\(define lp\s+"
            r"\(linear-memoize\s+"
            r"\(lambda \(n k\)\s+"
            r"\(cond \(\(int:= n 0\).*?"
            r"\)\)\s+"
            r"\(lp n k\)\)",
            re.DOTALL,
        ),
        """(define (stirling-first-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
               (cond ((int:= n 0)
                      (if (int:= k 0) 1 0))
                     (else
                      (let ((np (int:- n 1)))
                        (int:+ (lp np (int:- k 1))
                               (int:* np
                                      (lp np k)))))))
             0)))
    (lp n k)))""",
    ),
    (
        re.compile(
            r"\(define \(stirling-second-kind n k\)\s+"
            r"\(assert \(and \(int:<= 1 k\) \(int:<= k n\)\)\)\s+"
            r"\(define lp\s+"
            r"\(linear-memoize\s+"
            r"\(lambda \(n k\)\s+"
            r"\(cond \(\(int:= k 1\) 1\).*?"
            r"\)\)\s+"
            r"\(lp n k\)\)",
            re.DOTALL,
        ),
        """(define (stirling-second-kind n k)
  (assert (and (int:<= 1 k) (int:<= k n)))
  (letrec ((lp
            (linear-memoize
             (lambda (n k)
               (cond ((int:= k 1) 1)
                     ((int:= n k) 1)
                     (else
                      (let ((np (int:- n 1)))
                        (int:+ (* k (lp np k))
                               (lp np (int:- k 1)))))))
             0)))
    (lp n k)))""",
    ),
]


@dataclass
class RewriteStats:
    stripped_block_comments: int = 0
    stripped_declares: int = 0
    initialized_bare_defines: int = 0
    rewritten_defines: int = 0
    rewritten_rest_defines: int = 0
    rewritten_formal_syntax: int = 0
    escaped_digit_symbols: int = 0
    rewritten_uninitialized_bindings: int = 0
    skipped_optionals: int = 0
    skipped_rest: int = 0


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--upstream-root",
        default=str(UPSTREAM_ROOT),
        help=f"Upstream SCMUtils snapshot (default: {UPSTREAM_ROOT})",
    )
    parser.add_argument(
        "--output-root",
        default=str(LISPKIT_ROOT),
        help=f"LispKit working copy output (default: {LISPKIT_ROOT})",
    )
    return parser.parse_args()


def should_skip_dir(name: str) -> bool:
    return name in SKIP_DIRS


def should_skip_file(name: str) -> bool:
    return name in SKIP_FILES or any(name.endswith(suffix) for suffix in SKIP_SUFFIXES)


def iter_source_files(root: Path):
    for current_root, dirs, files in os.walk(root):
        dirs[:] = [name for name in dirs if not should_skip_dir(name)]
        for name in files:
            if should_skip_file(name):
                continue
            yield Path(current_root) / name


def split_formals(formals: str) -> list[str] | None:
    if not formals or formals.startswith("("):
        return None
    return formals.split()


def rewrite_define_signature(line: str, stats: RewriteStats) -> str:
    if "#!optional" not in line and "#!rest" not in line:
        return line
    match = SIMPLE_SIGNATURE.match(line)
    if not match:
        return line
    indent, keyword = match.groups()
    if keyword != "define":
        if "#!optional" in line:
            stats.skipped_optionals += 1
        if "#!rest" in line:
            stats.skipped_rest += 1
        return line

    start = line.find("(", match.end() - 1)
    if start < 0:
        return line
    depth = 0
    end = None
    for idx in range(start, len(line)):
        char = line[idx]
        if char == "(":
            depth += 1
        elif char == ")":
            depth -= 1
            if depth == 0:
                end = idx
                break
    if end is None:
        return line

    suffix = line[end + 1 :]
    if suffix.strip():
        if "#!optional" in line:
            stats.skipped_optionals += 1
        if "#!rest" in line:
            stats.skipped_rest += 1
        return line

    formals = line[start + 1 : end]
    tokens = split_formals(formals)
    if not tokens or "#!key" in tokens or "#!aux" in tokens:
        if "#!optional" in line:
            stats.skipped_optionals += 1
        if "#!rest" in line:
            stats.skipped_rest += 1
        return line

    name = tokens[0]
    args = tokens[1:]
    required: list[str] = []
    optional: list[str] = []
    rest: str | None = None
    mode = "required"
    i = 0
    while i < len(args):
        token = args[i]
        if token == "#!optional":
            mode = "optional"
            i += 1
            continue
        if token == "#!rest":
            if i + 1 >= len(args):
                return line
            rest = args[i + 1]
            break
        if token == ".":
            if i + 1 >= len(args):
                return line
            rest = args[i + 1]
            break
        if mode == "required":
            required.append(token)
        else:
            optional.append(token)
        i += 1

    if optional:
        adapted = [name, *required]
        adapted.extend(f"({arg} scmutils:default-object)" for arg in optional)
        if rest:
            adapted.extend([".", rest])
        stats.rewritten_defines += 1
        return f"{indent}(define-optionals* ({' '.join(adapted)})\n"

    if rest:
        adapted = [name, *required, ".", rest]
        stats.rewritten_rest_defines += 1
        return f"{indent}(define ({' '.join(adapted)})\n"

    return line


def skip_space_and_comments(text: str, index: int) -> int:
    while index < len(text):
        char = text[index]
        if char.isspace():
            index += 1
            continue
        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                return len(text)
            index = newline + 1
            continue
        if text.startswith("#|", index):
            depth = 1
            index += 2
            while index < len(text) and depth > 0:
                if text.startswith("#|", index):
                    depth += 1
                    index += 2
                elif text.startswith("|#", index):
                    depth -= 1
                    index += 2
                else:
                    index += 1
            continue
        break
    return index


def find_matching_paren(text: str, start: int) -> int | None:
    depth = 0
    index = start
    in_string = False
    escaped = False
    block_comment_depth = 0

    while index < len(text):
        if block_comment_depth > 0:
            if text.startswith("#|", index):
                block_comment_depth += 1
                index += 2
                continue
            if text.startswith("|#", index):
                block_comment_depth -= 1
                index += 2
                continue
            index += 1
            continue

        char = text[index]
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                return None
            index = newline + 1
            continue

        if text.startswith("#|", index):
            block_comment_depth = 1
            index += 2
            continue

        if char == '"':
            in_string = True
            index += 1
            continue

        if char == "(":
            depth += 1
        elif char == ")":
            depth -= 1
            if depth == 0:
                return index
        index += 1

    return None


def rewrite_binding_list(binding_text: str) -> tuple[str, int]:
    inner = binding_text[1:-1]
    pieces: list[str] = []
    index = 0
    last = 0
    rewrites = 0
    in_string = False
    escaped = False
    block_comment_depth = 0
    top_level_start: int | None = None
    depth = 0

    while index < len(inner):
        if block_comment_depth > 0:
            if inner.startswith("#|", index):
                block_comment_depth += 1
                index += 2
                continue
            if inner.startswith("|#", index):
                block_comment_depth -= 1
                index += 2
                continue
            index += 1
            continue

        char = inner[index]
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if inner.startswith(";", index):
            newline = inner.find("\n", index)
            if newline < 0:
                break
            index = newline + 1
            continue

        if inner.startswith("#|", index):
            block_comment_depth = 1
            index += 2
            continue

        if char == '"':
            in_string = True
            index += 1
            continue

        if char == "(":
            if depth == 0:
                top_level_start = index
            depth += 1
        elif char == ")":
            depth -= 1
            if depth == 0 and top_level_start is not None:
                binding = inner[top_level_start:index + 1]
                stripped = binding.strip()
                match = re.fullmatch(r"\(\s*([^\s()]+)\s*\)", stripped)
                if match:
                    pieces.append(inner[last:top_level_start])
                    pieces.append(f"({match.group(1)} #f)")
                    last = index + 1
                    rewrites += 1
                top_level_start = None
        index += 1

    pieces.append(inner[last:])
    return "(" + "".join(pieces) + ")", rewrites


def rewrite_uninitialized_lets(text: str, stats: RewriteStats) -> str:
    output: list[str] = []
    index = 0
    in_string = False
    escaped = False
    block_comment_depth = 0

    while index < len(text):
        if block_comment_depth > 0:
            if text.startswith("#|", index):
                block_comment_depth += 1
                output.append("#|")
                index += 2
                continue
            if text.startswith("|#", index):
                block_comment_depth -= 1
                output.append("|#")
                index += 2
                continue
            output.append(text[index])
            index += 1
            continue

        char = text[index]
        if in_string:
            output.append(char)
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                output.append(text[index:])
                break
            output.append(text[index:newline + 1])
            index = newline + 1
            continue

        if text.startswith("#|", index):
            block_comment_depth = 1
            output.append("#|")
            index += 2
            continue

        if char == '"':
            in_string = True
            output.append(char)
            index += 1
            continue

        if char != "(":
            output.append(char)
            index += 1
            continue

        keyword = None
        if text.startswith("(let*", index):
            keyword = "let*"
        elif text.startswith("(let", index):
            keyword = "let"

        if keyword is None:
            output.append(char)
            index += 1
            continue

        keyword_end = index + len(keyword) + 1
        cursor = skip_space_and_comments(text, keyword_end)
        if cursor >= len(text):
            output.append(char)
            index += 1
            continue

        if text[cursor] != "(":
            named_end = cursor
            while named_end < len(text) and not text[named_end].isspace() and text[named_end] != "(":
                named_end += 1
            cursor = skip_space_and_comments(text, named_end)
            if cursor >= len(text) or text[cursor] != "(":
                output.append(char)
                index += 1
                continue

        binding_end = find_matching_paren(text, cursor)
        if binding_end is None:
            output.append(char)
            index += 1
            continue

        binding_text = text[cursor:binding_end + 1]
        rewritten_binding_text, rewrites = rewrite_binding_list(binding_text)
        stats.rewritten_uninitialized_bindings += rewrites
        output.append(text[index:cursor])
        output.append(rewritten_binding_text)
        index = binding_end + 1

    return "".join(output)


def strip_block_comments(text: str, stats: RewriteStats) -> str:
    output: list[str] = []
    index = 0
    in_string = False
    escaped = False
    block_comment_depth = 0

    while index < len(text):
        if block_comment_depth > 0:
            if text.startswith("#|", index):
                block_comment_depth += 1
                output.append("  ")
                index += 2
                continue
            if text.startswith("|#", index):
                block_comment_depth -= 1
                output.append("  ")
                index += 2
                continue

            char = text[index]
            output.append(char if char in "\n\r\f" else " ")
            index += 1
            continue

        char = text[index]
        if in_string:
            output.append(char)
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                output.append(text[index:])
                break
            output.append(text[index:newline + 1])
            index = newline + 1
            continue

        if text.startswith("#|", index):
            block_comment_depth = 1
            stats.stripped_block_comments += 1
            output.append("  ")
            index += 2
            continue

        if char == '"':
            in_string = True
        output.append(char)
        index += 1

    return "".join(output)


def read_atom(text: str, index: int) -> tuple[str, int]:
    start = index
    while index < len(text):
        char = text[index]
        if char.isspace() or char in "()":
            break
        if char == ";":
            break
        index += 1
    return text[start:index], index


def parse_simple_expr(text: str, index: int = 0) -> tuple[object, int]:
    index = skip_space_and_comments(text, index)
    if index >= len(text):
        raise ValueError("unexpected end of input while parsing expression")
    if text[index] == "(":
        items: list[object] = []
        index += 1
        while True:
            index = skip_space_and_comments(text, index)
            if index >= len(text):
                raise ValueError("unterminated list expression")
            if text[index] == ")":
                return items, index + 1
            item, index = parse_simple_expr(text, index)
            items.append(item)
    atom, index = read_atom(text, index)
    if not atom:
        raise ValueError("expected atom")
    return atom, index


def render_simple_expr(expr: object) -> str:
    if isinstance(expr, list):
        return "(" + " ".join(render_simple_expr(item) for item in expr) + ")"
    return str(expr)


def is_numeric_literal(token: str) -> bool:
    return bool(re.fullmatch(r"[+-]?\d+", token) or
                re.fullmatch(r"[+-]?\d+/\d+", token) or
                re.fullmatch(r"[+-]?\d+\.\d*", token) or
                re.fullmatch(r"[+-]?\d+[eE][+-]?\d+", token) or
                re.fullmatch(r"[+-]?\d+\.\d*[eE][+-]?\d+", token))


def escape_digit_leading_symbols(text: str, stats: RewriteStats) -> str:
    output: list[str] = []
    index = 0
    in_string = False
    escaped = False
    block_comment_depth = 0
    in_bar_symbol = False
    delimiters = set("()[]{}\"';`,|")

    while index < len(text):
        if block_comment_depth > 0:
            if text.startswith("#|", index):
                block_comment_depth += 1
                output.append("#|")
                index += 2
                continue
            if text.startswith("|#", index):
                block_comment_depth -= 1
                output.append("|#")
                index += 2
                continue
            output.append(text[index])
            index += 1
            continue

        char = text[index]
        if in_string:
            output.append(char)
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if in_bar_symbol:
            output.append(char)
            if char == "|":
                in_bar_symbol = False
            index += 1
            continue

        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                output.append(text[index:])
                break
            output.append(text[index:newline + 1])
            index = newline + 1
            continue

        if text.startswith("#|", index):
            block_comment_depth = 1
            output.append("#|")
            index += 2
            continue

        if char == '"':
            in_string = True
            output.append(char)
            index += 1
            continue

        if char == "|":
            in_bar_symbol = True
            output.append(char)
            index += 1
            continue

        prev_char = text[index - 1] if index > 0 else None
        at_symbol_start = index == 0 or prev_char.isspace() or prev_char in delimiters
        starts_digit_symbol = char.isdigit()
        starts_signed_digit_symbol = (
            char in "+-" and index + 1 < len(text) and text[index + 1].isdigit()
        )
        if at_symbol_start and (starts_digit_symbol or starts_signed_digit_symbol):
            token, next_index = read_atom(text, index)
            if token and not is_numeric_literal(token):
                output.append(f"|{token}|")
                stats.escaped_digit_symbols += 1
                index = next_index
                continue

        output.append(char)
        index += 1

    return "".join(output)


def rewrite_formals_expr(expr: object) -> tuple[object, bool, bool]:
    if not isinstance(expr, list):
        return expr, False, False

    required: list[object] = []
    optional: list[object] = []
    rest: object | None = None
    saw_optional = False
    saw_rest = False
    mode = "required"
    index = 0

    while index < len(expr):
        token = expr[index]
        if token == "#!optional":
            saw_optional = True
            mode = "optional"
            index += 1
            continue
        if token == "#!rest":
            saw_rest = True
            if index + 1 >= len(expr):
                raise ValueError("missing #!rest parameter")
            rest = expr[index + 1]
            break
        if token == ".":
            if index + 1 >= len(expr):
                raise ValueError("missing dotted rest parameter")
            rest = expr[index + 1]
            break
        if mode == "required":
            required.append(token)
        else:
            optional.append(token)
        index += 1

    if not saw_optional and not saw_rest:
        return expr, False, False

    rebuilt: list[object] = list(required)
    rebuilt.extend([[name, "scmutils:default-object"] for name in optional])

    if rest is not None:
        if rebuilt:
            rebuilt.extend([".", rest])
            transformed: object = rebuilt
        else:
            transformed = rest
    else:
        transformed = rebuilt

    return transformed, saw_optional, True


def decompose_define_signature(expr: object) -> tuple[str, list[list[object]]]:
    if not isinstance(expr, list) or not expr:
        raise ValueError("unsupported define signature")

    outer_levels: list[list[object]] = []
    current = expr
    while isinstance(current, list) and current and isinstance(current[0], list):
        outer_levels.append(current[1:])
        current = current[0]

    if not isinstance(current, list) or not current or not isinstance(current[0], str):
        raise ValueError("unsupported nested define signature")

    return current[0], [current[1:], *reversed(outer_levels)]


def build_lambda_chain(levels: list[tuple[object, bool]], body_text: str) -> str:
    expr = None
    current_body = body_text
    for formals, use_optionals in reversed(levels):
        keyword = "opt*-lambda" if use_optionals else "lambda"
        expr = f"({keyword} {render_simple_expr(formals)}{current_body})"
        current_body = " " + expr
    if expr is None:
        raise ValueError("lambda chain requires at least one level")
    return expr


def maybe_rewrite_signature_form(text: str, start: int, end: int, stats: RewriteStats) -> str | None:
    if text.startswith("(lambda", start):
        keyword = "lambda"
    elif text.startswith("(define", start):
        keyword = "define"
    else:
        return None

    cursor = skip_space_and_comments(text, start + len(keyword) + 1)
    if cursor >= end:
        return None

    if keyword == "lambda":
        arg_start = cursor
        if text[arg_start] == "(":
            arg_end = find_matching_paren(text, arg_start)
            if arg_end is None or arg_end > end:
                return None
            arg_text = text[arg_start:arg_end + 1]
        else:
            _, atom_end = read_atom(text, arg_start)
            arg_end = atom_end - 1
            arg_text = text[arg_start:atom_end]

        if "#!optional" not in arg_text and "#!rest" not in arg_text:
            return None

        formals, _ = parse_simple_expr(arg_text)
        transformed_formals, use_optionals, changed = rewrite_formals_expr(formals)
        if not changed:
            return None
        stats.rewritten_formal_syntax += 1
        body_text = text[arg_end + 1:end]
        new_keyword = "opt*-lambda" if use_optionals else "lambda"
        return f"({new_keyword} {render_simple_expr(transformed_formals)}{body_text})"

    sig_start = cursor
    if text[sig_start] != "(":
        return None
    sig_end = find_matching_paren(text, sig_start)
    if sig_end is None or sig_end > end:
        return None

    sig_text = text[sig_start:sig_end + 1]
    signature, _ = parse_simple_expr(sig_text)
    is_nested = isinstance(signature, list) and bool(signature) and isinstance(signature[0], list)
    if "#!optional" not in sig_text and "#!rest" not in sig_text and not is_nested:
        return None

    name, raw_levels = decompose_define_signature(signature)
    rewritten_levels: list[tuple[object, bool]] = []
    changed = is_nested
    for level in raw_levels:
        transformed_level, use_optionals, level_changed = rewrite_formals_expr(level)
        rewritten_levels.append((transformed_level, use_optionals))
        changed = changed or level_changed

    if not changed:
        return None

    stats.rewritten_formal_syntax += 1
    body_text = text[sig_end + 1:end]
    lambda_chain = build_lambda_chain(rewritten_levels, body_text)
    return f"(define {name} {lambda_chain})"


def rewrite_signature_forms(text: str, stats: RewriteStats) -> str:
    output: list[str] = []
    index = 0
    in_string = False
    escaped = False
    block_comment_depth = 0

    while index < len(text):
        if block_comment_depth > 0:
            if text.startswith("#|", index):
                block_comment_depth += 1
                output.append("#|")
                index += 2
                continue
            if text.startswith("|#", index):
                block_comment_depth -= 1
                output.append("|#")
                index += 2
                continue
            output.append(text[index])
            index += 1
            continue

        char = text[index]
        if in_string:
            output.append(char)
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            index += 1
            continue

        if text.startswith(";", index):
            newline = text.find("\n", index)
            if newline < 0:
                output.append(text[index:])
                break
            output.append(text[index:newline + 1])
            index = newline + 1
            continue

        if text.startswith("#|", index):
            block_comment_depth = 1
            output.append("#|")
            index += 2
            continue

        if char == '"':
            in_string = True
            output.append(char)
            index += 1
            continue

        if char != "(":
            output.append(char)
            index += 1
            continue

        form_end = find_matching_paren(text, index)
        if form_end is None:
            output.append(char)
            index += 1
            continue

        rewritten = maybe_rewrite_signature_form(text, index, form_end, stats)
        if rewritten is None:
            output.append(char)
            index += 1
            continue

        output.append(rewritten)
        index = form_end + 1

    return "".join(output)


def apply_fixed_replacements(text: str, stats: RewriteStats) -> str:
    rewritten = text
    for source, target in FIXED_REPLACEMENTS.items():
        occurrences = rewritten.count(source)
        if occurrences > 0:
            rewritten = rewritten.replace(source, target)
            stats.rewritten_uninitialized_bindings += occurrences
    for pattern, target in FIXED_REPLACEMENT_PATTERNS:
        rewritten, occurrences = pattern.subn(target, rewritten)
        stats.rewritten_uninitialized_bindings += occurrences
    return rewritten


def rewrite_scheme(text: str, stats: RewriteStats) -> str:
    stripped = strip_block_comments(text, stats)
    output: list[str] = []
    for raw_line in stripped.splitlines(keepends=True):
        line = raw_line
        stripped_line = line.lstrip()
        if stripped_line.startswith(":::"):
            prefix = line[: len(line) - len(stripped_line)]
            newline = "\n" if line.endswith("\n") else ""
            output.append(f"{prefix};;; [scmutils-lispkit] {stripped_line[3:].strip()}{newline}")
            continue
        if DECLARE_LINE.match(line):
            stats.stripped_declares += 1
            prefix = DECLARE_LINE.match(line).group(1)
            output.append(f"{prefix};; [scmutils-lispkit] stripped MIT declare form\n")
            continue
        bare_define = BARE_DEFINE.match(line)
        if bare_define:
            indent, name = bare_define.groups()
            newline = "\n" if line.endswith("\n") else ""
            output.append(f"{indent}(define {name} #f){newline}")
            stats.initialized_bare_defines += 1
            continue
        output.append(rewrite_define_signature(line, stats))
    rewritten = escape_digit_leading_symbols("".join(output), stats)
    rewritten = rewrite_signature_forms(rewritten, stats)
    rewritten = rewrite_uninitialized_lets(rewritten, stats)
    return apply_fixed_replacements(rewritten, stats)


def copy_and_rewrite_tree(upstream_root: Path, output_root: Path) -> RewriteStats:
    if output_root.exists():
        shutil.rmtree(output_root)
    output_root.mkdir(parents=True, exist_ok=True)

    stats = RewriteStats()

    for source_path in iter_source_files(upstream_root):
        relpath = source_path.relative_to(upstream_root)
        destination = output_root / relpath
        destination.parent.mkdir(parents=True, exist_ok=True)

        if source_path.suffix == ".scm":
            text = source_path.read_text(encoding="utf-8", errors="replace")
            destination.write_text(rewrite_scheme(text, stats), encoding="utf-8")
        else:
            shutil.copy2(source_path, destination)

    ghelper_alias = output_root / "kernel" / "ghelper.scm"
    ghelper_alias.write_text(
        ";; [scmutils-lispkit] bundle-generated alias for the default generic helper\n"
        '(load "ghelper-class")\n',
        encoding="utf-8",
    )

    return stats


def apply_overlays(overlay_root: Path, output_root: Path) -> None:
    if not overlay_root.exists():
        return

    for source_path in iter_source_files(overlay_root):
        relpath = source_path.relative_to(overlay_root)
        destination = output_root / relpath
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source_path, destination)


def main() -> int:
    args = parse_args()
    upstream_root = Path(args.upstream_root).resolve()
    output_root = Path(args.output_root).resolve()

    if not upstream_root.is_dir():
        raise SystemExit(f"upstream root does not exist: {upstream_root}")

    stats = copy_and_rewrite_tree(upstream_root, output_root)
    apply_overlays(OVERLAY_ROOT, output_root)
    print(f"Built LispKit SCMUtils copy: {output_root}")
    print(f"  stripped block comments: {stats.stripped_block_comments}")
    print(f"  stripped declare forms: {stats.stripped_declares}")
    print(f"  initialized bare defines: {stats.initialized_bare_defines}")
    print(f"  rewritten define-optionals*: {stats.rewritten_defines}")
    print(f"  rewritten dotted-rest defines: {stats.rewritten_rest_defines}")
    print(f"  rewritten multi-line formal syntax: {stats.rewritten_formal_syntax}")
    print(f"  escaped digit-leading symbols: {stats.escaped_digit_symbols}")
    print(f"  rewritten uninitialized let bindings: {stats.rewritten_uninitialized_bindings}")
    print(f"  skipped optional signatures: {stats.skipped_optionals}")
    print(f"  skipped rest signatures: {stats.skipped_rest}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
