import subprocess
from pathlib import Path

import pytest


def run_petta(repo_root, program, stack_limit="8g"):
    main_file = Path(repo_root) / "src" / "main.pl"
    return subprocess.run(
        ["swipl", f"--stack_limit={stack_limit}", "-q", "-s", str(main_file), "--", str(program)],
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=120,
    )


def test_stack_overflow_while_loading_keeps_its_message(repo_root, tmp_path):
    program = tmp_path / "overflow.metta"
    program.write_text("(= (deep $n) (+ 1 (deep (+ $n 1))))\n!(deep 0)\n")

    result = run_petta(repo_root, program, stack_limit="16m")

    assert result.returncode != 0
    assert "Stack limit (16.0Mb) exceeded" in result.stderr
    assert "dict' expected" not in result.stderr


def test_error_without_context_names_the_file(repo_root, tmp_path):
    program = tmp_path / "empty_car.metta"
    program.write_text("!(car-atom ())\n")

    result = run_petta(repo_root, program)

    assert result.returncode != 0
    assert "car-atom expects a non-empty expression" in result.stderr
    assert f"'{program}'" in result.stderr
    assert "while loading MeTTa file" in result.stderr


COMMENT_LINE_CASES = [
    pytest.param(
        "; comment 1\n"
        "; comment 2\n"
        "; comment 3\n"
        "; comment 4\n"
        "; comment 5\n"
        "(: bad-fn (-[det]-> Number String))\n"
        "(= (bad-fn $x) 42)\n",
        7,
        id="leading_comments",
    ),
    pytest.param(
        "(: id-num (-> Number Number)) ; decl comment\n"
        "(= (id-num $x) $x) ; def comment\n"
        "(: bad-fn (-> Number String)) ; next decl\n"
        "(= (bad-fn $x) 42)\n",
        4,
        id="inline_comments",
    ),
    pytest.param(
        "(: id-num (-> Number Number))\n"
        "(= (id-num $x) $x)\n"
        "; interstitial comment 1\n"
        "; interstitial comment 2\n"
        "; interstitial comment 3\n"
        "; interstitial comment 4\n"
        "(: bad-fn (-> Number String))\n"
        "(= (bad-fn $x) 42)\n",
        8,
        id="comments_between_expressions",
    ),
    pytest.param(
        "(: id-num (-> Number Number))\n"
        "(= (id-num $x)\n"
        "   ; comment inside multiline body\n"
        "   $x)\n"
        "(: bad-fn (-> Number String))\n"
        "(= (bad-fn $x) 42)\n",
        6,
        id="multiline_expression_comment",
    ),
    pytest.param(
        "(: msg (-> Number String))\n"
        '(= (msg $x) "a; \\"b\\"; c") ; trailing comment\n'
        "(: bad-fn (-> Number String))\n"
        "(= (bad-fn $x) 42)\n",
        4,
        id="quoted_semicolon_and_escaped_quote_before_comment",
    ),
    pytest.param(
        "; crlf comment 1\r\n"
        "; crlf comment 2\r\n"
        "; crlf comment 3\r\n"
        "(: bad-fn (-> Number String))\r\n"
        "(= (bad-fn $x) 42)\r\n",
        5,
        id="crlf_comments",
    ),
    pytest.param(
        "; leading comment\n"
        "(: bad-fn (-> Number String))\n"
        "(= (bad-fn $x) 42)\n"
        "; eof comment without trailing newline",
        3,
        id="eof_comment_without_newline",
    ),
]


@pytest.mark.parametrize(("source", "expected_line"), COMMENT_LINE_CASES)
def test_comments_preserve_error_source_line(repo_root, tmp_path, source, expected_line):
    program = tmp_path / "comment_lines.metta"
    program.write_text(source, encoding="utf-8", newline="")

    result = run_petta(repo_root, program)

    assert result.returncode != 0
    assert f"Type error at {program}:{expected_line} in:" in result.stderr
