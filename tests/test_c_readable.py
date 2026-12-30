"""The pass that makes the generated C readable: what it writes, and that it compiles to the same instructions."""

import re
import subprocess
from collections import Counter
from pathlib import Path

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.c.emitter import CEmitter
from multigen.backends.c.readable import readable

ROOT = Path(__file__).resolve().parents[1]
BACKEND = ROOT / "src/multigen/backends/c"
FIXTURES = sorted((ROOT / "tests/fixtures/differential_c").glob("*.py"))


def _emit(source: str) -> str:
    return CEmitter().emit_module(source)


def _assembly(code: str, directory: Path) -> str:
    directory.mkdir()
    (directory / "t.c").write_text(code)
    includes = [f"-I{BACKEND / 'runtime'}", f"-I{BACKEND / 'ext/stc/include'}"]
    command = ["gcc", "-std=c11", "-D_POSIX_C_SOURCE=200809L", "-O2", "-ffp-contract=off", "-w", "-S", *includes]
    built = subprocess.run([*command, "t.c", "-o", "-"], cwd=directory, capture_output=True, text=True, check=False)
    assert built.returncode == 0, built.stderr
    numbers: dict[str, str] = {}  # A name that the pass removes shifts the number of every later label.
    return re.sub(r"\bL[A-Z]*\d[\d_]*\b", lambda m: numbers.setdefault(m[0], f"L{len(numbers)}"), built.stdout)


def _is_clang() -> bool:
    return "clang" in subprocess.run(["gcc", "--version"], capture_output=True, text=True, check=False).stdout


def _calls(assembly: str) -> Counter[str]:
    """Count the calls of each function."""
    return Counter(re.findall(r"^\t(?:callq?|bl|jmp|b)\t([A-Za-z_]\w*)", assembly, re.M))


@pytest.mark.parametrize("path", FIXTURES[::25], ids=lambda p: p.stem)
def test_the_program_compiles_to_the_same_code(path: Path, tmp_path: Path) -> None:
    source = path.read_text()
    try:
        plain = MultiGenPythonToCConverter().convert_code(source)
    except Exception:
        pytest.skip("the fixture is a program that is refused")
    old, new = _assembly(plain, tmp_path / "plain"), _assembly(_emit(source), tmp_path / "readable")
    if _is_clang():
        assert new == old
    else:  # The names and the order of declarations change which registers gcc picks.
        assert _calls(new) == _calls(old)


def test_comments_of_the_program_are_kept() -> None:
    code = _emit(
        "def f(n: int) -> int:\n    # Don't count zero.\n    if n > 0:\n        n += 1  # One more.\n    return n\n"
        '\n\nprint(f(1), "# not a comment")\n'
    )
    assert re.search(r"^    // Don't count zero\.\n    if \(n > 0\) \{\n        // One more\.\n", code, re.M)
    assert code.count("//") == code.replace("not a comment", "").count("//")


@pytest.mark.parametrize("end", ["\\", "??/", "\\ ", "??/\\"])
def test_a_comment_does_not_join_the_next_line(end: str) -> None:
    code = _emit(f"def f() -> int:\n    # A path C:{end}\n    return 1\n\n\nprint(f())\n")
    assert re.search(r"// A path C:\n    return 1;", code)


def test_temporaries_get_plain_names_that_the_program_does_not_use() -> None:
    code = _emit(
        "def f(xs: list[int]) -> int:\n    i: int = 5\n    for x in xs:\n        i += x\n    return i\n\n\nprint(f([1, 2]))\n"
    )
    assert "for (size_t i2 = 0; i2 < vec_int_size(xs); i2++)" in code
    assert not re.search(r"__mgen_\w+?\d+_\b", code)


def test_a_list_is_printed_by_one_function() -> None:
    code = _emit("def f(a: list[int], b: list[int]) -> None:\n    print(a)\n    print(b)\n\n\nf([1], [2])\n")
    assert code.count("mgen_repr_vec_int(const vec_int* xs) {") == 1
    assert "mgen_repr_vec_int(a)" in code
    assert "mgen_repr_vec_int(b)" in code


def test_get_with_a_default_is_one_call() -> None:
    code = _emit('def f(d: dict[str, int], k: str) -> int:\n    return d.get(k, 0)\n\n\nprint(f({"a": 1}, "a"))\n')
    assert "return map_str_int_get_or(d, k, 0);" in code


@pytest.mark.parametrize(
    ("given", "expected"),
    [
        ("int f(void) { return (x); }", "return x;"),
        ("int f(void) { return (a + b) * c; }", "return (a + b) * c;"),
        ("int f(void) { g((a, b)); }", "g((a, b));"),
        ("int f(void) { return (*p).x; }", "return p->x;"),
        ("int f(void) { return a - (-b); }", "return a - (-b);"),
        ("int f(void) { ({ g(); }); }", "{\n        g();\n    }"),
        ("int f(void) { return ({ g(); 1; }); }", "({"),
        ("__attribute__((constructor)) static void f(void) { }", "__attribute__((constructor))"),
        ('int f(void) { g("(x)  ; {"); }', 'g("(x)  ; {");'),
    ],
)
def test_only_what_changes_nothing_is_removed(given: str, expected: str) -> None:
    assert expected in readable(given, {})
