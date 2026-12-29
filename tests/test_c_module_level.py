"""C lowering of module-level code: constants are declared, other variables are set when main starts.

Fixtures c69, c73, c390 and c398-c400 check behaviour against CPython; these tests pin the refusals.
"""

import re

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError

MAIN = "def main() -> int:\n    return 0\n"


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_constants_are_folded_into_static_declarations() -> None:
    c_code = convert('A: int = 2\nB: int = A * 3 + 1\nS: str = "x" + "y"\nF: float = A / 4\n' + MAIN)
    assert "static const long long A = 2LL;" in c_code
    assert "static const long long B = 7LL;" in c_code
    assert 'static char* const S = "xy";' in c_code
    assert "static const double F = 0.5;" in c_code


@pytest.mark.parametrize(
    "module,message",
    [
        ("if True:\n    def f() -> None:\n        pass\n", "a definition or import inside a statement of the module"),
        ("for i in [1]:\n    X = i\ndef f() -> int:\n    return X\n", "'X' may have no value"),
        ("X += 1\nX = 1\ndef f() -> int:\n    return X\n", "X runs before the module defines 'X'"),
        ("X: int = f()\ndef f() -> int:\n    return 1\n", "f() runs before the module defines 'f'"),
        ("X: int = 1 // 0\n", "raises ZeroDivisionError"),
        ("X: int = 2 ** 64\n", "needs more than 64 bits"),
        ("R: float = 2\nprint(R)\n", "annotated float but holds the int 2"),
    ],
)
def test_module_statements_are_refused(module: str, message: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match=re.escape(message)):
        convert(module + MAIN)


@pytest.mark.parametrize(
    "module",
    [
        "A: int = 1\nA = 2\n",
        "XS: list[int] = [1]\n",
        "def f() -> int:\n    return 1\nX: int = f()\n",
        'X: str = "-" * 3\n',
    ],
)
def test_other_variables_are_set_when_main_starts(module: str) -> None:
    assert "mgen_statics = mgen_Statics_new();" in convert(module + MAIN)


@pytest.mark.parametrize(
    "guard_body,c_line",
    [
        ("    print(1)\n    main()\n", "return 0;"),
        ("    sys.exit(main())\n", "mgen_exit_status(main__function(), 0);"),
    ],
)
def test_guard_body_runs_after_the_module(guard_body: str, c_line: str) -> None:
    c_code = convert("import sys\n" + MAIN + 'if __name__ == "__main__":\n' + guard_body)
    # Python's main() is C's where the guard calls it last, and an ordinary function otherwise.
    assert c_line in (c_code[c_code.rindex("int main(void) {") :] if c_line == "return 0;" else c_code)


@pytest.mark.parametrize(
    "call,c_call",
    [
        ('sys.exit("message")', 'mgen_exit_text("message", 1);'),
        ("sys.exit()", 'mgen_exit_text("", 0);'),
        ("sys.exit(None)", 'mgen_exit_text("", 0);'),
        ("raise SystemExit(None)", 'mgen_exit_text("None", 0);'),
        ("sys.exit(True)", "mgen_exit_status(true, 1);"),
    ],
)
def test_exit_by_argument(call: str, c_call: str) -> None:
    assert c_call in convert(f"import sys\n{call}\n")


def test_exit_as_a_value_is_refused() -> None:
    with pytest.raises(UnsupportedFeatureError, match="only supported as a statement"):
        convert("import sys\nx = sys.exit(1)\n")


@pytest.mark.parametrize("exits,catch", [(True, "MGEN_CATCH_IF("), (False, "MGEN_CATCH_ALL")])
def test_except_exception_lets_system_exit_pass(exits: bool, catch: str) -> None:
    raised = "sys.exit(1)" if exits else 'raise ValueError("x")'
    c_code = convert(
        f"import sys\ndef main() -> None:\n    try:\n        {raised}\n    except Exception:\n        print(1)\n"
    )
    assert catch in c_code


def test_function_binding_a_constant_name_declares_a_local() -> None:
    c_code = convert("N: int = 5\ndef f() -> int:\n    N = 3\n    return N\n" + MAIN)
    assert "long long N = 3;" in c_code
