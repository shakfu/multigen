"""C lowering of module-level code: constants are declared, every other statement is refused.

Fixtures c69 and c73 check behaviour against CPython; these tests pin the refusals.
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
        ('print("x")\n', "Module-level Expr statements are not supported"),
        ("for i in range(3):\n    pass\n", "Module-level For statements are not supported"),
        ("A: int = 1\nA = 2\n", "Module-level Assign statements are not supported"),
        ("XS: list[int] = [1]\n", "Module constant initializer [1] is not supported"),
        ("def f() -> int:\n    return 1\nX: int = f()\n", "Module constant initializer f() is not supported"),
        ("X: int = 1 // 0\n", "raises ZeroDivisionError"),
        ('X: str = "-" * 3\n', "is not supported in a module constant"),
        ("X: int = 2 ** 64\n", "needs more than 64 bits"),
        ("R: float = 2\n", "annotated float but holds the int 2"),
    ],
)
def test_module_statements_are_refused(module: str, message: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match=re.escape(message)):
        convert(module + MAIN)


@pytest.mark.parametrize("guard_body", ["    print(1)\n    main()\n", "    sys.exit(main())\n", "    run()\n"])
def test_main_guard_may_only_call_main(guard_body: str) -> None:
    code = "import sys\n" + MAIN + 'if __name__ == "__main__":\n' + guard_body
    with pytest.raises(UnsupportedFeatureError, match="may only call main"):
        convert(code)


def test_function_binding_a_constant_name_declares_a_local() -> None:
    c_code = convert("N: int = 5\ndef f() -> int:\n    N = 3\n    return N\n" + MAIN)
    assert "long long N = 3;" in c_code
