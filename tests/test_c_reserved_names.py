"""C renames bound names that C keywords or the generated program's headers claim.

Probe c58 runs this end to end; these tests pin which names are renamed.
"""

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.c.reserved_names import C_RESERVED_NAMES


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_reserved_names_cover_libc_and_spare_common_names() -> None:
    assert {"pow", "fabs", "printf", "strlen", "y0", "stdout", "errno"} <= C_RESERVED_NAMES
    assert not {"x", "n", "s", "result", "count", "data", "main"} & C_RESERVED_NAMES


def test_bound_library_names_are_renamed() -> None:
    c_code = convert("""
def pow(x: float, y: float) -> float:
    return x + y


def f(stdout: int) -> float:
    y0: int = stdout
    return pow(1.0, 2.0) + y0
""")
    assert "double __mgen_kw_pow(double x, double y)" in c_code
    assert "__mgen_kw_pow(1.0, 2.0)" in c_code
    assert "__mgen_kw_stdout" in c_code and "__mgen_kw_y0" in c_code


def test_read_only_builtins_and_methods_keep_their_names() -> None:
    c_code = convert("""
class Logger:
    def __init__(self) -> None:
        self.n: int = 0

    def log(self, x: int) -> int:
        return abs(x)


def f(x: int) -> int:
    g: Logger = Logger()
    return g.log(x) + abs(x)
""")
    assert "Logger_log(" in c_code
    assert "__mgen_kw_" not in c_code
