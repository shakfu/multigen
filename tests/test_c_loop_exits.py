"""C break/continue and for targets read after their loop.

Differential fixtures c43-c45 run these end to end; these tests pin the forms that need a goto
or a function-scope target.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_plain_break_and_continue() -> None:
    c_code = convert("""
def f(n: int) -> int:
    t: int = 0
    while t < n:
        t += 1
        if t == 3:
            continue
        if t == 5:
            break
    return t
""")
    assert "continue;" in c_code and "break;" in c_code
    assert "goto" not in c_code


def test_break_inside_try_pops_frame_and_jumps() -> None:
    c_code = convert("""
def f(n: int) -> int:
    t: int = 0
    for i in range(n):
        try:
            if i == 2:
                break
            t += i
        except ValueError:
            continue
    return t
""")
    assert "mgen_try_pop(); goto __mgen_loop_break;" in c_code
    assert "goto __mgen_loop_continue;" in c_code
    assert "__mgen_loop_break: ;" in c_code and "__mgen_loop_continue: ;" in c_code


def test_break_inside_with_closes_file() -> None:
    c_code = convert("""
def f() -> int:
    for i in range(3):
        with open("x.txt", "w") as h:
            h.write("a")
            break
    return 0
""")
    assert "mgen_try_pop(); multigen_file_close(h); goto __mgen_loop_break;" in c_code


def test_loop_target_read_after_loop_is_function_scoped() -> None:
    c_code = convert("""
def f(n: int) -> int:
    for i in range(n):
        if i * i > 10:
            break
    return i
""")
    assert "long long i = 0;" in c_code
    assert "i = __mgen_k;" in c_code


def test_loop_target_rebound_before_read_stays_loop_scoped() -> None:
    c_code = convert("""
def f(n: int) -> int:
    for i in range(n):
        pass
    i = 7
    return i
""")
    assert "for (long long i = 0; i < n; i += 1)" in c_code


def test_container_target_read_after_loop_is_declared_at_function_scope() -> None:
    c_code = convert("""
def f(m: list[list[int]]) -> int:
    for row in m:
        pass
    return len(row)
""")
    assert "vec_int* row = NULL;" in c_code
    assert "MGEN_BOX_SET(row, mgen_box_retain(*vec_vec_int_at(&(*m), __mgen_i)));" in c_code


def test_break_outside_loop_refused() -> None:
    with pytest.raises(UnsupportedFeatureError, match="'break' outside a loop"):
        convert("""
def f() -> int:
    break
    return 0
""")
