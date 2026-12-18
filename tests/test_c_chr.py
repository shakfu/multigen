"""C lowering of chr().

Fixtures c65 and c66 check values and errors against CPython; these tests pin the refusals.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


def test_chr_lowers_to_runtime_and_types_as_str() -> None:
    c_code = convert('def f(n: int) -> str:\n    s: str = chr(n) + "!"\n    return s\n')
    assert "multigen_chr(n)" in c_code


@pytest.mark.parametrize("arg", ["1.5", '"a"', "1, 2"])
def test_chr_refuses_non_int_arguments(arg: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match=r"chr\(\) takes one int argument"):
        convert(f"def f() -> str:\n    return chr({arg})\n")


def test_user_function_named_chr_is_called() -> None:
    c_code = convert("def chr(n: int) -> int:\n    return n + 1\n\ndef f() -> int:\n    return chr(1)\n")
    assert "multigen_chr" not in c_code
