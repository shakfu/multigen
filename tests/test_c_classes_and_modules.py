"""C refusals for classes, standard-library modules and method calls it cannot translate.

Each refused form used to emit C that failed to build. Fixtures c82, c87 and c93 check the accepted
forms against CPython.
"""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError


def convert(code: str) -> str:
    return MultiGenPythonToCConverter().convert_code(code)


@pytest.mark.parametrize(
    "code,message",
    [
        (
            "class A:\n    def __init__(self) -> None:\n        self.d = {}\n",
            "Field 'd' of 'A' holds a container; annotate its type, as in self.d: list",
        ),
        (
            "class A:\n    def __init__(self) -> None:\n        self.n = 1\n\nclass M:\n    pass\n\nclass B(A, M):\n    pass\n",
            "'B' has the bases A, M; only one base class is supported",
        ),
        (
            "class A:\n    def __init__(self, n: int):\n        return n\n",
            "__init__ returns n: it may only return None",
        ),
        ("class A:\n    def __init__(self) -> None:\n        return print(1)\n", r"__init__ returns print\(1\)"),
        ("import os\ndef f() -> int:\n    return os.getpid()\n", r"os.getpid\(\) is not supported"),
        ("import sys\ndef f() -> int:\n    return len(sys.path)\n", "sys.path is not supported"),
        ("from os.path import exists\n", "from os.path import exists is not supported"),
    ],
)
def test_refusals(code: str, message: str) -> None:
    with pytest.raises(UnsupportedFeatureError, match=message):
        convert(code)


def test_os_path_predicate_is_a_bool() -> None:
    c_code = convert("import os\ndef f(p: str) -> bool:\n    return os.path.exists(p)\n")
    assert "(multigen_exists(p) != 0)" in c_code


def test_dataclass_methods_are_generated() -> None:
    code = (
        "from dataclasses import dataclass\n@dataclass\nclass P:\n    x: int\n\n"
        "    def twice(self) -> int:\n        return self.x * 2\n"
    )
    assert "long long P_twice(P* self)" in convert(code)
