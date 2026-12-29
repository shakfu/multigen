"""A program and the files it imports, merged into one module by frontend/local_modules.py."""

import json
import subprocess
import sys
from pathlib import Path

import pytest

from multigen.cli.main import MultiGenCLI
from multigen.errors import UnsupportedFeatureError
from multigen.frontend.local_modules import MergedSource, merge_local_modules
from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig


# Each merged program prints what the files print.
PROGRAMS = {
    "cycle": {
        "program": "import a\nprint(a.f(3))\n",
        "a": "import b\ndef f(n: int) -> int:\n    return 1 if n == 0 else b.g(n - 1) + 1\n",
        "b": "import a\ndef g(n: int) -> int:\n    return a.f(n) * 2\n",
    },
    "checking": {
        "program": "import a\nfrom b import Node\nprint(a.size(Node(3)))\n",
        "a": "from __future__ import annotations\nfrom typing import TYPE_CHECKING\nif TYPE_CHECKING:\n    from b import Node\ndef size(n: Node) -> int:\n    return n.v\n",
        "b": "class Node:\n    def __init__(self, v: int) -> None:\n        self.v = v\n",
    },
    "builtin": {
        "program": "import a\nprint(max(1, 2), a.max(1, 2), sum([1, 2]))\n",
        "a": "def max(x: int, y: int) -> int:\n    return x * 10 + y\ndef both() -> int:\n    return max(3, 4)\n",
    },
    "mainbuiltin": {
        "program": "import a\ndef max(x: int, y: int) -> int:\n    return 7\nprint(max(1, 2), a.f(1, 2))\n",
        "a": "def f(x: int, y: int) -> int:\n    return max(x, y)\n",
    },
    "quoted": {
        "program": "import a\n\ndef f(n: 'a.Node | None', m: 'list[a.Node]') -> 'a.Node':\n    return a.Node(1) if n is None else n\ndef limit() -> int:\n    return 3\nprint(f(None, []).v, limit(), a.g().v)\n",
        "a": "class Node:\n    def __init__(self, v: int) -> None:\n        self.v = v\nlimit = 9\ndef g() -> 'Node':\n    return Node(limit)\n",
    },
    "order": {
        "program": "print('one')\nimport a, math\nx = 5\nprint('two', math.floor(2.5))\nimport b; print(b.y, a.z)\n",
        "a": "print('a')\nz = 2\n",
        "b": "print('b')\ny = 3\n",
    },
    "oneline": {
        "program": "import a\ndef f() -> None: a.x = a.x + 4\ndef g() -> None:\n    'Doc.'\n    for i in range(3):\n        a.x += i\nf()\ng()\na.x += 1\nprint(a.x, a.get())\n",
        "a": "x = 1\ndef get() -> int:\n    return x\n",
    },
    "alias": {
        "program": "from a import f as g, C as D\ndef h() -> int:\n    f = 5\n    return g(f)\nprint(h(), D(2))\n",
        "a": "from dataclasses import dataclass\n@dataclass\nclass C:\n    v: int\ndef f(n: int) -> int:\n    return n + 1\n",
    },
    "enums": {
        "program": "import a\nfrom a import Color\ndef f(c: a.Color) -> str:\n    match c:\n        case a.Color.RED:\n            return 'red'\n        case Color.BLUE:\n            return 'blue'\nprint(f(a.Color.RED), f(Color.BLUE), a.Color.BLUE, [a.Color.RED])\ng: a.Grid = [[1, 2]]\nprint(a.total(g))\n",
        "a": "from enum import Enum\nclass Color(Enum):\n    RED = 1\n    BLUE = 2\nGrid = list[list[int]]\ndef total(g: Grid) -> int:\n    return sum(sum(r) for r in g)\n",
    },
    "names": {
        "program": "import a\nclass Box:\n    size = 3\n    def __init__(self, count: int) -> None:\n        self.count = count\n    def grow(self, count: int = 2) -> int:\n        return self.count + count + a.count\nb = Box(count=4)\nprint(b.grow(), b.grow(count=5), Box.size, a.size())\nprint({k: v for k, v in a.pairs.items()}, (lambda count: count + a.count)(1))\n",
        "a": "count = 100\npairs = {'x': 1}\ndef size(n: int = 1) -> int:\n    return n + count\n",
    },
    "space": {
        "program": "from pkg.deep import mod\nimport pkg.deep.mod as m\nfrom pkg import deep\nprint(mod.f(1), m.f(2), deep.mod.f(3))\n",
        "pkg/deep/mod": "from ..other import base\ndef f(n: int) -> int:\n    return n + base\n",
        "pkg/other": "base = 10\n",
    },
    "empty": {
        "program": "import a\nprint(1)\n",
        "a": "",
    },
    "private": {
        "program": "from a import *\nimport a\n_x = 3\nprint(_x, a._x, y)\n",
        "a": "_x = 1\ny = 2\n",
    },
    "multi": {
        "program": "from a import (\n    f,\n    g,\n)\nimport a\nx = (a\n     .f(1) +\n     g(2))\ns = f'''{f(\n  1)} {x}\n'''\nprint(x, s)\n",
        "a": "def f(n: int) -> int:\n    return n\ndef g(n: int) -> int:\n    return n * 3\ndef x() -> int:\n    return 1\n",
    },
    "quotedalias": {
        "program": "import a\nlimit = 1\nPath = 2\nprint(a.total({'x': [3]}), limit, Path)\n",
        "a": "from typing import Literal, Optional, TypeAlias, get_args\nPath = list[int]\nlimit = 4\nTable = dict[str, 'Path']\nSame: TypeAlias = 'Path'\nDeep = Optional['dict[str, \"Path\"]']\nKind = Literal['limit']\ndef total(t: Table) -> int:\n    return sum(sum(p) for p in t.values()) + limit\nprint(get_args(Kind))\nprint([eval(n) for n in (get_args(Table)[1], Same)])\nprint(eval(eval(get_args(Deep)[0].__forward_arg__).__args__[1]))\n",
    },
    "raises": {
        "program": "import a\nprint('start')\na.f(0)\n",
        "a": "def f(n: int) -> int:\n    return 1 // n\n",
    },
}

# The key is part of the message.
REFUSED = {
    "import each other": {
        "program": "import a\n",
        "a": "from b import g\ndef f() -> int:\n    return g()\n",
        "b": "from a import f\ndef g() -> int:\n    return 1\n",
    },
    "gets a new value in a function of a.py": {
        "program": "from a import n, inc\ninc()\nprint(n)\n",
        "a": "n = 1\ndef inc() -> None:\n    global n\n    n += 1\n",
    },
    "gets a new value in program.py": {
        "program": "from a import n\nimport a\na.n = 4\nprint(n)\n",
        "a": "n = 1\n",
    },
    "uses the name 'C' of this class (a.py, line 1)": {
        "program": "import a\nclass C:\n    pass\nprint(a.C)\n",
        "a": "class C:\n    pass\n",
    },
    "can only be used as `a.<name>` (program.py, line 2)": {
        "program": "import a\nx = a\nprint(x.y)\n",
        "a": "y = 1\n",
    },
    "must stand at the top level of the file (program.py, line 2)": {
        "program": "def f() -> int:\n    import a\n    return a.y\nprint(f())\n",
        "a": "y = 1\n",
    },
    "module 'a' has no name 'z' (program.py, line 2)": {
        "program": "import a\nprint(a.z)\n",
        "a": "y = 1\n",
    },
    "module 'a' has no name 'z' (program.py, line 1)": {
        "program": "from a import z\nprint(z)\n",
        "a": "y = 1\n",
    },
    "has the name of a standard module": {
        "program": "import random\nprint(random.y)\n",
        "random": "y = 1\n",
    },
    "a.py: syntax error": {
        "program": "import a\n",
        "a": "x = = 1\n",
    },
    "imports the program itself": {
        "program": "import a\n",
        "a": "import program\n",
    },
    "cannot use a relative import": {
        "program": "from .a import y\nprint(y)\n",
        "a": "y = 1\n",
    },
    "import it at run time too": {
        "program": "from __future__ import annotations\nfrom typing import TYPE_CHECKING\nif TYPE_CHECKING:\n    from a import C\ndef f(c: C) -> int:\n    return 1\nprint(1)\n",
        "a": "class C:\n    pass\n",
    },
    "given another meaning in the same file": {
        "program": "from a import y\ny = 4\nprint(y)\n",
        "a": "y = 1\n",
    },
    "'f' stands for different things in two files": {
        "program": "import a\nfrom math import floor as f\nprint(f(2.5), a.f(2.5))\n",
        "a": "from math import ceil as f\n",
    },
    "'main' is not defined in this file, only in program.py (a.py, line 2)": {
        "program": "import a\ndef main() -> int:\n    return 1\nprint(a.f())\n",
        "a": "def f() -> int:\n    return main()\n",
    },
    "'y' is not defined in this file, only in a.py (program.py, line 3)": {
        "program": "import a\n\nprint(y)\n",
        "a": "y = 1\n",
    },
    "'C' is not defined in this file, only in b.py (a.py, line 3)": {
        "program": "import a\nimport b\nprint(a.f(b.C()))\n",
        "a": "from __future__ import annotations\n\ndef f(c: list['C']) -> int:\n    return 1\n",
        "b": "class C:\n    pass\n",
    },
    "must stand at the top level of the file": {
        "program": "try:\n    import a\nexcept ImportError:\n    pass\n",
        "a": "y = 1\n",
    },
}


def _merged(files: dict[str, str], directory: Path) -> MergedSource:
    for name, text in files.items():
        path = directory / f"{name}.py"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    program = directory / "program.py"
    merged = merge_local_modules(program, program.read_text())
    assert merged is not None
    return merged


def _run(path: Path) -> tuple[str, bool]:
    done = subprocess.run([sys.executable, str(path)], capture_output=True, text=True, timeout=30)
    return done.stdout, done.returncode == 0


@pytest.mark.parametrize("name", sorted(PROGRAMS))
def test_merged_text_runs_as_the_files_do(name: str, tmp_path: Path) -> None:
    """CPython prints the same for the files and for the merged text, and each line has an origin."""
    merged = _merged(PROGRAMS[name], tmp_path)
    alone = tmp_path / "alone"
    alone.mkdir()
    (alone / "merged.py").write_text(merged.source)
    assert _run(alone / "merged.py") == _run(tmp_path / "program.py"), merged.source
    assert len(merged.origins) == merged.source.count("\n")


@pytest.mark.parametrize("why", sorted(REFUSED))
def test_refuses_what_it_cannot_merge(why: str, tmp_path: Path) -> None:
    """The message says what is wrong and where."""
    with pytest.raises(UnsupportedFeatureError) as caught:
        _merged(REFUSED[why], tmp_path)
    assert why in str(caught.value)


def test_a_program_without_local_imports_stays_as_it_is(tmp_path: Path) -> None:
    """Only an import of a file beside the program starts a merge."""
    (tmp_path / "unused.py").write_text("x = 1\n")
    assert merge_local_modules(tmp_path / "program.py", "import math\nprint(math.pi)\n") is None


PROGRAM = {"program": "import a\n\nprint(a.f(3))\n", "a": "\n\ndef f(n: int) -> int:\n    return hash(n)\n"}


def test_the_pipeline_names_the_file_and_line(tmp_path: Path) -> None:
    """A refusal in an imported file gives the line of that file."""
    _merged(PROGRAM, tmp_path)
    config = PipelineConfig(target_language="c", build_mode=BuildMode.NONE)
    result = MultiGenPipeline(config=config).convert(tmp_path / "program.py", output_path=tmp_path / "out")
    assert not result.success
    assert "(line 4 of a.py)" in result.errors[0]


def test_other_backends_do_not_merge(tmp_path: Path) -> None:
    """The form is permitted for C only."""
    _merged(PROGRAMS["alias"], tmp_path)
    config = PipelineConfig(target_language="cpp", build_mode=BuildMode.NONE)
    result = MultiGenPipeline(config=config).convert(tmp_path / "program.py", output_path=tmp_path / "out")
    assert "class C" not in (result.generated_code or "")


def test_check_names_the_file_and_line(tmp_path: Path, capsys: pytest.CaptureFixture[str]) -> None:
    """`multigen check` reads the imported files too."""
    _merged(PROGRAM, tmp_path)
    assert MultiGenCLI().run(["check", "--profile", "c", "--format", "json", str(tmp_path / "program.py")]) == 1
    found = json.loads(capsys.readouterr().out)["files"][0]["diagnostics"]
    assert [(d["span"]["line"], Path(d["file"]).name) for d in found if d["severity"] == "error"] == [(4, "a.py")]
