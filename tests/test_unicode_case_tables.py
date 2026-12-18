"""The C runtime's case tables are current for this CPython's Unicode version."""

import importlib.util
import re
import unicodedata
from pathlib import Path
from types import ModuleType

import pytest

ROOT = Path(__file__).resolve().parents[1]
HEADER = ROOT / "src/multigen/backends/c/runtime/multigen_unicode_case.h"


def _generator() -> ModuleType:
    spec = importlib.util.spec_from_file_location(
        "generate_c_unicode_case", ROOT / "scripts/generate_c_unicode_case.py"
    )
    assert spec and spec.loader
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_case_tables_match_generator() -> None:
    """Regenerate with `make unicode-tables` when this fails."""
    header = HEADER.read_text(encoding="ascii")
    version = re.search(r'MGEN_UNICODE_VERSION "([^"]+)"', header)
    assert version, "header has no Unicode version"
    if version.group(1) != unicodedata.unidata_version:
        pytest.skip(f"tables are Unicode {version.group(1)}; this CPython has {unicodedata.unidata_version}")
    assert _generator().generate() == header
