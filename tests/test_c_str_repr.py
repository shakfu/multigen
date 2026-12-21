"""The C runtime's repr() of a str matches CPython's for every code point and quote choice."""

import shutil
import subprocess
import unicodedata
from pathlib import Path

import pytest

RUNTIME = Path(__file__).resolve().parents[1] / "src/multigen/backends/c/runtime"

HARNESS = r"""
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include "multigen_string_ops.h"

static void show(const char* s) {
    multigen_sb_t sb = {0};
    multigen_sb_str_repr(&sb, s);
    char* text = multigen_sb_finish(&sb);
    puts(text);
    free(text);
}

static size_t encode(uint32_t c, char* o) {
    if (c < 0x80) { o[0] = (char)c; return 1; }
    if (c < 0x800) { o[0] = (char)(0xC0 | c >> 6); o[1] = (char)(0x80 | (c & 0x3F)); return 2; }
    if (c < 0x10000) {
        o[0] = (char)(0xE0 | c >> 12); o[1] = (char)(0x80 | ((c >> 6) & 0x3F)); o[2] = (char)(0x80 | (c & 0x3F));
        return 3;
    }
    o[0] = (char)(0xF0 | c >> 18); o[1] = (char)(0x80 | ((c >> 12) & 0x3F));
    o[2] = (char)(0x80 | ((c >> 6) & 0x3F)); o[3] = (char)(0x80 | (c & 0x3F));
    return 4;
}

int main(int argc, char** argv) {
    for (int i = 1; i < argc; i++) show(argv[i]);
    for (uint32_t c = 1; c < 0x110000; c++) {
        if (c >= 0xD800 && c <= 0xDFFF) continue;
        char s[8] = {0};
        encode(c, s);
        show(s);
    }
    return 0;
}
"""

QUOTED = ["it's", 'say "hi"', "both ' and \"", "back\\slash", "tab\tand\nnewline", ""]


def _header_version() -> str:
    header = (RUNTIME / "multigen_unicode_case.h").read_text(encoding="ascii")
    return header.split('MGEN_UNICODE_VERSION "', 1)[1].split('"', 1)[0]


@pytest.mark.skipif(shutil.which("gcc") is None, reason="gcc not installed")
def test_str_repr_matches_cpython(tmp_path: Path) -> None:
    if _header_version() != unicodedata.unidata_version:
        pytest.skip(f"tables are Unicode {_header_version()}; this CPython has {unicodedata.unidata_version}")
    source = tmp_path / "repr.c"
    source.write_text(HARNESS)
    binary = tmp_path / "repr"
    sources = [
        RUNTIME / name for name in ("multigen_string_ops.c", "multigen_error_handling.c", "multigen_python_ops.c")
    ]
    subprocess.run(
        ["gcc", "-O1", f"-I{RUNTIME}", str(source), *map(str, sources), "-lm", "-o", str(binary)], check=True
    )
    got = subprocess.run([str(binary), *QUOTED], capture_output=True, check=True).stdout.decode("utf-8")
    code_points = [chr(c) for c in range(1, 0x110000) if not 0xD800 <= c <= 0xDFFF]
    want = [repr(s) for s in QUOTED + code_points]
    lines = got.split("\n")[:-1]
    assert len(lines) == len(want)
    mismatches = [(w, g) for w, g in zip(want, lines) if w != g]
    assert not mismatches, mismatches[:10]
