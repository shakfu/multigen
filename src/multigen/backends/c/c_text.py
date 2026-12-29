"""The text of C string literals."""

from __future__ import annotations

from ..converter_utils import escape_string_for_c_family

NUL = "\\300\\200"  # C ends a string at a 0 byte, so U+0000 has the two bytes that UTF-8 never uses.


def c_text(text: str) -> str:
    """Escape a str for a C string literal."""
    return NUL.join(map(escape_string_for_c_family, text.split("\0")))


def c_size(text: str) -> int:
    """Return the number of bytes that a str has in C."""
    return len(text.encode()) + text.count("\0")
