"""Python's recursion limit: each function that can be on the stack during a recursion counts its depth.

The call graph comes from the generated C. There a function value and an override are called through functions that name
every target, and the functions made for `==` and repr() are included. Other functions cost nothing.
The count is that of CPython 3.13. Two cases differ: a function outside the recursion that the deepest call calls, and
a generator expression, which CPython counts as a call.
"""

from __future__ import annotations

import re

SET_LIMIT = "mgen_setrecursionlimit"
GET_LIMIT = "mgen_getrecursionlimit"

_FUNCTION = re.compile(r"^(?:static |inline )*[A-Za-z_][\w ]*[ *]+(\w+)\([^;{}]*\)\s*\{\n(.*?)^\}", re.M | re.S)
_NAME = re.compile(r"\b[A-Za-z_]\w*\b")
_BLOCK = re.compile(r"^#define i_type (\w+)\n(?:#define .*\n)+", re.M)
_NOT_CALLS = ("mgen_destroy_", "mgen_traverse_")  # They pass each other to the runtime, which keeps its own stack.
# Functions without a counterpart in Python.
_UNCOUNTED = re.compile(r"\w+__any|mgen_fnv?_\w+|mgen_Statics\w*|mgen_repr_\w+|make_\w+")


def _reaching_a_cycle(calls: dict[str, set[str]]) -> set[str]:
    """Return the functions from which a call chain leads to a function that can call itself."""
    left = {name: set(called) for name, called in calls.items()}
    while done := {name for name, called in left.items() if not called}:
        left = {name: called - done for name, called in left.items() if name not in done}
    return set(left)


def count_calls(code: str, runs_python_main: bool) -> str:
    """Return the module's C with a depth count in each function that can be on the stack during a recursion.

    Args:
        code: The generated C.
        runs_python_main: C's main() is the function main() of the program, which the module's code calls.
    """
    bodies = {m[1]: m[2] for m in _FUNCTION.finditer(code) if not m[1].startswith(_NOT_CALLS)}
    names = {name: set(_NAME.findall(body)) for name, body in bodies.items()}
    for block in _BLOCK.finditer(code):
        # A container's functions call those that compare and hash its elements.
        if used := set(_NAME.findall(block[0])) & set(bodies):
            for found in names.values():
                if any(n.startswith(f"{block[1]}_") for n in found):
                    found |= used
    counted = _reaching_a_cycle({name: found & set(bodies) for name, found in names.items()})
    deep = SET_LIMIT in code
    macro = "MGEN_DEEP_CALL" if deep else "MGEN_CALL"

    def begin(match: re.Match[str]) -> str:
        name = match[1]
        if name not in counted or _UNCOUNTED.fullmatch(name):
            return match[0]
        # repr() of a dataclass is two calls in CPython.
        weight = 2 if name.startswith("mgen_shown_") or (name == "main" and runs_python_main) else 1
        at = match.start(2) - match.start()
        return f"{match[0][:at]}    {macro}({weight});\n{match[0][at:]}"

    code = _FUNCTION.sub(begin, code)
    if not deep:
        return code
    # Only in main() does C return 0 at the end.
    code = re.sub(
        r"^int main\(([^()]*)\) \{\n(.*?)^\}",
        lambda m: f"static int mgen_main({m[1]}) {{\n{m[2]}    return 0;\n}}",
        code,
        flags=re.M | re.S,
    )
    given = "argc, argv" if "static int mgen_main(void)" not in code else ""
    code = re.sub(r"^int main\(.*\);\n", "", code, flags=re.M)
    return (
        f"{code}\nstatic int mgen_start(int argc, char** argv) {{\n    (void)argc;\n    (void)argv;\n"
        f"    return mgen_main({given});\n}}\n\n"
        "int main(int argc, char** argv) {\n    return mgen_run_deep(mgen_start, argc, argv);\n}\n"
    )
