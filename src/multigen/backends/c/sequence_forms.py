"""Forms of str and list operations that are rewritten as other Python before the conversion."""

from __future__ import annotations

import ast

_PARTITIONS = {
    "partition": """
def mgen_partition(s: str, sep: str) -> tuple[str, str, str]:
    if not sep:
        raise ValueError("empty separator")
    at = s.find(sep)
    if at < 0:
        return s, "", ""
    return s[:at], sep, s[at + len(sep):]
""",
    "rpartition": """
def mgen_rpartition(s: str, sep: str) -> tuple[str, str, str]:
    if not sep:
        raise ValueError("empty separator")
    at = s.rfind(sep)
    if at < 0:
        return "", "", s
    return s[:at], sep, s[at + len(sep):]
""",
}
_KEYWORDS = {"split": ("sep", "maxsplit"), "rsplit": ("sep", "maxsplit"), "splitlines": ("keepends",)}


class _Sequences(ast.NodeTransformer):
    def __init__(self, methods: set[str]) -> None:
        self._methods = methods  # Those that the module's classes define.
        self.used: set[str] = set()

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        func = node.func
        if not isinstance(func, ast.Attribute) or func.attr in self._methods:
            return node
        if func.attr in _PARTITIONS and len(node.args) == 1 and not node.keywords:
            self.used.add(func.attr)
            return ast.copy_location(
                ast.Call(
                    ast.copy_location(ast.Name(f"mgen_{func.attr}", ast.Load()), func), [func.value, *node.args], []
                ),
                node,
            )
        if func.attr in ("startswith", "endswith") and len(node.args) == 1 and isinstance(node.args[0], ast.Tuple):
            simple = isinstance(func.value, ast.Name) and all(isinstance(e, ast.Constant) for e in node.args[0].elts)
            if simple and node.args[0].elts:
                tests: list[ast.expr] = [ast.Call(func, [e], []) for e in node.args[0].elts]
                whole = tests[0] if len(tests) == 1 else ast.BoolOp(ast.Or(), tests)
                return ast.fix_missing_locations(ast.copy_location(whole, node))
        if func.attr in _KEYWORDS and node.keywords:
            self._place_keywords(node, _KEYWORDS[func.attr])
        return node

    @staticmethod
    def _place_keywords(node: ast.Call, names: tuple[str, ...]) -> None:
        """Give the keyword arguments their positions; `split(maxsplit=1)` passes None for sep."""
        given = {k.arg: k.value for k in node.keywords}
        wanted = names[len(node.args) :]
        if not given.keys() <= set(wanted):
            return
        last = max(wanted.index(k) for k in given if k)
        empty = ast.copy_location(ast.Constant(None), node)
        node.args += [given.get(name, empty) for name in wanted[: last + 1]]
        node.keywords = []


def rewrite_sequences(tree: ast.Module) -> None:
    """Rewrite the module in place."""
    methods = {
        f.name for c in tree.body if isinstance(c, ast.ClassDef) for f in c.body if isinstance(f, ast.FunctionDef)
    }
    rewriter = _Sequences(methods)
    rewriter.visit(tree)
    for name in sorted(rewriter.used):
        tree.body += ast.parse(_PARTITIONS[name]).body
