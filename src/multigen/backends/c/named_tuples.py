"""Translate NamedTuple classes for the C backend.

Each becomes a frozen, ordered dataclass, so its instances are shared, counted and freed as any other's.
A struct held by value would need no allocation, but nothing could free what its fields hold, and no
container could own one. `OptionalValues` translates what a dataclass lacks: reads by position, `_replace()`
and `_asdict()`.
"""

from __future__ import annotations

import ast

from .inheritance import refusal
from .short_forms import is_plain

# Methods that would replace those of tuple, which the backend uses without a call.
_TUPLE_METHODS = frozenset(
    f"__{name}__" for name in ("len iter getitem contains bool hash eq ne lt le gt ge init new").split()
)


def _is_named_tuple(node: ast.AST) -> bool:
    return isinstance(node, ast.ClassDef) and any(ast.unparse(b).split(".")[-1] == "NamedTuple" for b in node.bases)


def _check(node: ast.ClassDef) -> None:
    """Refuse a class that Python rejects, or that is more than a tuple with names and methods."""
    if len(node.bases) > 1:
        raise refusal(node, f"'{node.name}' inherits from NamedTuple and another class")
    fields = [s for s in node.body if isinstance(s, ast.AnnAssign)]
    if not fields:
        raise refusal(node, f"the NamedTuple '{node.name}' has no fields")
    for field in fields:
        name = ast.unparse(field.target)
        if name.startswith("_"):
            raise refusal(
                field, f"the field '{name}' of a NamedTuple starts with an underscore: Python raises ValueError"
            )
        if field.value is not None and not is_plain(field.value):
            raise refusal(
                field,
                f"{ast.unparse(field)}: every '{node.name}' would share the one default object; use a constant",
            )
    for stmt in node.body:
        if isinstance(stmt, ast.FunctionDef) and stmt.name in _TUPLE_METHODS:
            raise refusal(stmt, f"'{node.name}' defines {stmt.name}(), which is not supported in a NamedTuple")


class _FieldNames(ast.NodeTransformer):
    """Replaces `P._fields` by the names."""

    def __init__(self, fields: dict[str, list[str]]) -> None:
        self._fields = fields

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        self.generic_visit(node)
        if node.attr != "_fields" or not isinstance(node.value, ast.Name) or node.value.id not in self._fields:
            return node
        names: list[ast.expr] = [ast.Constant(f) for f in self._fields[node.value.id]]
        return ast.fix_missing_locations(ast.copy_location(ast.Tuple(names, ast.Load()), node))


def rewrite_named_tuples(tree: ast.Module) -> set[str]:
    """Rewrite the module's NamedTuple classes in place, and return their names."""
    fields: dict[str, list[str]] = {}
    for node in ast.walk(tree):
        if not isinstance(node, ast.ClassDef) or not _is_named_tuple(node):
            continue
        _check(node)
        fields[node.name] = [ast.unparse(s.target) for s in node.body if isinstance(s, ast.AnnAssign)]
        options = [ast.keyword(name, ast.Constant(True)) for name in ("frozen", "order")]
        made = ast.Call(ast.Name("dataclass", ast.Load()), [], options)
        node.bases = []
        node.decorator_list.append(ast.fix_missing_locations(ast.copy_location(made, node)))
    for node in ast.walk(tree):
        if isinstance(node, ast.ClassDef) and (
            base := next((b for b in map(ast.unparse, node.bases) if b in fields), "")
        ):
            raise refusal(node, f"'{node.name}' inherits from the NamedTuple '{base}'")
    if fields:
        _FieldNames(fields).visit(tree)
    return set(fields)
