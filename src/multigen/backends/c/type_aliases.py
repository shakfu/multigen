"""Type aliases: `Point = tuple[int, int]`, `Name: TypeAlias = str` and `type Pair = tuple[Name, int]`.

Each annotation that names an alias gets the type itself, before any other pass reads the annotations.
"""

from __future__ import annotations

import ast
import copy

from .inheritance import refusal
from .type_guesses import parse, parts

_GENERIC = {"list", "dict", "set", "frozenset", "tuple", "defaultdict", "deque", "Counter", "Callable", "Optional"}
_GENERIC |= {"Union", "List", "Dict", "Set", "Tuple", "DefaultDict", "Deque", "Iterator", "Iterable", "Generator"}
_GENERIC |= {"Sequence", "Mapping", "MutableMapping", "MutableSequence", "Type", "type", "Literal", "Final"}
_PLAIN = {"int", "float", "bool", "str", "object"}
_OLD_NAMES = {"List": "list", "Dict": "dict", "Set": "set", "Tuple": "tuple"}  # Those of typing.
_STATEMENT = getattr(ast, "TypeAlias", None)  # Python 3.12


class _Aliases(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self._classes = {s.name for s in tree.body if isinstance(s, ast.ClassDef)}
        self._annotations = [a for n in ast.walk(tree) for a in _annotations(n)]
        self._named = {name for a in self._annotations for name in _names(a)}
        self._types: dict[str, ast.expr] = {}
        self._open: list[str] = []
        bound = [n.id for n in ast.walk(tree) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)]
        bound += [n.arg for n in ast.walk(tree) if isinstance(n, ast.arg)]
        for stmt in list(tree.body):
            found = self._alias(stmt)
            if found is None or bound.count(found[0]) > 1:
                continue
            self._types[found[0]] = found[1]
            self._named |= set(_names(found[1]))
            tree.body.remove(stmt)

    def _alias(self, stmt: ast.stmt) -> tuple[str, ast.expr] | None:
        """Return the name and the type of a statement that defines an alias."""
        if _STATEMENT is not None and isinstance(stmt, _STATEMENT):
            if stmt.type_params:
                raise refusal(stmt, f"{ast.unparse(stmt)}: an alias with type parameters is not supported")
            return stmt.name.id, stmt.value
        if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name) and stmt.value is not None:
            return (stmt.target.id, stmt.value) if parts(stmt.annotation)[0] == "TypeAlias" else None
        if not isinstance(stmt, ast.Assign) or len(stmt.targets) != 1 or not isinstance(stmt.targets[0], ast.Name):
            return None
        name = stmt.targets[0].id
        return (name, stmt.value) if self._is_type(stmt.value, name) else None

    def _is_type(self, value: ast.expr, name: str) -> bool:
        if isinstance(value, ast.Subscript):
            return ast.unparse(value.value).split(".")[-1] in _GENERIC
        if isinstance(value, ast.BinOp) and isinstance(value.op, ast.BitOr):
            return any(isinstance(s, ast.Constant) and s.value is None for s in (value.left, value.right)) or all(
                self._is_type(side, name) for side in (value.left, value.right)
            )
        known = isinstance(value, ast.Name) and value.id in self._classes | _PLAIN | _GENERIC | set(self._types)
        return known and name in self._named

    def replace(self, tree: ast.Module) -> None:
        """Write the type for each alias."""
        for node in ast.walk(tree):
            if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
                node.annotation = self.visit(node.annotation)
            elif isinstance(node, ast.FunctionDef) and node.returns is not None:
                node.returns = self.visit(node.returns)
        _Values(self._types, self).visit(tree)

    def visit_Constant(self, node: ast.Constant) -> ast.expr:
        if isinstance(node.value, str) and any(name in self._types for name in _names(node)):
            made: ast.expr = self.visit(parse(node.value))
            return ast.copy_location(made, node)
        return node

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id not in self._types:
            if node.id not in self._classes:
                node.id = _OLD_NAMES.get(node.id, node.id)
            return node
        if node.id in self._open:
            raise refusal(node, f"the type alias '{node.id}' refers to itself")
        self._open.append(node.id)
        made: ast.expr = self.visit(copy.deepcopy(self._types[node.id]))
        self._open.pop()
        return ast.copy_location(made, node)


class _Values(ast.NodeTransformer):
    """Writes the class for an alias of one outside annotations, as in `isinstance(x, Name)`."""

    def __init__(self, types: dict[str, ast.expr], aliases: _Aliases) -> None:
        self._types = types
        self._aliases = aliases

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id not in self._types:
            return node
        made: ast.expr = self._aliases.visit(ast.copy_location(ast.Name(node.id, ast.Load()), node))
        if not isinstance(made, ast.Name):
            raise refusal(node, f"the type alias '{node.id}' is used as a value")
        return made

    def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
        # `defaultdict[Point, int](int)` names types outside an annotation.
        if ast.unparse(node.value).split(".")[-1] in _GENERIC:
            return self._aliases.visit(node)  # type: ignore[no-any-return]
        self.generic_visit(node)
        return node


def _annotations(node: ast.AST) -> list[ast.expr]:
    found = node.returns if isinstance(node, ast.FunctionDef) else None
    if isinstance(node, (ast.arg, ast.AnnAssign)):
        found = node.annotation
    return [found] if found is not None else []


def _names(annotation: ast.expr) -> list[str]:
    """Return the names in an annotation, within quotes too."""
    found: list[str] = []
    for node in ast.walk(annotation):
        if isinstance(node, ast.Name):
            found.append(node.id)
        elif isinstance(node, ast.Constant) and isinstance(node.value, str):
            try:
                found += _names(parse(node.value))
            except SyntaxError:  # A string of a Literal.
                continue
    return found


def rewrite_type_aliases(tree: ast.Module) -> None:
    """Replace the aliases of a module by their types, and remove their definitions."""
    aliases = _Aliases(tree)
    aliases.replace(tree)
