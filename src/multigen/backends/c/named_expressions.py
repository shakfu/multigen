"""`name := value`: which names it binds, and the places where the C backend refuses it."""

from __future__ import annotations

import ast
from collections.abc import Callable, Iterable, Iterator
from functools import wraps
from typing import TYPE_CHECKING, Any, TypeVar

from .inheritance import refusal

if TYPE_CHECKING:
    from .converter import MultiGenPythonToCConverter

_COMPREHENSIONS = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
_Result = TypeVar("_Result")


def assigned_names(nodes: Iterable[ast.AST]) -> set[str]:
    """Return the names that `:=` binds in some nodes."""
    named = (n.target for node in nodes for n in ast.walk(node) if isinstance(n, ast.NamedExpr))
    return {target.id for target in named if isinstance(target, ast.Name)}


def always_run(node: ast.AST) -> Iterator[ast.NamedExpr]:
    """Yield each `:=` that runs whenever `node` does, an inner one before the one around it."""
    children: list[ast.AST] = list(ast.iter_child_nodes(node))
    if isinstance(node, (*_COMPREHENSIONS, ast.Lambda)):
        return
    if isinstance(node, ast.BoolOp) and not hasattr(node, "bound"):
        children = [node.values[0]]
    elif isinstance(node, ast.IfExp):
        children = [node.test]
    for child in children:
        yield from always_run(child)
    if isinstance(node, ast.NamedExpr):
        yield node


def own_named(node: ast.AST) -> Iterator[ast.NamedExpr]:
    """Yield each `:=` of an expression, an inner one first, without those in its comprehensions."""
    if isinstance(node, _COMPREHENSIONS):
        return
    for child in ast.iter_child_nodes(node):
        yield from own_named(child)
    if isinstance(node, ast.NamedExpr):
        yield node


def typed_as_target(
    method: Callable[[MultiGenPythonToCConverter, Any], _Result],
) -> Callable[[MultiGenPythonToCConverter, Any], _Result]:
    """Give a query about an expression's type the target of a declared `:=`, or the method call an operator makes."""

    @wraps(method)
    def query(self: MultiGenPythonToCConverter, expr: ast.expr) -> _Result:
        while isinstance(expr, ast.NamedExpr):
            target: ast.expr = expr.target
            declared = not isinstance(target, ast.Name) or target.id in self.variable_context
            expr = target if declared else expr.value
        if (called := self._class_operators.call(expr)) is not None:
            expr = called
        return method(self, expr)

    return query


def _root(expr: ast.expr) -> str:
    while isinstance(expr, (ast.Attribute, ast.Subscript)):
        expr = expr.value
    return expr.id if isinstance(expr, ast.Name) else ""


def check_named(tree: ast.Module) -> None:
    """Refuse a `:=` that Python does not compile, and one that rebinds a name its statement has yet to use."""
    if not any(isinstance(n, ast.NamedExpr) for n in ast.walk(tree)):
        return
    for node in ast.walk(tree):
        if isinstance(node, _COMPREHENSIONS):
            parts = [g.iter for g in node.generators]
            targets = {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}
            if any(map(assigned_names, map(lambda n: [n], parts))) or assigned_names([node]) & targets:
                raise refusal(node, f"{ast.unparse(node)}: Python does not accept this `:=` in a comprehension")
        elif isinstance(node, ast.Lambda) and assigned_names([node]):
            raise refusal(node, "`:=` in a lambda is not supported")
        elif isinstance(node, ast.ClassDef) and assigned_names(
            s for s in node.body if not isinstance(s, ast.FunctionDef)
        ):
            raise refusal(node, "`:=` in the body of a class is not supported")
        elif isinstance(node, ast.FunctionDef) and assigned_names([node.args]):
            raise refusal(node, "`:=` in a default value is not supported")
        used: set[str] = set()
        inside: list[ast.expr] = []
        if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute):
            used, inside = {_root(node.func)}, [*node.args, *(k.value for k in node.keywords)]
        elif isinstance(node, ast.AugAssign):
            used, inside = {n.id for n in ast.walk(node.target) if isinstance(n, ast.Name)}, [node.value]
        elif isinstance(node, ast.Assign):
            places = [t for t in node.targets if not isinstance(t, ast.Name)]
            used, inside = {n.id for t in places for n in ast.walk(t) if isinstance(n, ast.Name)}, [node.value]
        if again := sorted(used & assigned_names(inside)):
            raise refusal(node, f"`:=` binds '{again[0]}', which the same statement uses: bind it in its own statement")
