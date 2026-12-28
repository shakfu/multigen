"""Translate reversed(), whose iterator reads its list from the end as the list changes.

A `for` loop over a list runs an index down over the list itself. Every other use reads the iterator at once,
so it becomes `xs[::-1]`, or a range() that counts the other way. A reversed() that is kept is refused.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Iterable

from ..errors import SourceLocation, UnsupportedFeatureError
from .effects import EffectAnalysis
from .tuple_values import called

_READERS = frozenset({"list", "tuple", "set", "sorted", "sum", "min", "max", "any", "all", "enumerate", "zip"})
_READING_METHODS = frozenset(
    {"join", "extend", "update", "union", "intersection", "difference", "symmetric_difference"}
    | {"intersection_update", "difference_update", "symmetric_difference_update"}
    | {"issubset", "issuperset", "isdisjoint"}
)
# List methods that move or replace elements a reversed() has yet to read; append and extend do not.
_MOVES = frozenset({"pop", "remove", "insert", "clear", "sort", "reverse"})


def _refusal(node: ast.expr, why: str) -> UnsupportedFeatureError:
    return UnsupportedFeatureError(f"{ast.unparse(node)} {why}", SourceLocation.from_ast_node(node))


class Reversed:
    """The reversed() calls of one module."""

    def __init__(self, tree: ast.Module) -> None:
        """Refuse a call that is kept, or whose list may change while a copy of it is read."""
        self._active = "reversed" not in {
            n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))
        } and any(called(n) == "reversed" for n in ast.walk(tree) if isinstance(n, ast.expr))
        if not self._active:
            return
        self._effects = EffectAnalysis(tree)
        self._changes = EffectAnalysis(tree, output=False)
        read: set[int] = set()
        for node in ast.walk(tree):
            readers: list[ast.expr] = []
            if isinstance(node, ast.For):
                readers = [node.iter]
                self._check_copies(self._zipped(node.iter), node.body)
            elif isinstance(node, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
                readers = [g.iter for g in node.generators]
                parts = [node.key, node.value] if isinstance(node, ast.DictComp) else [node.elt]
                parts += [test for g in node.generators for test in g.ifs]
                copies = [part for r in readers for part in (r, *(r.args if isinstance(r, ast.Call) else []))]
                self._check_copies(copies, parts)
            elif isinstance(node, (ast.AugAssign, ast.YieldFrom)):
                readers = [node.value]
            elif isinstance(node, ast.Compare):
                readers = [c for op, c in zip(node.ops, node.comparators) if isinstance(op, (ast.In, ast.NotIn))]
            elif isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute):
                readers = node.args if node.func.attr in _READING_METHODS else []
            elif isinstance(node, ast.Call):
                readers = node.args if called(node) in _READERS else []
            read.update(map(id, readers))
        for node in ast.walk(tree):
            if isinstance(node, ast.Call) and called(node) == "reversed":
                if len(node.args) != 1 or node.keywords:
                    raise _refusal(node, "is not supported: reversed() takes one argument")
                if id(node) not in read:
                    shown = ast.unparse(node)
                    raise _refusal(node, f"is only supported where it is read at once; use list({shown})")

    @staticmethod
    def _zipped(source: ast.expr) -> list[ast.expr]:
        """Return what a loop's zip() reads: the loop holds those in lists of its own."""
        if isinstance(source, ast.Call) and called(source) == "enumerate" and source.args:
            source = source.args[0]
        return source.args if isinstance(source, ast.Call) and called(source) == "zip" else []

    def _check_copies(self, sources: list[ast.expr], body: Iterable[ast.AST]) -> None:
        """Refuse to read a copy of a list that the code run between two reads may change."""
        copied = [s for s in sources if isinstance(s, ast.Call) and called(s) == "reversed" and s.args]
        copied = [s for s in copied if called(s.args[0]) != "range"]
        if copied and any(self._may_move(node) for top in body for node in ast.walk(top)):
            shown = ast.unparse(copied[0])
            raise _refusal(copied[0], f"is not supported where its list may change; use list({shown})")

    def _may_move(self, node: ast.AST) -> bool:
        if isinstance(node, ast.Subscript):
            return not isinstance(node.ctx, ast.Load)
        if not isinstance(node, ast.Call):
            return False
        if isinstance(node.func, ast.Attribute) and not self._changes.is_method(node.func.attr):
            return node.func.attr in _MOVES or hasattr(node, "splice")
        return self._changes.is_defined(node) and self._changes.of_call(node, lambda _: False)

    def rewrite(self, tree: ast.Module) -> None:
        """Replace every call, in place."""
        if not self._active:
            return
        for node in ast.walk(tree):
            if isinstance(node, ast.For) and isinstance(node.iter, ast.Call) and called(node.iter) == "reversed":
                source = node.iter.args[0]
                if called(source) != "range":
                    setattr(node, "backwards", True)  # noqa: B010
                    node.iter = source
        _Copies(self._effects).visit(tree)


class _Copies(ast.NodeTransformer):
    """Rewrite reversed(x) as `x[::-1]`, and reversed(range(...)) as the range that counts the other way."""

    def __init__(self, effects: EffectAnalysis) -> None:
        self._effects = effects

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if called(node) != "reversed":
            return node
        source = node.args[0]
        if isinstance(source, ast.Call) and called(source) == "range":
            made: ast.expr = self._range(node, source)
        else:
            made = ast.Subscript(source, ast.Slice(None, None, ast.Constant(-1)), ast.Load())
        setattr(made, "shown", node)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def _range(self, call: ast.Call, source: ast.Call) -> ast.Call:
        given = source.args
        if not 1 <= len(given) <= 3 or source.keywords:
            raise _refusal(call, "is not supported: range() takes one to three arguments")
        start, stop = (ast.Constant(0), given[0]) if len(given) == 1 else (given[0], given[1])
        if len(given) < 3:
            if all(self._effects.in_expression(n, lambda _: False) for n in (start, stop)):
                raise _refusal(call, "evaluates its bounds in another order: bind them to variables first")
            return ast.Call(source.func, [_plus(stop, -1), _plus(start, -1), ast.Constant(-1)], [])
        step = given[2].operand if isinstance(given[2], ast.UnaryOp) else given[2]
        negative = isinstance(given[2], ast.UnaryOp) and isinstance(given[2].op, ast.USub)
        value = step.value if isinstance(step, ast.Constant) else None
        if type(value) is not int or value == 0 or (isinstance(given[2], ast.UnaryOp) and not negative):
            raise _refusal(call, "is only supported with a constant step other than 0")
        if any(isinstance(n, ast.Call) and called(n) != "len" for part in (start, stop) for n in ast.walk(part)):
            raise _refusal(call, "uses its bounds twice: bind them to variables first")
        by = -value if negative else value
        toward = 1 if by > 0 else -1
        # The last value is start + (stop - start - toward) // by * by.
        span = _plus(ast.BinOp(stop, ast.Sub(), start), -toward)
        steps = ast.BinOp(span, ast.FloorDiv(), ast.Constant(by))
        last = ast.BinOp(copy.deepcopy(start), ast.Add(), ast.BinOp(steps, ast.Mult(), ast.Constant(by)))
        return ast.Call(source.func, [last, _plus(start, -toward), ast.Constant(-by)], [])


def _plus(expr: ast.expr, n: int) -> ast.expr:
    """Return expr + n, for n of 1 or -1."""
    if isinstance(expr, ast.Constant) and type(expr.value) is int:
        return ast.Constant(expr.value + n)
    return ast.BinOp(expr, ast.Add() if n > 0 else ast.Sub(), ast.Constant(1))
