"""Decide which expressions have effects, so the converter orders only operands whose order shows.

Evaluating an expression has effects if it may print, change an object or call something that does.
A function is assumed effect-free until its body, or a function it calls, shows otherwise.
Which of two exceptions is raised first is not tracked: `f(1 // 0, xs[9])` may raise either.
"""

from __future__ import annotations

import ast
from collections.abc import Callable, Iterator

from .module_state import STATICS_CLASS
from .string_methods import RESULTS

# Builtins that only compute a value. A module function of the same name replaces them.
_PURE_BUILTINS = frozenset(
    {
        "abs",
        "all",
        "any",
        "bool",
        "chr",
        "float",
        "int",
        "len",
        "max",
        "min",
        "ord",
        "range",
        "repr",
        "round",
        "set",
        "sorted",
        "str",
        "sum",
    }
)
_PURE_STR_METHODS = frozenset({*RESULTS, "join"})
_PURE_CONTAINER_METHODS = frozenset(
    {
        "copy",
        "difference",
        "get",
        "intersection",
        "isdisjoint",
        "issubset",
        "issuperset",
        "items",
        "keys",
        "symmetric_difference",
        "union",
        "values",
    }
)
_PURE_MODULES = frozenset({"math"})


class EffectAnalysis:
    """The effect-free functions, methods and constructors of one module."""

    def __init__(self, module: ast.Module, output: bool = True) -> None:
        """Find the module's effect-free callables; without `output`, printing is no effect."""
        self._pure_builtins = _PURE_BUILTINS if output else _PURE_BUILTINS | {"print"}
        self._functions = {s.name: s for s in module.body if isinstance(s, ast.FunctionDef)}
        # The constructor of mgen_statics runs the module's statements, and nothing calls it but main().
        self._classes = {s.name: s for s in module.body if isinstance(s, ast.ClassDef) and s.name != STATICS_CLASS}
        # Methods are looked up by name alone, so a name is effect-free only if every class's method is.
        self._methods: dict[str, list[ast.FunctionDef]] = {}
        for cls in self._classes.values():
            for item in cls.body:
                if isinstance(item, ast.FunctionDef):
                    self._methods.setdefault(item.name, []).append(item)
        self._pure_modules = {
            alias.asname or alias.name
            for stmt in module.body
            if isinstance(stmt, ast.Import)
            for alias in stmt.names
            if alias.name in _PURE_MODULES
        }
        self._impure: set[str] = set()
        changed = True
        while changed:
            changed = False
            for key, func in self._callables():
                if key not in self._impure and self._body_has_effects(func):
                    self._impure.add(key)
                    changed = True

    def in_expression(self, expr: ast.expr, is_str: Callable[[ast.expr], bool]) -> bool:
        """Report whether evaluating expr may have effects; `is_str` tells whether an expression is a str."""
        return any(
            isinstance(n, ast.NamedExpr) or (isinstance(n, ast.Call) and self._call_has_effects(n, is_str))
            for n in ast.walk(expr)
        )

    def of_call(self, call: ast.Call, is_str: Callable[[ast.expr], bool]) -> bool:
        """As in_expression, for a call without its operands."""
        return self._call_has_effects(call, is_str)

    def is_method(self, name: str) -> bool:
        """Report whether a class of the module defines a method of this name."""
        return name in self._methods

    def is_defined(self, call: ast.Call) -> bool:
        """Report whether a call names a function, class or method of the module."""
        func = call.func
        if isinstance(func, ast.Attribute):
            return self.is_method(func.attr)
        return isinstance(func, ast.Name) and func.id in {*self._functions, *self._classes}

    def _callables(self) -> Iterator[tuple[str, ast.FunctionDef]]:
        yield from self._functions.items()
        for name, methods in self._methods.items():
            for method in methods:
                yield f".{name}", method

    def _body_has_effects(self, func: ast.FunctionDef) -> bool:
        params = {a.arg for a in func.args.args}
        for node in (n for stmt in func.body for n in ast.walk(stmt)):
            if isinstance(node, (ast.With, ast.Global, ast.Nonlocal, ast.Delete)):
                return True
            if isinstance(node, (ast.Attribute, ast.Subscript)) and isinstance(node.ctx, ast.Store):
                own = isinstance(node, ast.Attribute) and isinstance(node.value, ast.Name) and node.value.id == "self"
                if not (own and func.name == "__init__"):
                    return True
            if isinstance(node, ast.AugAssign) and isinstance(node.target, ast.Name) and node.target.id in params:
                return True  # `xs += ys` extends the caller's list.
            if isinstance(node, ast.Call) and self._call_has_effects(node, None):
                return True
        return False

    def _call_has_effects(self, call: ast.Call, is_str: Callable[[ast.expr], bool] | None) -> bool:
        func = call.func
        if isinstance(func, ast.Name):
            if func.id.startswith("mgen_"):
                return False  # Generated classes and helpers only build, read or compare a value.
            if func.id in self._classes:
                return ".__init__" in self._impure
            if func.id in self._functions:
                return func.id in self._impure
            return func.id not in self._pure_builtins
        if not isinstance(func, ast.Attribute):
            return True
        if isinstance(func.value, ast.Name) and func.value.id in self._pure_modules:
            return False
        if func.attr in self._methods:
            return f".{func.attr}" in self._impure
        # Without the receiver's type, these names belong to str and the containers only, whose methods change nothing.
        if func.attr in _PURE_STR_METHODS | _PURE_CONTAINER_METHODS:
            return False
        return is_str is None or not is_str(func.value)
