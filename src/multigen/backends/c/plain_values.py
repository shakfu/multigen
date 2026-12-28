"""Find the expressions that surely hold no instance of a class, before the types are known.

A class with an `__add__` that prints would otherwise make every `n + 1` of the module an expression with effects.
A name or field is plain until one of its annotations or values shows otherwise.
"""

from __future__ import annotations

import ast
from typing import Union

from .tuple_values import PREFIX, called

_PLAIN_TYPES = frozenset({"int", "float", "bool", "str", "list", "dict", "set", "tuple", "None", "Optional"})
_SCALAR_RESULTS = frozenset({"bool", "chr", "float", "int", "len", "ord", "range", "repr", "str"})
# These return an argument, an element of one, or a value computed from them.
_FROM_ARGUMENTS = frozenset(
    {"abs", "dict", "enumerate", "list", "max", "min", "reversed", "round", "set", "sorted", "sum", "zip"}
)
_BUILTIN_RESULTS = _SCALAR_RESULTS | {"dict", "enumerate", "list", "set", "sorted", "zip"}
_Scope = Union[ast.FunctionDef, ast.Module]
_Key = tuple[int, str]  # A scope and a name in it, or 0 and a field.


class PlainValues:
    """The names and fields of a module that hold numbers, texts and containers of them only."""

    def __init__(self, module: ast.Module) -> None:
        self._module = module
        self._scopes: dict[int, _Scope] = {}
        self._returns: dict[str, list[ast.expr | None]] = {}
        self._classes = {s.name for s in module.body if isinstance(s, ast.ClassDef)}
        self._annotated: dict[_Key, list[ast.expr | None]] = {}
        self._values: dict[_Key, list[ast.expr]] = {}
        self._sorted: dict[int, ast.expr] = {}
        self._iterated: set[int] = set()
        self._loops: dict[_Key, list[ast.expr]] = {}  # What the loops that bind a name run over.
        self._other: set[_Key] = set()  # What holds, or may hold, an instance.
        self._read(module, module)
        keys = {*self._annotated, *self._values}
        while found := {key for key in keys - self._other if not self._is_plain_key(key)}:
            self._other |= found

    def _read(self, node: ast.AST, scope: _Scope) -> None:
        for child in ast.iter_child_nodes(node):
            self._scopes[id(child)] = scope
            inner = child if isinstance(child, ast.FunctionDef) else scope
            if isinstance(child, ast.FunctionDef):
                name = f".{child.name}" if isinstance(node, ast.ClassDef) else child.name
                self._returns.setdefault(name, []).append(child.returns)
                for arg in [*child.args.posonlyargs, *child.args.args, *child.args.kwonlyargs]:
                    self._annotated.setdefault((id(child), arg.arg), []).append(arg.annotation)
            elif isinstance(child, ast.AnnAssign):
                key = (
                    (0, ast.unparse(child.target)) if isinstance(node, ast.ClassDef) else self._key(child.target, scope)
                )
                self._annotated.setdefault(key, []).append(child.annotation)
            elif isinstance(child, ast.Assign):
                for target in child.targets:
                    self._store(target, child.value, scope)
            elif isinstance(child, (ast.AugAssign, ast.NamedExpr)):
                self._store(child.target, child.value, scope)
            elif isinstance(child, (ast.For, ast.comprehension)):
                if isinstance(child.target, ast.Name):
                    source = self._sorted.get(id(child.iter), child.iter)
                    self._iterated.add(id(child.iter))
                    self._loops.setdefault((id(scope), child.target.id), []).append(source)
                self._store(child.target, child.iter, scope)
            if isinstance(child, ast.Call) and len(child.args) == 1:
                for keyword in child.keywords:  # The key of a sort is [f(item) for item in __mgen_unsorted].
                    if keyword.arg == "key" and isinstance(keyword.value, ast.ListComp):
                        self._sorted[id(keyword.value.generators[0].iter)] = child.args[0]
            if isinstance(child, ast.Call) and isinstance(child.func, ast.Attribute):
                for given in child.args:  # `xs.append(v)` stores in xs.
                    self._store(child.func.value, given, scope)
            elif isinstance(child, ast.ExceptHandler) and child.name:
                self._other.add((id(scope), child.name))
            self._read(child, inner)

    def _store(self, target: ast.expr, value: ast.expr, scope: _Scope) -> None:
        # Each part of a plain value is plain.
        parts = target.elts if isinstance(target, (ast.Tuple, ast.List)) else [target]
        for part in parts:
            if isinstance(part, (ast.Tuple, ast.List)):
                self._store(part, value, scope)
            elif isinstance(part, ast.Subscript):
                self._store(part.value, value, scope)
            elif isinstance(part, ast.Starred):
                self._store(part.value, value, scope)
            else:
                self._values.setdefault(self._key(part, scope), []).append(value)

    @staticmethod
    def _key(target: ast.expr, scope: _Scope) -> _Key:
        if isinstance(target, ast.Attribute):
            return 0, target.attr
        return id(scope), target.id if isinstance(target, ast.Name) else ""

    def _is_plain_key(self, key: _Key) -> bool:
        values = self._values.get(key, [])
        if key in self._annotated:
            return all(map(self._is_plain_type, self._annotated[key])) and all(map(self.holds, values))
        return all(self.holds(v) and not self._is_empty(v) for v in values)

    @staticmethod
    def _is_empty(value: ast.expr) -> bool:
        """Report whether a value is an empty container, which does not tell what it will hold."""
        if isinstance(value, ast.Call):
            return called(value) in ("list", "dict", "set") and not value.args
        return isinstance(value, (ast.List, ast.Dict)) and not any(
            isinstance(n, ast.expr) for n in ast.iter_child_nodes(value)
        )

    @staticmethod
    def _is_plain_type(annotation: ast.expr | None) -> bool:
        if annotation is None:
            return False
        for node in ast.walk(annotation):
            if isinstance(node, ast.Name) and node.id not in _PLAIN_TYPES:
                return False
            if isinstance(node, ast.Attribute) or (isinstance(node, ast.Constant) and node.value is not None):
                return False
        return True

    @staticmethod
    def _gives_tuples(source: ast.expr) -> bool:
        """Report whether the elements of an iterable are surely tuples."""
        if isinstance(source, ast.Call) and isinstance(source.func, ast.Attribute):
            return source.func.attr == "items"
        if not isinstance(source, ast.ListComp):
            return False
        last = source.generators[-1]
        if ast.unparse(source.elt) == ast.unparse(last.target):
            return PlainValues._gives_tuples(last.iter)
        return isinstance(source.elt, ast.Tuple) or called(source.elt).startswith(PREFIX)

    def is_builtin(self, expr: ast.expr) -> bool:
        """Report whether an expression is a name or field annotated as a number, text or container."""
        if isinstance(expr, ast.Call):
            return called(expr) in _BUILTIN_RESULTS - {*self._returns, *self._classes}
        key = (id(self._scopes.get(id(expr))), expr.id) if isinstance(expr, ast.Name) else None
        if key is not None and key not in self._annotated and (values := self._values.get(key)):
            looped = self._loops.get(key, [])
            given = [v for v in values if id(v) not in self._iterated]
            return all(map(self._gives_tuples, looped)) and all(
                not isinstance(v, (ast.Name, ast.Attribute)) and self.is_builtin(v) for v in given
            )
        if not isinstance(expr, (ast.Name, ast.Attribute)):
            return isinstance(expr, (ast.List, ast.Dict, ast.Tuple, ast.ListComp))
        key = (id(self._scopes.get(id(expr))), expr.id) if isinstance(expr, ast.Name) else (0, expr.attr)
        names = [ast.unparse(a).split("[")[0] if a is not None else "" for a in self._annotated.get(key, [])]
        return bool(names) and all(name in _PLAIN_TYPES - {"Optional"} for name in names)

    def holds(self, expr: ast.expr) -> bool:
        """Report whether an expression of the module surely holds no instance, and no container of them."""
        if isinstance(expr, (ast.Constant, ast.JoinedStr, ast.Compare)):
            return True
        if isinstance(expr, ast.Name):
            key = (id(self._scopes.get(id(expr))), expr.id)
            if key not in self._annotated and key not in self._values:
                key = (id(self._module), expr.id)
            return key not in self._other and (key in self._annotated or key in self._values)
        if isinstance(expr, ast.Attribute):
            key = (0, expr.attr)
            return key not in self._other and (key in self._annotated or key in self._values)
        if isinstance(expr, ast.Call):
            return self._call_gives_plain(expr)
        if isinstance(expr, ast.Subscript):
            return self.holds(expr.value)
        if isinstance(expr, (ast.ListComp, ast.SetComp, ast.GeneratorExp)):
            return self.holds(expr.elt)
        if isinstance(expr, ast.DictComp):
            return self.holds(expr.key) and self.holds(expr.value)
        if isinstance(expr, ast.IfExp):
            return self.holds(expr.body) and self.holds(expr.orelse)
        if isinstance(
            expr,
            (ast.BinOp, ast.UnaryOp, ast.BoolOp, ast.List, ast.Set, ast.Tuple, ast.Dict, ast.Starred, ast.NamedExpr),
        ):
            return all(self.holds(n) for n in ast.iter_child_nodes(expr) if isinstance(n, ast.expr))
        return False

    def _call_gives_plain(self, call: ast.Call) -> bool:
        name = called(call)
        if name in self._returns:
            return all(map(self._is_plain_type, self._returns[name]))
        if name:
            if name in self._classes:
                return False
            return name in _SCALAR_RESULTS or (name in _FROM_ARGUMENTS and all(map(self.holds, call.args)))
        if not isinstance(call.func, ast.Attribute):
            return False
        if isinstance(call.func.value, ast.Name) and call.func.value.id == "math":
            return True
        # A method of a class of the module, or one of a str or container, which gives what it holds.
        returned = self._returns.get(f".{call.func.attr}")
        if returned is not None:
            return all(map(self._is_plain_type, returned))
        return self.holds(call.func.value) and all(map(self.holds, call.args))
