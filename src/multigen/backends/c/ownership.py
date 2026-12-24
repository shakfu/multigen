"""Decide which locals and fields own the container or class instance they name, so it is freed with them.

A name owns its object if every binding builds a new one and no use lets it escape: into another name that
may outlive it, a field, an element, or a callee that keeps or returns it. `return xs` moves it to the caller.
Any use the rules below do not recognise counts as an escape; the object then lives until exit.

Four kinds of ownership, by what is freed:

- `flat`: a list, dict or set, but no object its elements point to. Always sound for elements read later.
- `rows`: a list of lists with its rows. Each row must be new and belong to that list alone.
- `instance`: a class instance, with the fields that own their objects.
- `members`: a list of instances with the instances, under the conditions of `rows`.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator

KINDS = ("flat", "rows", "instance", "members")
_ELEMENT_KIND = {"rows": "flat", "members": "instance"}

# Calls that only read a container argument. A module function of the same name replaces them.
_READING_BUILTINS = frozenset(
    {"abs", "all", "any", "bool", "len", "max", "min", "print", "range", "sorted", "str", "sum"}
)
_READING_METHODS = frozenset({"extend", "join", "update"})
_BUILDING_BUILTINS = frozenset({"sorted", "set"})
_BUILDING_METHODS = frozenset({"keys", "split", "values"})
_LITERALS = (ast.List, ast.Dict, ast.Set, ast.ListComp, ast.DictComp, ast.SetComp)
_READING_NODES = (ast.If, ast.While, ast.Assert, ast.Compare, ast.UnaryOp, ast.FormattedValue, ast.Expr)

_RECEIVER = -1  # The argument position of a method's receiver.


class _Scope:
    """A function with an index from each node to its parent."""

    def __init__(self, func: ast.FunctionDef) -> None:
        self.func = func
        self.params = {a.arg for a in func.args.args}
        self.parents = {id(child): node for node in ast.walk(func) for child in ast.iter_child_nodes(node)}
        self.names: dict[str, list[ast.Name]] = {}
        for node in ast.walk(func):
            if isinstance(node, ast.Name):
                self.names.setdefault(node.id, []).append(node)

    def loads(self, name: str) -> Iterator[ast.Name]:
        return (n for n in self.names.get(name, []) if isinstance(n.ctx, ast.Load))

    def bindings(self, name: str) -> list[ast.Name]:
        """Return the stores that bind a name; `x += y` changes the object, and a comprehension has its own scope."""
        return [
            n
            for n in self.names.get(name, [])
            if isinstance(n.ctx, ast.Store) and not isinstance(self.parents[id(n)], (ast.AugAssign, ast.comprehension))
        ]

    def block(self, stmt: ast.AST) -> list[ast.stmt]:
        """Return the statement list that holds a statement."""
        for value in vars(self.parents[id(stmt)]).values():
            if isinstance(value, list) and any(item is stmt for item in value):
                return value
        return []


class OwnershipAnalysis:
    """What each function of one module returns, keeps and lets escape, and which fields own their objects."""

    def __init__(self, module: ast.Module) -> None:
        """Find the functions that return new objects, and the arguments that escape, by fixpoint."""
        self._classes = {s.name: s for s in module.body if isinstance(s, ast.ClassDef)}
        self._functions: dict[str, list[_Scope]] = {}
        for stmt in module.body:
            if isinstance(stmt, ast.FunctionDef):
                self._functions[stmt.name] = [_Scope(stmt)]
            elif isinstance(stmt, ast.ClassDef):
                for item in stmt.body:
                    if isinstance(item, ast.FunctionDef):
                        # A method is looked up by name alone, so every class's method of that name must agree.
                        key = stmt.name if item.name == "__init__" else f".{item.name}"
                        self._functions.setdefault(key, []).append(_Scope(item))
        self._scopes = [scope for scopes in self._functions.values() for scope in scopes]
        self._by_function = {id(scope.func): scope for scope in self._scopes}
        self._late_fields = {
            node.attr
            for scope in self._scopes
            if scope.func.name != "__init__"
            for node in ast.walk(scope.func)
            if isinstance(node, ast.Attribute) and isinstance(node.ctx, ast.Store)
        }
        self._following: set[tuple[int, str]] = set()  # Aliases being checked, so a cycle of them ends.
        self._fresh = {kind: set(self._functions) - set(self._classes) for kind in KINDS}
        self._escaping: dict[str, set[tuple[str, int]]] = {kind: set() for kind in KINDS}
        changed = True
        while changed:
            changed = False
            for key, scopes in self._functions.items():
                is_method = key.startswith(".") or key in self._classes
                for scope in scopes:
                    names = [a.arg for a in scope.func.args.args]
                    for kind in KINDS:
                        for index, name in enumerate(names, start=_RECEIVER if is_method else 0):
                            if (key, index) not in self._escaping[kind] and not all(
                                self._safe(use, scope, kind) for use in scope.loads(name)
                            ):
                                self._escaping[kind].add((key, index))
                                changed = True
                        if key in self._fresh[kind] and not self._returns_fresh(scope, kind):
                            self._fresh[kind].discard(key)
                            changed = True

    def owners(self, func: ast.FunctionDef, kind: str) -> set[str]:
        """Return the locals of a function that own what they name."""
        return self._owners(self._by_function.get(id(func)) or _Scope(func), kind)

    def is_fresh(self, expr: ast.expr, kind: str) -> bool:
        """Report whether an expression builds a new object that nothing else holds."""
        if isinstance(expr, ast.IfExp):
            return self.is_fresh(expr.body, kind) and self.is_fresh(expr.orelse, kind)
        if isinstance(expr, ast.Call):
            if isinstance(expr.func, ast.Name):
                name = expr.func.id
                if name in self._classes:
                    return kind == "instance" and (name, _RECEIVER) not in self._escaping[kind]
                return name in self._fresh[kind] if name in self._functions else name in _BUILDING_BUILTINS
            if isinstance(expr.func, ast.Attribute):
                key = f".{expr.func.attr}"
                if key in self._functions:
                    return key in self._fresh[kind]
                return kind == "flat" and expr.func.attr in _BUILDING_METHODS
            return False
        if kind == "instance":
            return False
        if kind in _ELEMENT_KIND:
            items = expr.elts if isinstance(expr, ast.List) else [expr.elt] if isinstance(expr, ast.ListComp) else None
            return items is not None and all(self.is_fresh(item, _ELEMENT_KIND[kind]) for item in items)
        if isinstance(expr, ast.Subscript):
            return isinstance(expr.slice, ast.Slice)
        return isinstance(expr, _LITERALS) or (isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Add))

    def keeps(self, call: ast.Call, index: int, kind: str) -> bool:
        """Report whether a call may keep or return its argument at `index`; -1 is a method's receiver."""
        if isinstance(call.func, ast.Name):
            key = call.func.id
            if key not in self._functions:
                # A dataclass's generated constructor stores its arguments.
                reads = key in _READING_BUILTINS and not (kind != "flat" and key == "sorted")
                return key in self._classes or not reads
        elif isinstance(call.func, ast.Attribute):
            key = f".{call.func.attr}"
            if key not in self._functions:
                return call.func.attr not in _READING_METHODS or (kind != "flat" and call.func.attr != "join")
        else:
            return True
        return (key, index) in self._escaping[kind]

    def owns_field(self, attr: str, kind: str) -> bool:
        """Report whether every class's field of this name owns what it holds."""
        late = attr in self._late_fields
        if late and kind != "flat":
            return False  # An element or the instance may be in use when a call replaces the field.
        for scope in self._scopes:
            for node in ast.walk(scope.func):
                if isinstance(node, ast.Call) and not self._fresh_field_arguments(node, attr, kind):
                    return False
                if not isinstance(node, ast.Attribute) or node.attr != attr:
                    continue
                parent = scope.parents[id(node)]
                if isinstance(node.ctx, ast.Store):
                    if isinstance(parent, ast.AugAssign):
                        if kind != "flat":
                            return False
                    elif not isinstance(parent, (ast.Assign, ast.AnnAssign)):
                        return False
                    elif parent.value is not None and not self.is_fresh(parent.value, kind):
                        return False
                elif not self._safe(node, scope, kind) or (late and self._read_across_calls(node, parent)):
                    return False
        return True

    def is_rebound(self, attr: str) -> bool:
        """Report whether a function other than a constructor stores to a field of this name."""
        return attr in self._late_fields

    def _fresh_field_arguments(self, call: ast.Call, attr: str, kind: str) -> bool:
        """Report whether a dataclass constructor call gives the field, if it has it, a new object."""
        cls = self._classes.get(call.func.id) if isinstance(call.func, ast.Name) else None
        if cls is None or cls.name in self._functions:
            return True
        fields = [s.target.id for s in cls.body if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)]
        if attr not in fields:
            return True
        index = fields.index(attr)
        return not call.keywords and index < len(call.args) and self.is_fresh(call.args[index], kind)

    def _read_across_calls(self, node: ast.Attribute, parent: ast.AST) -> bool:
        """Report whether a field's object stays in use while a call or store may replace the field."""
        if isinstance(parent, ast.Call):
            return self._is_module_call(parent)
        if isinstance(parent, ast.comprehension):
            return True
        return isinstance(parent, ast.For) and any(
            (isinstance(n, ast.Call) and self._is_module_call(n))
            or (isinstance(n, ast.Attribute) and n.attr == node.attr and isinstance(n.ctx, ast.Store))
            for stmt in parent.body
            for n in ast.walk(stmt)
        )

    def _is_module_call(self, call: ast.Call) -> bool:
        func = call.func
        key = func.id if isinstance(func, ast.Name) else f".{func.attr}" if isinstance(func, ast.Attribute) else ""
        return key in self._functions or key in self._classes

    def _owners(self, scope: _Scope, kind: str) -> set[str]:
        return {name for name in scope.names if name not in scope.params and self._is_owner(name, scope, kind)}

    def _is_owner(self, name: str, scope: _Scope, kind: str) -> bool:
        bindings = scope.bindings(name)
        if not bindings or not all(self._binds_fresh(n, scope, kind) for n in bindings):
            return False
        if kind != "flat" and any(isinstance(scope.parents[id(n)], ast.AugAssign) for n in scope.names[name]):
            return False  # `m += rows` shares the rows.
        # Rebinding the name inside a loop over it would free what the loop still reads.
        for loop in ast.walk(scope.func):
            if isinstance(loop, ast.For) and any(isinstance(n, ast.Name) and n.id == name for n in ast.walk(loop.iter)):
                inside = {id(n) for stmt in loop.body for n in ast.walk(stmt)}
                if any(id(n) in inside for n in bindings):
                    return False
        return all(self._safe(use, scope, kind, moves=True) for use in scope.loads(name))

    def _binds_fresh(self, name: ast.Name, scope: _Scope, kind: str) -> bool:
        parent = scope.parents[id(name)]
        return (
            isinstance(parent, (ast.Assign, ast.AnnAssign))
            and parent.value is not None
            and self.is_fresh(parent.value, kind)
        )

    def _returns_fresh(self, scope: _Scope, kind: str) -> bool:
        returned = [n.value for n in ast.walk(scope.func) if isinstance(n, ast.Return)]
        return bool(returned) and all(
            (value.id not in scope.params and self._is_owner(value.id, scope, kind))
            if isinstance(value, ast.Name)
            else value is not None and self.is_fresh(value, kind)
            for value in returned
        )

    def _safe(self, node: ast.expr, scope: _Scope, kind: str, moves: bool = False) -> bool:
        """Report whether the use of an object at `node` leaves no holder of it that may outlive its owner."""
        parent = scope.parents[id(node)]
        if isinstance(parent, ast.Return):
            return moves
        if isinstance(parent, (ast.BoolOp, ast.IfExp)):
            return (isinstance(parent, ast.IfExp) and node is parent.test) or self._safe(parent, scope, kind)
        if isinstance(parent, _READING_NODES):
            return True
        if isinstance(parent, (ast.Assign, ast.AnnAssign)):
            return self._safe_alias(node, parent, scope, kind)
        if isinstance(parent, ast.Attribute):
            return self._safe_attribute(parent, scope, kind)
        if isinstance(parent, ast.Subscript):
            if node is not parent.value or kind == "instance":
                return False
            if kind == "flat":
                return True
            if isinstance(parent.slice, ast.Slice) or not isinstance(parent.ctx, ast.Load):
                return False
            return self._safe(parent, scope, _ELEMENT_KIND[kind])
        if isinstance(parent, (ast.BinOp, ast.AugAssign)):
            return kind == "flat"
        if isinstance(parent, (ast.For, ast.comprehension)):
            if node is not parent.iter or kind == "instance":
                return False
            return kind == "flat" or (
                isinstance(parent.target, ast.Name)
                and all(self._safe(use, scope, _ELEMENT_KIND[kind]) for use in scope.loads(parent.target.id))
            )
        if isinstance(parent, ast.Call):
            if parent.keywords and not (isinstance(parent.func, ast.Name) and parent.func.id in ("print", "sorted")):
                return False
            position = next((i for i, arg in enumerate(parent.args) if arg is node), None)
            return position is not None and not self.keeps(parent, position, kind)
        return False

    def _safe_attribute(self, attribute: ast.Attribute, scope: _Scope, kind: str) -> bool:
        call = scope.parents[id(attribute)]
        is_call = isinstance(call, ast.Call) and call.func is attribute
        if kind == "instance":
            # A field that is freed with the instance is itself read safely everywhere: see owns_field.
            return not is_call or (isinstance(call, ast.Call) and not self.keeps(call, _RECEIVER, kind))
        if not is_call:
            return False
        if kind == "flat":
            return True
        assert isinstance(call, ast.Call)
        if attribute.attr in ("append", "insert"):
            return bool(call.args) and self._moves_element(call.args[-1], call, scope, _ELEMENT_KIND[kind])
        return attribute.attr == "reverse" or (kind == "members" and attribute.attr == "pop")

    def _safe_alias(self, node: ast.expr, stmt: ast.Assign | ast.AnnAssign, scope: _Scope, kind: str) -> bool:
        """Report whether `alias = node` gives a second name that is only read, and only while the owner lives."""
        targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
        target = targets[0]
        if len(targets) != 1 or not isinstance(target, ast.Name) or target.id in scope.params:
            return False
        root = node
        while isinstance(root, (ast.Attribute, ast.Subscript)):
            if isinstance(root, ast.Attribute) and root.attr in self._late_fields:
                return False
            root = root.value
        if not isinstance(root, ast.Name) or len(scope.bindings(target.id)) != 1:
            return False
        uses = list(scope.loads(target.id))
        at = (stmt.lineno, stmt.col_offset)
        if any((use.lineno, use.col_offset) < at for use in uses):
            return False  # A loop would read the previous iteration's object.
        bindings = scope.bindings(root.id)
        if root.id in scope.params:
            if bindings:
                return False
        else:
            if len(bindings) != 1 or not isinstance(scope.parents[id(bindings[0])], (ast.Assign, ast.AnnAssign)):
                return False
            inside = {id(n) for s in scope.block(scope.parents[id(bindings[0])]) for n in ast.walk(s)}
            if any(id(use) not in inside for use in uses):
                return False
        key = (id(scope.func), target.id)
        if key in self._following:
            return False
        self._following.add(key)
        try:
            return all(self._safe(use, scope, kind) for use in uses)
        finally:
            self._following.discard(key)

    def _moves_element(self, item: ast.expr, call: ast.Call, scope: _Scope, kind: str) -> bool:
        """Report whether appending or inserting an item gives xs an object no one else holds."""
        if not isinstance(item, ast.Name):
            return self.is_fresh(item, kind)
        # Each append must follow its own binding of the name, in one block, and be the name's only escape.
        stmt = scope.parents[id(call)]
        bindings = scope.bindings(item.id)
        if not isinstance(stmt, ast.Expr) or item.id in scope.params:
            return False
        block = scope.block(stmt)
        before = {id(s) for s in block[: next((i for i, s in enumerate(block) if s is stmt), 0)]}
        return (
            any(id(scope.parents[id(n)]) in before for n in bindings)
            and all(self._binds_fresh(n, scope, kind) for n in bindings)
            and all(self._safe(use, scope, kind) for use in scope.loads(item.id) if use is not item)
        )
