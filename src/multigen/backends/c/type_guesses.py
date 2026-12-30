"""Guess the Python types of expressions from annotations and literals, before the converter knows any type.

A guess types a constructor such as `deque([start])` or `Counter(words)`, which names no element type. A wrong guess
is refused later, where a value does not fit the type it is stored in.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator
from typing import Any, Union

from .tuple_values import called

MATCH_NAMES = tuple(getattr(ast, n) for n in ("MatchAs", "MatchStar", "MatchMapping") if hasattr(ast, n))
Scope = Union[ast.FunctionDef, ast.Lambda, ast.Module]
_Key = tuple[Union[int, str], str]  # A scope and a name in it, or a class and a field.
_TEXT_METHODS = {"upper", "lower", "strip", "lstrip", "rstrip", "replace", "join", "title", "capitalize", "read"}
_TEXT_METHODS |= {"format", "removeprefix", "removesuffix", "zfill", "center", "ljust", "rjust", "readline", "swapcase"}
_RESULTS = {
    "mgen_bound": "bool",
    "mgen_ran": "bool",
    "int": "int",
    "len": "int",
    "ord": "int",
    "str": "str",
    "chr": "str",
    "input": "str",
    "float": "float",
}
_RESULTS |= {
    "open": "TextIO",
    "repr": "str",
    "bool": "bool",
    "range": "list[int]",
    "hash": "int",
    "hex": "str",
    "bin": "str",
}


_OPERATORS: dict[type[ast.operator], str] = {
    ast.Add: "__add__",
    ast.Sub: "__sub__",
    ast.Mult: "__mul__",
    ast.Div: "__truediv__",
    ast.FloorDiv: "__floordiv__",
    ast.Mod: "__mod__",
    ast.Pow: "__pow__",
    ast.MatMult: "__matmul__",
}
_TAKE_ELEMENT = {"append", "appendleft", "add", "insert", "remove", "index", "count", "discard"}


def parse(text: str) -> ast.expr:
    """Parse the text of a type."""
    return ast.parse(text, mode="eval").body


def without_none(annotation: ast.expr | None) -> ast.expr | None:
    """Return T for `Optional[T]` and `T | None`."""
    if isinstance(annotation, ast.Constant) and isinstance(annotation.value, str):
        annotation = parse(annotation.value)
    if isinstance(annotation, ast.Subscript) and ast.unparse(annotation.value).split(".")[-1] == "Optional":
        return annotation.slice
    if isinstance(annotation, ast.BinOp) and isinstance(annotation.op, ast.BitOr):
        return annotation.left if ast.unparse(annotation.right) == "None" else annotation.right
    return annotation


def parts(annotation: ast.expr | None) -> tuple[str, list[ast.expr]]:
    """Split `name[a, b]` into the name, without its module, and its arguments."""
    annotation = without_none(annotation)
    if isinstance(annotation, ast.Subscript):
        args = annotation.slice.elts if isinstance(annotation.slice, ast.Tuple) else [annotation.slice]
        return ast.unparse(annotation.value).split(".")[-1], args
    return ast.unparse(annotation).split(".")[-1] if annotation is not None else "", []


def element(annotation: ast.expr | None) -> ast.expr | None:
    """Return the type of what a loop over a value of this type gives."""
    name, args = parts(annotation)
    if name == "str":
        return annotation
    return args[0] if args and name.lower() != "tuple" else None


def bound_texts(node: ast.AST) -> list[str | None]:
    """Return the names that a pattern or an except clause binds, which have no node of their own."""
    if isinstance(node, (ast.ExceptHandler, *MATCH_NAMES)):
        return [getattr(node, "rest", None) or getattr(node, "name", None)]
    return []


class Guesses:
    """The annotations and values of a module's names and fields."""

    def __init__(self, module: ast.Module) -> None:
        self._module = module
        self._functions = {s.name: s for s in module.body if isinstance(s, ast.FunctionDef)}
        self._classes = {s.name: s for s in module.body if isinstance(s, ast.ClassDef)}
        self._enums = {n for n, c in self._classes.items() if any("Enum" in ast.unparse(b) for b in c.bases)}
        self._methods: dict[str, list[ast.FunctionDef]] = {}
        self._running: set[int] = set()
        self._settled: dict[int, ast.expr | None] = {}
        self._scopes: dict[int, Scope] = {}
        self._kept: list[ast.AST] = list(ast.walk(module))  # A later node could take the id() of one that is gone.
        self.parents = {id(child): node for node in ast.walk(module) for child in ast.iter_child_nodes(node)}
        self._known: dict[_Key, list[ast.expr]] = {}
        self._values: dict[_Key, list[tuple[str, ast.expr]]] = {}
        self._read(module, module)

    def _read(self, node: ast.AST, scope: Scope) -> None:
        for child in ast.iter_child_nodes(node):
            self._scopes.update({id(n): scope for n in (child, *ast.iter_child_nodes(child))})
            inner = scope
            if isinstance(child, ast.FunctionDef):
                inner = child
                if isinstance(node, ast.ClassDef):
                    self._methods.setdefault(child.name, []).append(child)
                    if child.args.args:
                        self._known[id(child), child.args.args[0].arg] = [ast.Name(node.name, ast.Load())]
                for arg in [*child.args.posonlyargs, *child.args.args, *child.args.kwonlyargs]:
                    if arg.annotation is not None:
                        self._known[id(child), arg.arg] = [arg.annotation]
                if (rest := child.args.vararg) is not None and rest.annotation is not None:
                    self._known[id(child), rest.arg] = [parse(f"list[{ast.unparse(rest.annotation)}]")]
                if (named := child.args.kwarg) is not None and named.annotation is not None:
                    self._known[id(child), named.arg] = [parse(f"dict[str, {ast.unparse(named.annotation)}]")]
            elif isinstance(child, ast.Lambda):
                inner = child
            elif isinstance(child, ast.AnnAssign):
                key: _Key
                if isinstance(node, ast.ClassDef):
                    key = node.name, ast.unparse(child.target)
                elif isinstance(child.target, ast.Attribute):
                    self._scopes.update({id(n): scope for n in ast.walk(child.target)})
                    key = self._field(child.target)
                else:
                    key = id(scope), ast.unparse(child.target)
                self._known.setdefault(key, []).append(child.annotation)
            elif isinstance(child, ast.Assign):
                for target in child.targets:
                    self._bind(target, "", child.value)
            elif isinstance(child, ast.NamedExpr):
                self._bind(child.target, "", child.value)
            elif isinstance(child, (ast.For, ast.comprehension)):
                self._bind(child.target, "each", child.iter)
            elif isinstance(child, ast.withitem) and child.optional_vars is not None:
                self._bind(child.optional_vars, "", child.context_expr)
            elif type(child).__name__ == "match_case":
                self._bind_case(node, child, scope)
            for name in filter(None, bound_texts(child)):
                self._values.setdefault((id(scope), name), [])
            self._read(child, inner)

    def _bind_case(self, match: Any, case: Any, scope: Scope) -> None:
        self._scopes[id(match.subject)] = scope
        self._bind_pattern(case.pattern, "", match.subject)

    def _bind_pattern(self, pattern: Any, how: str, value: ast.expr) -> None:
        """Type the names of a pattern `(a, b)`; those of the other patterns stay unknown."""
        kind = type(pattern).__name__
        if kind == "MatchSequence":
            for at, part in enumerate(pattern.patterns):
                self._bind_pattern(part, f"{how}.{at}", value)
        elif kind == "MatchAs" and pattern.pattern is None and pattern.name:
            self._bind(ast.Name(pattern.name, ast.Store()), how, value)

    def _field(self, target: ast.Attribute) -> _Key:
        """Return the key of a field: the class that it is first stored in, or "" if the object's class is unknown."""
        name = parts(self.of(target.value))[0]
        return (name if name in self._classes else ""), target.attr

    def key(self, target: ast.expr) -> _Key:
        """Return the key of a name in its scope, or of a field in its class or a base."""
        if isinstance(target, ast.Attribute):
            name = own = str(self._field(target)[0])
            while name in self._classes:
                if (name, target.attr) in self._known or (name, target.attr) in self._values:
                    return name, target.attr
                name = next((ast.unparse(b) for b in self._classes[name].bases), "")
            fields = [k for k in [*self._known, *self._values] if isinstance(k[0], str) and k[1] == target.attr]
            return fields[0] if fields and not own else (own, target.attr)
        scope = self._scopes.get(id(target)) or self._scopes.get(id(getattr(target, "within", None)), self._module)
        return id(scope), target.id if isinstance(target, ast.Name) else ""

    def _bind(self, target: ast.expr, how: str, value: ast.expr) -> None:
        # `how` is "each" for the elements of a value, then `.n` for the nth part of that.
        scope = self._scopes.get(id(value), self._module)
        if isinstance(target, (ast.Tuple, ast.List)):
            for at, part in enumerate(target.elts):
                self._bind(part, f"{how}.{at}", value)
        elif isinstance(target, ast.Name):
            self._values.setdefault((id(scope), target.id), []).append((how, value))
        elif isinstance(target, ast.Attribute):
            self._scopes.update({id(n): scope for n in ast.walk(target)})
            self._values.setdefault(self._field(target), []).append((how, value))

    def declare(self, target: ast.expr, annotation: ast.expr) -> None:
        """Note the type found for a name or field."""
        self._known[self.key(target)] = [annotation]

    def declared(self, target: ast.expr) -> ast.expr | None:
        """Return the annotation of a name or field."""
        return next((found[0] for key in self._keys(target) if (found := self._known.get(key))), None)

    def undeclare(self, target: ast.expr) -> None:
        """Forget the type noted by declare()."""
        self._known.pop(self.key(target), None)

    def bindings(self, target: ast.expr) -> list[tuple[str, ast.expr]]:
        """Return what is stored in a name in its own scope, or in a field, as part() takes it."""
        return self._values.get(self.key(target), [])

    def _keys(self, target: ast.expr) -> list[_Key]:
        """Return the key of a field, or the keys of a name in its scope and those around it."""
        key = self.key(target)
        if not isinstance(target, ast.Name):
            return [key]
        scope: ast.AST = self._scopes.get(id(target)) or self.scope(getattr(target, "within", self._module))
        keys = [key]
        while scope is not self._module:
            scope = self.scope(scope)
            keys.append((id(scope), key[1]))
        return keys

    def note(self, expr: ast.expr, annotation: ast.expr) -> None:
        """Note the type found for an expression."""
        self._kept.append(expr)
        self._settled[id(expr)] = annotation

    def settle(self, tree: ast.AST) -> None:
        """Keep the type of every expression as it is now: what follows rewrites the tree."""
        self._kept += ast.walk(tree)
        self._settled = {id(n): self.of(n) for n in ast.walk(tree) if isinstance(n, ast.expr)}

    def scope(self, node: ast.AST) -> Scope:
        """Return the function that a node is in, or the module."""
        return self._scopes.get(id(node), self._module)

    def callee(self, call: ast.Call) -> ast.FunctionDef | None:
        """Return the function, method or constructor that a call names, if only one fits."""
        name = called(call)
        if name in self._functions:
            return self._functions[name]
        if name in self._classes:
            body = self._classes[name].body
            return next((m for m in body if isinstance(m, ast.FunctionDef) and m.name == "__init__"), None)
        methods = self._methods.get(call.func.attr, []) if isinstance(call.func, ast.Attribute) else []
        return methods[0] if len(methods) == 1 else None

    def of(self, expr: ast.expr) -> ast.expr | None:
        """Return the type of an expression, or None if nothing tells it."""
        if id(expr) in self._settled:
            return self._settled[id(expr)]
        if id(expr) in self._running:
            return None
        self._running.add(id(expr))
        try:
            return self._guess(expr)
        finally:
            self._running.discard(id(expr))

    def _guess(self, expr: ast.expr) -> ast.expr | None:
        if isinstance(expr, ast.Constant):
            return parse(type(expr.value).__name__) if type(expr.value) in (int, float, bool, str) else None
        if isinstance(expr, ast.JoinedStr):
            return parse("str")
        if isinstance(expr, ast.Compare) or (isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.Not)):
            return parse("bool")
        if isinstance(expr, ast.UnaryOp):
            return self.of(expr.operand)
        if isinstance(expr, (ast.Name, ast.Attribute)):
            return self._named(expr)
        if isinstance(expr, ast.Tuple):
            return self._made("tuple", expr.elts)
        if isinstance(expr, (ast.List, ast.Set)):
            return self._made("list" if isinstance(expr, ast.List) else "set", expr.elts[:1])
        if isinstance(expr, ast.Dict):
            first = [part[0] for part in (expr.keys, expr.values) if part and part[0] is not None]
            return self._made("dict", first) if len(first) == 2 else None
        if isinstance(expr, (ast.ListComp, ast.GeneratorExp, ast.SetComp)):
            return self._made("set" if isinstance(expr, ast.SetComp) else "list", [expr.elt])
        if isinstance(expr, ast.DictComp):
            return self._made("dict", [expr.key, expr.value])
        if isinstance(expr, ast.IfExp):
            return self.of(expr.body) or self.of(expr.orelse)
        if isinstance(expr, ast.BoolOp):
            return self.of(expr.values[-1])
        if isinstance(expr, ast.BinOp):
            return self._computed(expr)
        if isinstance(expr, ast.Subscript):
            name, args = parts(held := self.of(expr.value))
            if isinstance(expr.slice, ast.Slice) or name == "str":
                return held
            if name == "tuple" and isinstance(expr.slice, ast.Constant) and isinstance(expr.slice.value, int):
                return args[expr.slice.value] if -len(args) <= expr.slice.value < len(args) else None
            return parse("int") if name == "Counter" else args[-1] if args else None
        return self._called(expr) if isinstance(expr, ast.Call) else None

    def _named(self, expr: ast.expr) -> ast.expr | None:
        if isinstance(expr, ast.Attribute) and isinstance(expr.value, ast.Name) and expr.value.id in self._enums:
            return expr.value
        if (known := self.declared(expr)) is not None:
            return known
        for how, value in next((held for key in self._keys(expr) if (held := self._values.get(key))), []):
            if (found := self._part(how, value)) is not None:
                return found
        return None

    def part(self, how: str, value: ast.expr) -> ast.expr | None:
        """Return the type of a value, or of a part of it that `a, b = value` or a loop takes."""
        return self._part(how, value)

    def _part(self, how: str, value: ast.expr) -> ast.expr | None:
        steps = how.split(".")
        name = called(value) if steps[0] else ""
        if name in ("enumerate", "zip") and len(steps) > 1 and isinstance(value, ast.Call):
            at = int(steps[1])
            if name == "enumerate" and at == 0:
                return parse("int")
            if (source := value.args[0 if name == "enumerate" else at :][:1]) == []:
                return None
            found = element(self.of(source[0]))
            steps = steps[2:]
        else:
            found = self.of(value)
            found, steps = (element(found) if steps[0] else found), steps[1:]
        for step in steps:
            if isinstance(value, ast.Tuple) and not how.startswith("each"):
                return self.of(value.elts[int(step)]) if len(steps) == 1 and int(step) < len(value.elts) else None
            name, args = parts(found)
            at = 0 if name.lower() == "list" else int(step)
            found = args[at] if at < len(args) else None
        return found

    def _made(self, name: str, elements: list[ast.expr]) -> ast.expr | None:
        types = [self.of(e) for e in elements]
        if not types or any(t is None for t in types):
            return None
        return parse(f"{name}[{', '.join(ast.unparse(t) for t in types if t is not None)}]")

    def _computed(self, expr: ast.BinOp) -> ast.expr | None:
        left, right = self.of(expr.left), self.of(expr.right)
        names = [parts(side)[0] for side in (left, right)]
        if names[0] in self._classes or names[1] in self._classes:
            return self._operator(expr.op, names[0]) if names[0] not in self._enums else None
        if "bool" in names and not isinstance(expr.op, (ast.BitAnd, ast.BitOr, ast.BitXor)):
            left, right = (parse("int") if n == "bool" else side for n, side in zip(names, (left, right)))
            names = ["int" if n == "bool" else n for n in names]
        if "float" in names or (isinstance(expr.op, ast.Div) and names == ["int", "int"]):
            return parse("float")
        return left if left is not None and names[0] != "int" else right if names[1] != "int" else left

    def line(self, name: str) -> list[str]:
        """Return a class of the module and those that it inherits from, nearest first."""
        found: list[str] = []
        while name in self._classes and name not in found:
            found.append(name)
            name = next((ast.unparse(b) for b in self._classes[name].bases), "")
        return found

    def _operator(self, op: ast.operator, name: str) -> ast.expr | None:
        """Return the type that a class gives for an operator, from the method that defines it."""
        method = _OPERATORS.get(type(op), "")
        methods = [s for c in self.line(name) for s in self._classes[c].body if isinstance(s, ast.FunctionDef)]
        return next((s.returns for s in methods if s.name == method), None)

    def _called(self, call: ast.Call) -> ast.expr | None:
        name = called(call)
        if name in self._classes:
            return ast.Name(name, ast.Load())
        if (function := self.callee(call)) is not None:
            return function.returns
        if name in _RESULTS:
            return parse(_RESULTS[name])
        if name in ("list", "sorted", "set", "reversed") and len(call.args) == 1:
            found = element(self.of(call.args[0]))
            return parse(f"{'set' if name == 'set' else 'list'}[{ast.unparse(found)}]") if found is not None else None
        if name in ("zip", "enumerate") and call.args:
            items = [element(self.of(a)) for a in call.args[: 1 if name == "enumerate" else None]]
            shown = [ast.unparse(i) for i in items if i is not None]
            complete = len(shown) == len(items)
            return parse(f"list[tuple[{', '.join(['int'] * (name == 'enumerate') + shown)}]]") if complete else None
        if name in ("min", "max") and call.args:
            found = self.of(call.args[0])
            return element(found) if len(call.args) == 1 else found
        if name in ("abs", "sum", "round") and call.args:
            found = self.of(call.args[0])
            if name == "round" and len(call.args) == 1:
                return parse("int")
            return element(found) if name == "sum" else found
        if not isinstance(call.func, ast.Attribute):
            return None
        method = call.func.attr
        if method in ("split", "splitlines", "readlines", "rsplit"):
            return parse("list[str]")
        if method in _TEXT_METHODS:
            return parse("str")
        held, args = parts(whole := self.of(call.func.value))
        if method == "copy":
            return whole
        if held == "Counter" and args:
            args = [args[0], parse("int")]
        if len(args) == 2 and method in ("get", "setdefault", "keys", "values", "items", "pop"):
            key, value = map(ast.unparse, args)
            found_types = {"keys": f"list[{key}]", "values": f"list[{value}]", "items": f"list[tuple[{key}, {value}]]"}
            return parse(found_types.get(method, value))
        if held == "Counter" and method == "most_common" and args:
            return parse(f"list[tuple[{ast.unparse(args[0])}, int]]")
        return args[0] if method in ("pop", "popleft") and len(args) == 1 else None

    def expected(self, node: ast.expr) -> ast.expr | None:
        """Return the declared type of the place that an expression fills, as the node of its annotation."""
        parent = self.parents.get(id(node))
        if isinstance(parent, ast.AnnAssign):
            return parent.annotation
        if isinstance(parent, ast.Assign):
            target = parent.targets[0]
            return self.of(target) if isinstance(target, ast.Subscript) else self.declared(target)
        if isinstance(parent, ast.Return):
            scope = self.scope(parent)
            return scope.returns if isinstance(scope, ast.FunctionDef) else None
        if isinstance(parent, ast.IfExp) or isinstance(parent, ast.BoolOp):
            return self.expected(parent)
        if isinstance(parent, (ast.List, ast.ListComp, ast.Set)):
            return element(self.expected(parent))
        if isinstance(parent, (ast.Dict, ast.DictComp)):
            _, args = parts(self.expected(parent))
            keys = parent.keys if isinstance(parent, ast.Dict) else [parent.key]
            return args[0 if node in keys else 1] if len(args) == 2 else None
        if isinstance(parent, ast.Tuple):
            _, args = parts(self.expected(parent))
            return args[parent.elts.index(node)] if len(args) == len(parent.elts) else None
        if isinstance(parent, ast.Compare):
            sides = [parent.left, *parent.comparators]
            if node is parent.left and isinstance(parent.ops[0], (ast.In, ast.NotIn)):
                return element(self.of(sides[1]))
            return self.of(sides[1 if node is sides[0] else 0])
        if isinstance(parent, ast.Lambda):
            name, args = parts(found := self.expected(parent))
            return args[-1] if name == "Callable" and args else found
        if isinstance(parent, ast.keyword) and parent.arg == "default_factory":
            of = self.parents.get(id(self.parents.get(id(parent))))
            return of.annotation if isinstance(of, ast.AnnAssign) else None
        if isinstance(parent, ast.keyword):
            call = self.parents.get(id(parent))
            if isinstance(call, ast.Call) and (function := self.callee(call)) is not None:
                params = [*function.args.args, *function.args.kwonlyargs]
                return next((a.annotation for a in params if a.arg == parent.arg), None)
            return self._field_type(called(call) if isinstance(call, ast.Call) else "", parent.arg or "")
        if isinstance(parent, ast.arguments) and node in parent.defaults:
            return parent.args[parent.defaults.index(node) - len(parent.defaults)].annotation
        if isinstance(parent, ast.Call) and node in parent.args:
            return self._argument_type(parent, parent.args.index(node))
        return None

    def _argument_type(self, call: ast.Call, at: int) -> ast.expr | None:
        if isinstance(call.func, ast.Attribute):
            name, args = parts(self.of(call.func.value))
            if name in ("list", "deque", "set") and args:
                return args[0] if call.func.attr in _TAKE_ELEMENT else None
            if name in ("dict", "defaultdict") and len(args) == 2:
                return args[1] if at == 1 else None
        name, args = parts(self.of(call.func))
        if name == "Callable" and args and isinstance(args[0], ast.List):
            return args[0].elts[at] if at < len(args[0].elts) else None
        if (function := self.callee(call)) is None:
            fields = self._fields(called(call))
            return fields[at].annotation if at < len(fields) else None
        params = [*function.args.posonlyargs, *function.args.args]
        params = params[1:] if params and params[0].arg in ("self", "cls") else params
        return params[at].annotation if at < len(params) else None

    def _fields(self, name: str) -> list[ast.AnnAssign]:
        return [s for s in self._classes[name].body if isinstance(s, ast.AnnAssign)] if name in self._classes else []

    def _field_type(self, name: str, wanted: str) -> ast.expr | None:
        return next((s.annotation for s in self._fields(name) if ast.unparse(s.target) == wanted), None)

    def uses(self, target: ast.expr) -> Iterator[tuple[ast.expr, ast.AST]]:
        """Yield each use of a name or field: the expression, and the node that holds it."""
        within: ast.AST = self._module if isinstance(target, ast.Attribute) else self.scope(target)
        text = ast.unparse(target)
        for node in ast.walk(within):
            for child in ast.iter_child_nodes(node):
                if isinstance(child, ast.expr) and ast.unparse(child).split(".")[-1] == text.split(".")[-1]:
                    if not isinstance(target, ast.Attribute) or self.key(child) == self.key(target):
                        yield child, node
