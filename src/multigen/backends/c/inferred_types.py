"""Write the annotations that a program leaves out and that its other lines show.

- `xs = []`, `d = {}`, `s = set()` and `x = None`: from what is stored in the variable, and from where it is given.
- A bare `list`, `dict` or `set`, as in `def f(d: dict)`: from the calls, the values returned or the values stored.
- `x = d.get(k)`: `V | None` for a dict of V.

A type is written only if all that is known agrees. The converter then checks each value against it, as it checks an
annotation of the program, so a type that does not fit is refused.
"""

from __future__ import annotations

import ast
from collections.abc import Iterable, Iterator
from typing import Union

from .tuple_values import called
from .type_guesses import Guesses, bound_texts, element, parse, parts

_CONTAINERS = {"list": 1, "dict": 2, "set": 1}
_LOWER = {"List": "list", "Dict": "dict", "Set": "set", "Tuple": "tuple", "FrozenSet": "frozenset"}
_UNTYPED = {
    "",
    "list",
    "dict",
    "set",
    "tuple",
    "frozenset",
    "deque",
    "defaultdict",
    "Counter",
    "Any",
    "object",
    "NoneType",
}
_COMPREHENSIONS = (ast.ListComp, ast.SetComp, ast.DictComp)
_STORES = {"append": 0, "add": 0, "appendleft": 0, "insert": 1}
_ROUNDS = 8  # A type found in one round can show another in the next.
_Function = Union[ast.FunctionDef, ast.Lambda]


def complete(annotation: ast.expr | None) -> str | None:
    """Return a type in one spelling, `list[int]` for `List[int]`, or None if a part of it is missing."""
    if isinstance(annotation, ast.Constant) and isinstance(annotation.value, str):
        annotation = parse(annotation.value)
    if annotation is None:
        return None
    if isinstance(annotation, ast.Constant):
        return "None" if annotation.value is None else None
    if isinstance(annotation, ast.BinOp):
        sides = [complete(annotation.left), complete(annotation.right)]
        return " | ".join(s for s in sides if s) if all(sides) else None
    if isinstance(annotation, ast.Subscript):
        name = _LOWER.get(last := ast.unparse(annotation.value).split(".")[-1], last)
        if name == "Callable":
            return ast.unparse(annotation)
        args = annotation.slice.elts if isinstance(annotation.slice, ast.Tuple) else [annotation.slice]
        found = [complete(a) for a in args]
        if not all(found):
            return None
        text = ", ".join(f for f in found if f)
        return f"{text} | None" if name == "Optional" else f"{name}[{text}]"
    name = ast.unparse(annotation).split(".")[-1]
    return None if _LOWER.get(name, name) in _UNTYPED else name


def _fits(written: ast.expr | None, found: ast.expr) -> bool:
    """Report whether `found` only fills in what `written` leaves out, as `list[dict[str, int]]` for `list[dict]`."""
    if complete(written) is not None:
        return complete(written) == complete(found)
    name, args = parts(written)
    held, given = parts(found)
    name, held = _LOWER.get(name, name), _LOWER.get(held, held)
    if name != held or name not in {*_CONTAINERS, "tuple"}:
        return False
    return not args or (len(args) == len(given) and all(map(_fits, args, given)))


def _is_bare(annotation: ast.expr | None) -> bool:
    """Report whether a list, dict or set in an annotation names no element type."""
    if annotation is None or complete(annotation) is not None:
        return False
    if isinstance(annotation, ast.Constant) and isinstance(annotation.value, str):
        annotation = parse(annotation.value)
    name, args = parts(annotation)
    if isinstance(annotation, ast.BinOp) or name == "Optional":
        return False
    return _LOWER.get(name, name) in _CONTAINERS and (not args or any(map(_is_bare, args)))


def _empty_kind(value: ast.AST | None) -> str | None:
    """Return "list", "dict" or "set" for an expression that makes an empty one."""
    if isinstance(value, ast.List) and not value.elts:
        return "list"
    if isinstance(value, ast.Dict) and not value.keys:
        return "dict"
    if isinstance(value, ast.Call) and not value.args and not value.keywords and called(value) in _CONTAINERS:
        return called(value)
    return None


def _is_none(value: ast.AST | None) -> bool:
    return isinstance(value, ast.Constant) and value.value is None


class _Found:
    """What the uses of a container show of its type."""

    def __init__(self) -> None:
        self.whole: set[str] = set()
        self.parts: list[set[str]] = [set(), set()]  # Of the elements, or of the keys and the values.
        self.weak: set[str] = set()  # Of the values, from `d.get(k, 0)`.
        self.unknown: list[tuple[int, ast.expr]] = []  # What is stored, and whose type nothing tells yet.


class InferredTypes:
    """The missing annotations of a module."""

    def __init__(self, tree: ast.Module) -> None:
        self._tree = tree

    def write(self) -> None:
        """Add the annotations to the tree, in place."""
        self._split_none()
        for _ in range(_ROUNDS):
            if not self._is_open() or not self._round():
                return

    def _is_open(self) -> bool:
        for node in ast.walk(self._tree):
            if isinstance(node, ast.Assign) and self._opens(node):
                return True
            if isinstance(node, (ast.arg, ast.AnnAssign)) and _is_bare(node.annotation):
                return True
            if isinstance(node, ast.FunctionDef) and _is_bare(node.returns):
                return True
        return False

    def _opens(self, node: ast.Assign) -> bool:
        """Report whether the value of an assignment leaves the type of its target open."""
        value = node.value
        if len(node.targets) != 1 or not isinstance(node.targets[0], (ast.Name, ast.Attribute)):
            return False
        return (
            _empty_kind(value) is not None
            or _is_none(value)
            or self._is_get(value)
            or (node in self._tree.body and self._is_display(value))
        )

    @staticmethod
    def _is_display(value: ast.expr) -> bool:
        """Report whether a value is a container of more than constants. The converter types the others."""
        if isinstance(value, _COMPREHENSIONS):
            return True
        shown = isinstance(value, (ast.List, ast.Dict, ast.Set))
        return shown and any(isinstance(n, (ast.Name, ast.Call)) for n in ast.walk(value))

    @staticmethod
    def _is_get(value: ast.expr) -> bool:
        named = isinstance(value, ast.Call) and isinstance(value.func, ast.Attribute) and value.func.attr == "get"
        return named and len(value.args) == 1 and not value.keywords  # type: ignore[attr-defined]

    def _split_none(self) -> None:
        """Write `a = b = None` as two assignments, for each has its own type."""
        for node in ast.walk(self._tree):
            for name in ("body", "orelse", "finalbody"):
                stmts = getattr(node, name, None)
                if isinstance(stmts, list):
                    setattr(node, name, [s for stmt in stmts for s in self._split(stmt)])

    @staticmethod
    def _split(stmt: ast.stmt) -> list[ast.stmt]:
        if not isinstance(stmt, ast.Assign) or len(stmt.targets) < 2 or not _is_none(stmt.value):
            return [stmt]
        if not all(isinstance(t, ast.Name) for t in stmt.targets):
            return [stmt]
        return [
            ast.copy_location(ast.Assign([t], ast.copy_location(ast.Constant(None), t)), stmt) for t in stmt.targets
        ]

    # One round.

    def _round(self) -> bool:
        self._guesses = Guesses(self._tree)
        self._parents = self._guesses.parents
        self._read_names()
        found = [self._assignment(n) for n in ast.walk(self._tree) if isinstance(n, ast.Assign) and self._opens(n)]
        written = [pair for pair in found if pair is not None]
        for stmt, annotation in written:
            target = stmt.targets[0]
            assert isinstance(target, (ast.Name, ast.Attribute))
            made = ast.AnnAssign(target, parse(annotation), stmt.value, int(isinstance(target, ast.Name)))
            self._replace(stmt, ast.copy_location(made, stmt))
        changed = bool(written)
        for node in ast.walk(self._tree):
            if isinstance(node, ast.FunctionDef):
                changed |= self._signature(node)
            elif isinstance(node, ast.AnnAssign) and _is_bare(node.annotation):
                kind = _LOWER.get(name := parts(node.annotation)[0], name)
                types = [self._typed(node.value)] if node.value is not None else []
                text = self._agreed(node.annotation, types) or self._container(node.target, kind)
                if text is not None and _fits(node.annotation, parse(text)):
                    node.annotation = self._at(text, node.annotation)
                    changed = True
        ast.fix_missing_locations(self._tree)
        return changed

    def _replace(self, old: ast.stmt, new: ast.stmt) -> None:
        for name in ("body", "orelse", "finalbody"):
            stmts = getattr(self._parents[id(old)], name, None)
            if isinstance(stmts, list) and old in stmts:
                stmts[stmts.index(old)] = new

    @staticmethod
    def _at(text: str, place: ast.expr) -> ast.expr:
        return ast.copy_location(parse(text), place)

    def _read_names(self) -> None:
        """Find each use of a name or field, and the function that binds each name."""
        self._uses: dict[tuple[object, str], list[ast.expr]] = {}
        self._hidden: set[tuple[object, str]] = set()  # Bound by a comprehension, a pattern or an except clause too.
        self._bound: dict[int, set[str]] = {}
        self._shared: dict[int, dict[str, bool]] = {}  # The names in `global` (True) and `nonlocal` (False).
        for node in ast.walk(self._tree):
            scope = self._guesses.scope(node)
            if isinstance(node, (ast.Global, ast.Nonlocal)):
                self._shared.setdefault(id(scope), {}).update(dict.fromkeys(node.names, isinstance(node, ast.Global)))
            elif isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
                self._bound.setdefault(id(scope), set()).add(node.id)
            elif isinstance(node, (ast.FunctionDef, ast.Lambda)):
                args = node.args
                given = [*args.posonlyargs, *args.args, *args.kwonlyargs, *filter(None, (args.vararg, args.kwarg))]
                self._bound.setdefault(id(node), set()).update(a.arg for a in given)
        for node in ast.walk(self._tree):
            if isinstance(node, ast.Name):
                self._uses.setdefault((self._home(node, node.id), node.id), []).append(node)
            elif isinstance(node, ast.Attribute):
                self._uses.setdefault(("", node.attr), []).append(node)
            targets = [node.target] if isinstance(node, ast.comprehension) else []
            names = [n.id for t in targets for n in ast.walk(t) if isinstance(n, ast.Name)]
            for name in [*names, *filter(None, bound_texts(node))]:
                self._hidden.add((self._home(node, name), name))

    def _home(self, node: ast.AST, name: str) -> int:
        """Return the id of the function that binds a name read at a node, or of the module."""
        scope: ast.AST = self._guesses.scope(node)
        while scope is not self._tree:
            shared = self._shared.get(id(scope), {})
            if shared.get(name):
                break
            if name in self._bound.get(id(scope), ()) and name not in shared:
                return id(scope)
            scope = self._guesses.scope(scope)
        return id(self._tree)

    def _places(self, target: ast.expr) -> list[ast.expr]:
        if isinstance(target, ast.Name):
            return self._uses.get((self._home(target, target.id), target.id), [])
        if isinstance(target, ast.Attribute):
            key = self._guesses.key(target)
            return [n for n in self._uses.get(("", target.attr), []) if self._guesses.key(n) == key]
        return []

    # Assignments.

    def _assignment(self, node: ast.Assign) -> tuple[ast.Assign, str] | None:
        target = node.targets[0]
        if not self._begins(node, target):
            return None
        text: str | None
        if _is_none(node.value):
            text = self._optional(target)
        elif self._is_get(node.value):
            text = self._looked_up(node.value)
        elif (kind := _empty_kind(node.value)) is not None:
            text = self._container(target, kind)
        else:
            text = complete(self._typed(node.value))
        return (node, text) if text is not None else None

    def _begins(self, node: ast.Assign, target: ast.expr) -> bool:
        """Report whether an assignment is the first of a variable that no annotation types."""
        if self._guesses.declared(target) is not None:
            return False
        if isinstance(target, ast.Attribute):
            method = self._guesses.scope(node)
            inside = isinstance(method, ast.FunctionDef) and method.name == "__init__" and node in method.body
            earlier = [n for n in self._places(target) if n.lineno < node.lineno and self._guesses.scope(n) is method]
            return inside and ast.unparse(target.value) == "self" and not earlier
        if not isinstance(target, ast.Name) or isinstance(self._parents[id(node)], ast.ClassDef):
            return False
        home = self._home(target, target.id)
        if home != id(self._guesses.scope(node)) or (home, target.id) in self._hidden:
            return False
        stores = [n for n in self._uses[home, target.id] if isinstance(n.ctx, ast.Store)]  # type: ignore[attr-defined]
        here = [n for n in stores if id(self._guesses.scope(n)) == home]
        return min(here, key=lambda n: (n.lineno, n.col_offset)) is target

    def _joined(self, types: set[str | None]) -> str | None:
        """Return the one type, or the nearest class that all of the classes are or inherit from."""
        lines = [self._guesses.line(t) if t is not None else [] for t in types]
        if len(lines) == 1:
            return next(iter(types))
        return next((c for c in lines[0] if all(c in line for line in lines)), None) if lines else None

    def _typed(self, value: ast.expr) -> ast.expr | None:
        """Return the type of a value. Every element of a display must have the same."""
        if isinstance(value, (ast.List, ast.Set)):
            only = self._joined({complete(self._typed(e)) for e in value.elts})
            return parse(f"{'list' if isinstance(value, ast.List) else 'set'}[{only}]") if only else None
        if isinstance(value, ast.Dict):
            key = self._joined({complete(self._typed(k)) if k is not None else None for k in value.keys})
            held = self._joined({complete(self._typed(v)) for v in value.values})
            return parse(f"dict[{key}, {held}]") if key and held else None
        if isinstance(value, (ast.IfExp, ast.BoolOp)):
            sides = [value.body, value.orelse] if isinstance(value, ast.IfExp) else value.values
            text = self._joined({complete(self._typed(s)) for s in sides if _empty_kind(s) is None})
            return parse(text) if text else None
        return self._guesses.of(value)

    def _text(self, value: ast.expr) -> str | None:
        """Return the type of a value, or None if it is unknown or may be None."""
        text = complete(self._typed(value))
        return None if text is None or "None" in text.split(" | ") else text

    def _looked_up(self, value: ast.expr) -> str | None:
        assert isinstance(value, ast.Call) and isinstance(value.func, ast.Attribute)
        name, args = parts(self._guesses.of(value.func.value))
        if _LOWER.get(name, name) not in ("dict", "defaultdict") or len(args) != 2:
            return None
        held = complete(args[1])
        return None if held is None or "None" in held.split(" | ") else f"{held} | None"

    def _optional(self, target: ast.expr) -> str | None:
        """Return `T | None` for a variable that starts as None and is only given a T."""
        stored = [
            (how, value)
            for place in self._places(target)
            if isinstance(getattr(place, "ctx", None), ast.Store)
            for how, value in self._guesses.bindings(place)
            if not (how == "" and _is_none(value))
        ]
        types = [complete(self._guesses.part(how, value)) for how, value in stored]
        only = self._joined({t.removesuffix(" | None") for t in types if t is not None})
        if only is None:
            return None
        if None in types:
            self._guesses.declare(target, parse(only))  # `best = max(best, x)` reads the variable itself.
            again = {complete(self._guesses.part(how, value)) for how, value in stored}
            self._guesses.undeclare(target)
            if any(t is None or self._joined({t.removesuffix(" | None"), only}) != only for t in again):
                return None
        return f"{only} | None"

    # Containers.

    def _container(self, target: ast.expr, kind: str) -> str | None:
        return self._settled(target, kind, self._places(target)) if kind in _CONTAINERS else None

    def _settled(self, target: ast.expr, kind: str, places: list[ast.expr]) -> str | None:
        """Return the type of a container that the program reads and changes at `places`."""
        found = _Found()
        for place in places:
            self._look(place, kind, found)
        if found.whole:
            return next(iter(found.whole)) if len(found.whole) == 1 else None
        needed = [set(filter(None, [self._joined(set(types))])) for types in found.parts[: _CONTAINERS[kind]]]
        needed[-1] = needed[-1] or found.weak
        if not needed[-1] and (inner := self._inner(target, kind, places, found)) is not None:
            needed[-1] = {inner}
            found.unknown = [(at, v) for at, v in found.unknown if _empty_kind(v) is None]
        if any(len(types) != 1 for types in needed):
            return None
        text = f"{kind}[{', '.join(next(iter(types)) for types in needed)}]"
        if found.unknown:
            self._guesses.declare(target, parse(text))  # `d[k] = d.get(k, 0) + 1` reads the variable itself.
            agree = all(self._agrees(value, needed[at]) for at, value in found.unknown)
            self._guesses.undeclare(target)
            return text if agree else None
        return text

    def _agrees(self, value: ast.expr, types: set[str]) -> bool:
        kind = _empty_kind(value)
        return kind == parts(parse(next(iter(types))))[0] if kind else self._text(value) in types

    def _inner(self, target: ast.expr, kind: str, places: list[ast.expr], found: _Found) -> str | None:
        """Return the type of the empty containers that are stored in a container, as in `d[k] = []`."""
        kinds = {_empty_kind(value) for at, value in found.unknown if at == _CONTAINERS[kind] - 1} - {None}
        if len(kinds) != 1:
            return None
        held: list[ast.expr] = []
        for place in places:
            parent = self._parents.get(id(place))
            if isinstance(parent, ast.Subscript) and parent.value is place and isinstance(parent.ctx, ast.Load):
                held.append(parent)
            call = self._parents.get(id(parent))
            if isinstance(parent, ast.Attribute) and parent.attr == "setdefault" and isinstance(call, ast.Call):
                held.append(call)
        return self._settled(target, str(kinds.pop()), held)

    def _look(self, place: ast.expr, kind: str, found: _Found) -> None:
        """Note what one use of a container shows."""
        parent = self._parents.get(id(place))
        self._note_whole(self._guesses.expected(place), kind, found)
        if isinstance(parent, ast.Assign) and place in parent.targets:
            self._note_whole(self._typed(parent.value), kind, found)
        elif isinstance(parent, ast.AugAssign) and parent.target is place:
            self._note_whole(self._typed(parent.value), kind, found)
        elif isinstance(parent, ast.Subscript) and parent.value is place:
            self._note_entry(parent, kind, found)
        elif isinstance(parent, ast.Attribute):
            call = self._parents.get(id(parent))
            if isinstance(call, ast.Call) and call.func is parent:
                self._note_call(call, parent.attr, kind, found)

    @staticmethod
    def _note_whole(annotation: ast.expr | None, kind: str, found: _Found) -> None:
        name = parts(annotation)[0]
        text = complete(annotation)
        if text is not None and _LOWER.get(name, name) == kind:
            found.whole.add(text.removesuffix(" | None"))

    def _note(self, at: int, value: ast.expr, found: _Found) -> None:
        text = self._text(value)
        if text is None:
            found.unknown.append((at, value))
        else:
            found.parts[at].add(text)

    def _note_entry(self, entry: ast.Subscript, kind: str, found: _Found) -> None:
        """Note `xs[i] = v` and `d[k] += v`."""
        holder = self._parents.get(id(entry))
        if isinstance(entry.slice, ast.Slice) or kind == "set":
            return
        stores = isinstance(holder, (ast.Assign, ast.AugAssign)) and not isinstance(entry.ctx, ast.Load)
        if kind == "dict" and stores:
            self._note(0, entry.slice, found)
        if stores and isinstance(holder, ast.Assign) and entry in holder.targets:
            self._note(_CONTAINERS[kind] - 1, holder.value, found)
        elif stores and isinstance(holder, ast.AugAssign) and isinstance(holder.op, ast.Add):
            self._note(_CONTAINERS[kind] - 1, holder.value, found)

    def _note_call(self, call: ast.Call, method: str, kind: str, found: _Found) -> None:
        args = call.args
        if kind == "dict":
            if method == "setdefault" and len(args) == 2:
                self._note(0, args[0], found)
                self._note(1, args[1], found)
            elif method == "get" and len(args) == 2 and (text := self._text(args[1])) is not None:
                found.weak.add(text)
            elif method == "update" and len(args) == 1:
                self._note_whole(self._typed(args[0]), kind, found)
        elif method in _STORES and len(args) == _STORES[method] + 1:
            self._note(0, args[-1], found)
        elif method in ("extend", "update") and len(args) == 1:
            text = complete(element(self._typed(args[0])))
            if text is not None and "None" not in text.split(" | "):
                found.parts[0].add(text)

    # Bare annotations.

    def _signature(self, function: ast.FunctionDef) -> bool:
        """Fill in the bare annotations of a function."""
        changed = False
        args = function.args
        for arg in [*args.posonlyargs, *args.args, *args.kwonlyargs]:
            if not _is_bare(arg.annotation) or arg.annotation is None:
                continue
            given = [self._typed(v) for v in self._given(function, arg)]
            text = self._agreed(arg.annotation, given)
            if text is None and not any(map(complete, given)):  # The calls do not know either.
                uses = self._uses.get((id(function), arg.arg), [])
                kind = _LOWER.get(name := parts(arg.annotation)[0], name)
                text = self._settled(ast.Name(arg.arg, ast.Load()), kind, uses) if uses else None
            if text is not None and _fits(arg.annotation, parse(text)):
                arg.annotation = self._at(text, arg.annotation)
                changed = True
        if _is_bare(function.returns) and function.returns is not None:
            returned = [
                self._typed(n.value)
                for n in ast.walk(function)
                if isinstance(n, ast.Return) and n.value is not None and self._guesses.scope(n) is function
            ]
            if (text := self._agreed(function.returns, returned)) is not None:
                function.returns = self._at(text, function.returns)
                changed = True
        return changed

    def _given(self, function: ast.FunctionDef, arg: ast.arg) -> Iterator[ast.expr]:
        """Yield what the calls of a function give for a parameter."""
        params = [*function.args.posonlyargs, *function.args.args]
        if isinstance(self._parents[id(function)], ast.ClassDef) and params and params[0].arg in ("self", "cls"):
            params = params[1:]
        for node in ast.walk(self._tree):
            if not isinstance(node, ast.Call) or self._guesses.callee(node) is not function:
                continue
            yield from (k.value for k in node.keywords if k.arg == arg.arg)
            if arg in params and params.index(arg) < len(node.args):
                value = node.args[params.index(arg)]
                if not any(isinstance(a, ast.Starred) for a in node.args[: params.index(arg) + 1]):
                    yield value

    @staticmethod
    def _agreed(written: ast.expr, types: Iterable[ast.expr | None]) -> str | None:
        """Return the one type that values have, if it fills in a bare annotation. Unknown ones say nothing."""
        known = {text for t in types if t is not None and _fits(written, t) and (text := complete(t)) is not None}
        return known.pop() if len(known) == 1 else None
