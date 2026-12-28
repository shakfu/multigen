"""`defaultdict`, `Counter` and `deque` as classes of the module, written in Python and converted like the program's own.

Each element type gets its own class: `deque[int]` becomes `mgen_deque_int`. References, operators, printing and the
cycle collector then work as for any class. `rewrite_collections` runs before the converter knows any type, so
annotations and `Guesses` type the constructors. ClassOperators finishes the work where it knows the types.

A deque is a list and the index of its first element. popleft() moves the index, and drops the unused front once it is
half of the list, so it takes constant time on average.
"""

from __future__ import annotations

import ast
import re
from dataclasses import dataclass, field
from typing import Union

from ..errors import UnsupportedFeatureError
from .inheritance import NEUTRAL_BASES, refusal
from .tuple_values import called
from .type_guesses import Guesses, element, parse, parts, without_none

DATA = "data"
_Comprehension = Union[ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp]
UNBOUNDED = -(2**62)
_KINDS = {"defaultdict": "defaultdict", "DefaultDict": "defaultdict", "Counter": "Counter", "deque": "deque"}
_KINDS["Deque"] = "deque"
_DEFAULTS = {"int": "0", "float": "0.0", "bool": "False", "str": "''", "list": "[]", "dict": "{}", "set": "set()"}
# The methods of a dict that a defaultdict and a Counter share.
SHARED = frozenset({"get", "keys", "values", "items", "pop", "setdefault", "clear"})
# What changes the length of a deque.
_CHANGES = {"append", "appendleft", "extend", "extendleft", "pop", "popleft", "remove", "insert", "clear"}
_CHANGES |= {"rotate", "reverse"}
_CONSUMERS = {"list", "sorted", "set", "sum", "min", "max", "any", "all", "enumerate", "zip", "reversed", "tuple"}
_OPERATORS = {ast.Add: "add", ast.Sub: "sub", ast.BitAnd: "and", ast.BitOr: "or"}

_MAPPING = """
class {name}:
    def __init__(self{kind}) -> None:
        self.data: dict[{K}, {V}] = {{}}{store}
    def __setitem__(self, key: {K}, value: {V}) -> None:
        self.data[key] = value
    def __contains__(self, key: {K}) -> bool:
        return key in self.data
    def __len__(self) -> int:
        return len(self.data)
    def __iter__(self) -> Iterator[{K}]:
        return iter(self.data)
"""
_DEFAULTDICT = """
    def __delitem__(self, key: {K}) -> None:
        del self.data[key]
    def mgen_fill(self, data: dict[{K}, {V}]) -> {name}:
        self.data.update(data)
        return self
    def copy(self) -> {name}:
        return {name}({given}).mgen_fill(self.data)
"""
_COUNTER = """
    def __getitem__(self, key: {K}) -> int:
        return self.data.get(key, 0)
    def __delitem__(self, key: {K}) -> None:
        if key in self.data:
            del self.data[key]
    def update(self, keys: list[{K}]) -> None:
        for key in keys:
            self.data[key] = self.data.get(key, 0) + 1
    def subtract(self, keys: list[{K}]) -> None:
        for key in keys:
            self.data[key] = self.data.get(key, 0) - 1
    def mgen_fill(self, keys: list[{K}]) -> {name}:
        for key in keys:
            self.data[key] = self.data.get(key, 0) + 1
        return self
    def mgen_merge(self, data: dict[{K}, int], sign: int = 1) -> {name}:
        for key, count in data.items():
            self.data[key] = self.data.get(key, 0) + count * sign
        return self
    def mgen_positive(self) -> {name}:
        dropped = [key for key, count in self.data.items() if count <= 0]
        for key in dropped:
            del self.data[key]
        return self
    def copy(self) -> {name}:
        return {name}().mgen_merge(self.data)
    def most_common(self, n: int = 9223372036854775807) -> list[tuple[{K}, int]]:
        ranked = sorted([(key, count) for key, count in self.data.items()], key=lambda pair: pair[1], reverse=True)
        return ranked[:max(n, 0)]
    def total(self) -> int:
        return sum(self.data.values())
    def elements(self) -> list[{K}]:
        found: list[{K}] = []
        for key, count in self.data.items():
            for _ in range(count):
                found.append(key)
        return found
    def __add__(self, other: {name}) -> {name}:
        return {name}().mgen_merge(self.data).mgen_merge(other.data).mgen_positive()
    def __sub__(self, other: {name}) -> {name}:
        return {name}().mgen_merge(self.data).mgen_merge(other.data, -1).mgen_positive()
    def __or__(self, other: {name}) -> {name}:
        made = {name}().mgen_merge(self.data)
        for key, count in other.data.items():
            if count > made.data.get(key, 0):
                made.data[key] = count
        return made.mgen_positive()
    def __and__(self, other: {name}) -> {name}:
        made = {name}()
        for key, count in self.data.items():
            made.data[key] = min(count, other.data.get(key, 0))
        return made.mgen_positive()
    def __pos__(self) -> {name}:
        return {name}().mgen_merge(self.data).mgen_positive()
    def __neg__(self) -> {name}:
        return {name}().mgen_merge(self.data, -1).mgen_positive()
    def __iadd__(self, other: {name}) -> {name}:
        return self.mgen_merge(other.data).mgen_positive()
    def __isub__(self, other: {name}) -> {name}:
        return self.mgen_merge(other.data, -1).mgen_positive()
    def __ior__(self, other: {name}) -> {name}:
        for key, count in other.data.items():
            if count > self.data.get(key, 0):
                self.data[key] = count
        return self.mgen_positive()
    def __iand__(self, other: {name}) -> {name}:
        for key, count in self.data.items():
            self.data[key] = min(count, other.data.get(key, 0))
        return self.mgen_positive()
    def __eq__(self, other: {name}) -> bool:
        for key, count in self.data.items():
            if other.data.get(key, 0) != count:
                return False
        for key, count in other.data.items():
            if self.data.get(key, 0) != count:
                return False
        return True
"""
_DEQUE = """
class {name}:
    def __init__(self, maxlen: int = {unbounded}) -> None:
        self.data: list[{K}] = []
        self.head = 0
        self.changes = 0
        self.limit = maxlen
        if maxlen < 0 and maxlen != {unbounded}:
            raise ValueError("maxlen must be non-negative")
    def append(self, item: {K}) -> None:
        self.changes += 1
        self.data.append(item){trim_left}
    def appendleft(self, item: {K}) -> None:
        self.changes += 1
        if self.head == 0:
            self.head = len(self.data) + 4
            grown: list[{K}] = []
            for _ in range(self.head):
                grown.append(item)
            grown.extend(self.data)
            self.data = grown
        self.head -= 1
        self.data[self.head] = item{trim_right}
    def popleft(self) -> {K}:
        if self.head == len(self.data):
            raise IndexError("pop from an empty deque")
        self.changes += 1
        item = self.data[self.head]
        self.head += 1
        if self.head == len(self.data):
            self.data.clear()
            self.head = 0
        elif self.head >= 32 and self.head * 2 >= len(self.data):
            self.data = self.data[self.head:]
            self.head = 0
        return item
    def pop(self) -> {K}:
        if self.head == len(self.data):
            raise IndexError("pop from an empty deque")
        self.changes += 1
        return self.data.pop()
    def extend(self, items: list[{K}]) -> None:
        for item in items:
            self.append(item)
    def extendleft(self, items: list[{K}]) -> None:
        for item in items:
            self.appendleft(item)
    def mgen_fill(self, items: list[{K}]) -> {name}:
        for item in items:
            self.append(item)
        return self
    def mgen_rest(self) -> list[{K}]:
        return self.data[self.head:]
    def mgen_set(self, items: list[{K}]) -> None:
        self.data = items
        self.head = 0
        self.changes += 1
    def mgen_maxlen(self) -> Optional[int]:
        if self.limit < 0:
            return None
        return self.limit
    def mgen_at(self, i: int) -> int:
        size = len(self.data) - self.head
        if i < -size or i >= size:
            raise IndexError("deque index out of range")
        return self.head + (i if i >= 0 else i + size)
    def clear(self) -> None:
        self.data.clear()
        self.head = 0
        self.changes += 1
    def __len__(self) -> int:
        return len(self.data) - self.head
    def __getitem__(self, i: int) -> {K}:
        return self.data[self.mgen_at(i)]
    def __setitem__(self, i: int, item: {K}) -> None:
        self.data[self.mgen_at(i)] = item
    def __delitem__(self, i: int) -> None:
        del self.data[self.mgen_at(i)]
        self.changes += 1
    def __contains__(self, item: {K}) -> bool:
        return item in self.mgen_rest()
    def index(self, item: {K}) -> int:
        items = self.mgen_rest()
        if item not in items:
            raise ValueError("the element is not in deque")
        return items.index(item)
    def count(self, item: {K}) -> int:
        return self.mgen_rest().count(item)
    def remove(self, item: {K}) -> None:
        items = self.mgen_rest()
        if item not in items:
            raise ValueError("the element is not in deque")
        items.remove(item)
        self.mgen_set(items)
    def insert(self, i: int, item: {K}) -> None:
        if self.limit >= 0 and len(self.data) - self.head >= self.limit:
            raise IndexError("deque already at its maximum size")
        items = self.mgen_rest()
        items.insert(i, item)
        self.mgen_set(items)
    def rotate(self, n: int = 1) -> None:
        size = len(self.data) - self.head
        if size < 2:
            return
        self.changes += 1
        steps = n % size
        if steps * 2 <= size:
            for _ in range(steps):
                self.appendleft(self.pop())
        else:
            for _ in range(size - steps):
                self.append(self.popleft())
    def reverse(self) -> None:
        self.data = self.mgen_rest()[::-1]
        self.head = 0
    def copy(self) -> {name}:
        return {name}(self.limit).mgen_fill(self.mgen_rest())
    def __iadd__(self, items: list[{K}]) -> {name}:
        return self.mgen_fill(items)
    def __add__(self, other: {name}) -> {name}:
        return self.copy().mgen_fill(other.mgen_rest())
    def __eq__(self, other: {name}) -> bool:
        return self.mgen_rest() == other.mgen_rest()
    def __repr__(self) -> str:
        if self.limit >= 0:
            return f"deque({{self.mgen_rest()}}, maxlen={{self.limit}})"
        return f"deque({{self.mgen_rest()}})"
"""
_TRIM_LEFT = """
        if self.limit >= 0 and len(self.data) - self.head > self.limit:
            self.popleft()"""
_TRIM_RIGHT = """
        if self.limit >= 0 and len(self.data) - self.head > self.limit:
            self.data.pop()"""
_REPR_COUNTER = """
    def __repr__(self) -> str:
        if not self.data:
            return "Counter()"
        ranked = {{key: count for key, count in self.most_common()}}
        return f"Counter({{ranked}})"
"""


@dataclass
class Collection:
    """One type such as `defaultdict[str, int]`, and the class that implements it."""

    kind: str
    types: list[str]
    name: str
    text: str
    defaults: list[str] = field(default_factory=list)  # The default value of each factory it is made with.
    shown: list[str] = field(default_factory=list)  # How Python shows each factory, without the address of a function.


class Collections(ast.NodeTransformer):
    """Rewrites the constructors and annotations of a module, and adds the classes."""

    def __init__(self, tree: ast.Module) -> None:
        self.found: dict[str, Collection] = {}  # By the text of the type.
        self._tree = tree
        self._loops = 0
        if not self._take_imports():
            return
        self._attributes = {n.attr for n in ast.walk(tree) if isinstance(n, ast.Attribute)}
        self._operators = {type(n.op) for n in ast.walk(tree) if isinstance(n, (ast.BinOp, ast.UnaryOp, ast.AugAssign))}
        self._tests = {type(op) for n in ast.walk(tree) if isinstance(n, ast.Compare) for op in n.ops}
        self._functions = {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}
        self._bounded = any(isinstance(n, ast.keyword) and n.arg == "maxlen" for n in ast.walk(tree)) or any(
            isinstance(n, ast.Call) and called(n) == "deque" and len(n.args) > 1 for n in ast.walk(tree)
        )
        self._classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        self._guesses = Guesses(tree)
        self._kept = list(ast.walk(tree))  # The tables go by id(), which a node made later could take over.
        self._written = {id(n) for n in self._kept}
        self._types: dict[int, ast.expr] = {}  # The type of each constructor call.
        self._read_types()
        self._guesses.settle(tree)
        self._changers = self._find_changers()
        self.visit(tree)
        self._replace_annotations(tree)
        made: list[ast.stmt] = []
        done: set[str] = set()
        while todo := [c for c in self.found.values() if c.name not in done]:
            for collection in todo:
                done.add(collection.name)
                made += self._source(collection)
        tree.body[:0] = made

    def by_class(self) -> dict[str, Collection]:
        """Return each collection by the name of its class."""
        return {c.name: c for c in self.found.values()}

    def has_data(self, name: str) -> bool:
        """Report whether a class is that of a defaultdict or Counter."""
        return any(c.name == name and c.kind != "deque" for c in self.found.values())

    def readable(self, message: str) -> str:
        """Return a diagnostic with the types of the program for the generated names."""
        for collection in sorted(self.found.values(), key=lambda c: len(c.name), reverse=True):
            message = re.sub(rf"\b{collection.name}\b\*?", collection.text, message)
        return message

    def _find_changers(self) -> set[str]:
        """Name the methods that change the length of a deque, and the functions that may call one."""
        found = set(_CHANGES)
        calls: dict[str, set[str]] = {}
        for node in ast.walk(self._tree):
            if isinstance(node, ast.FunctionDef):
                names = calls.setdefault(node.name, set())
                names |= {ast.unparse(n.func).split(".")[-1] for n in ast.walk(node) if isinstance(n, ast.Call)}
                if any(self._changes_deque(n) for n in ast.walk(node)):
                    found.add(node.name)
        while more := {name for name in calls.keys() - found if calls[name] & found}:
            found |= more
        return found

    def _changes_deque(self, node: ast.AST) -> bool:
        if isinstance(node, ast.AugAssign):
            return self._kind(node.target) == "deque"
        targets = node.targets if isinstance(node, ast.Delete) else []
        return any(isinstance(t, ast.Subscript) and self._kind(t.value) == "deque" for t in targets)

    # Imports

    def _take_imports(self) -> bool:
        """Remove the imports of the three names, and write every use of them as a plain name."""
        names: dict[str, str] = {}
        modules: set[str] = set()
        for stmt in list(self._tree.body):
            if isinstance(stmt, ast.ImportFrom) and stmt.module in ("collections", "typing"):
                names.update({a.asname or a.name: _KINDS[a.name] for a in stmt.names if a.name in _KINDS})
                stmt.names = [a for a in stmt.names if a.name not in _KINDS]
                if not stmt.names:
                    self._tree.body.remove(stmt)
            elif isinstance(stmt, ast.Import):
                modules |= {a.asname or a.name for a in stmt.names if a.name in ("collections", "typing")}
                stmt.names = [a for a in stmt.names if a.name != "collections"]
                if not stmt.names:
                    self._tree.body.remove(stmt)

        class Rename(ast.NodeTransformer):
            used = bool(names)

            def visit_Name(self, node: ast.Name) -> ast.expr:
                if node.id in names:
                    node.id = names[node.id]
                return node

            def visit_Call(self, node: ast.Call) -> ast.expr:
                self.generic_visit(node)
                if isinstance(node.func, ast.Subscript) and ast.unparse(node.func.value) in _KINDS.values():
                    setattr(node, "written", node.func)  # noqa: B010
                    node.func = node.func.value
                return node

            def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
                self.generic_visit(node)
                if isinstance(node.value, ast.Name) and node.value.id in modules and node.attr in _KINDS:
                    self.used = True
                    return ast.copy_location(ast.Name(_KINDS[node.attr], ast.Load()), node)
                return node

        rename = Rename()
        rename.visit(self._tree)
        return rename.used

    # Types

    def _read_types(self) -> None:
        """Type each constructor in source order, then each place that a defaultdict or Counter reaches as a dict."""
        calls = [n for n in ast.walk(self._tree) if isinstance(n, ast.Call) and called(n) in _KINDS.values()]
        calls.sort(key=lambda n: (n.lineno, n.col_offset))
        for call in calls:
            self._type_of(call, self._guesses.expected(call))
        changed = True
        while changed:
            changed = False
            for node in ast.walk(self._tree):
                if not isinstance(node, (ast.Name, ast.Attribute, ast.Call)) or not isinstance(
                    getattr(node, "ctx", ast.Load()), ast.Load
                ):
                    continue
                expected = without_none(self._guesses.expected(node))
                if isinstance(expected, ast.Subscript) and parts(expected)[0] in ("dict", "Dict"):
                    held = self._types.get(id(node)) or self._guesses.of(node)
                    if parts(held)[0] in ("defaultdict", "Counter"):
                        changed |= self._becomes(expected, held)

    def _becomes(self, declared: ast.Subscript, held: ast.expr | None) -> bool:
        """Declare a place as the collection it holds: a function that is given a defaultdict changes one."""
        if not isinstance(held, ast.Subscript) or id(declared) not in self._written:
            return False
        declared.value, declared.slice = held.value, held.slice
        return True

    def _type_of(self, call: ast.Call, expected: ast.expr | None) -> ast.expr:
        """Find the type of a constructor call, and note it for the target it is assigned to."""
        if id(call) in self._types:
            return self._types[id(call)]
        kind = called(call)
        expected = getattr(call, "written", None) or without_none(expected)
        name, args = parts(expected)
        if name not in (kind, "dict", "Dict", "Mapping", "MutableMapping"):
            args = []
        if name in ("dict", "Dict") and kind == "Counter":
            args = args[:1]
        parent = self._guesses.parents.get(id(call))
        target = None
        if isinstance(parent, (ast.Assign, ast.AnnAssign)):
            target = parent.targets[0] if isinstance(parent, ast.Assign) else parent.target
        types = args or self._inferred(call, kind, target)
        if not types:
            shape = "[K, V]" if kind == "defaultdict" else "[T]"
            shown = ast.unparse(target) if target is not None else "it"
            raise refusal(call, f"{ast.unparse(call)}: annotate {shown} as {kind}{shape} with its types")
        found = parse(f"{kind}[{', '.join(map(ast.unparse, types))}]")
        if kind == "defaultdict":
            found = self._with_default(call, types)
        self._types[id(call)] = found
        self._guesses.note(call, found)
        if isinstance(expected, ast.Subscript) and args:
            self._becomes(expected, found)
        elif isinstance(parent, ast.AnnAssign):
            parent.annotation = found
        if target is not None and not isinstance(target, ast.Subscript):
            self._guesses.declare(target, found)
        return found

    def _with_default(self, call: ast.Call, types: list[ast.expr]) -> ast.expr:
        """Type the constructors within the factory of a defaultdict, whose type its values take."""
        made = self._factory(call)
        if isinstance(made, ast.Call) and called(made) in _KINDS.values():
            self._guesses.parents.setdefault(id(made), call)
            types = [types[0], self._type_of(made, types[1])]
        return parse(f"defaultdict[{', '.join(map(ast.unparse, types))}]")

    def _factory(self, call: ast.Call) -> ast.expr:
        """Return the default value that the factory of a defaultdict makes."""
        given = call.args[0] if call.args else None
        if (known := getattr(call, "default", None)) is not None:
            return known  # type: ignore[no-any-return]
        if isinstance(given, ast.Lambda) and not ast.unparse(given.args):
            made = given.body
        elif isinstance(given, ast.Name) and given.id in _DEFAULTS and given.id not in self._functions:
            made = parse(_DEFAULTS[given.id])
        elif isinstance(given, ast.Name) and (given.id in self._functions or given.id in ("Counter", "deque")):
            made = ast.Call(given, [], [])
        else:
            raise refusal(call, f"{ast.unparse(call)}: the factory must be a type, a function or a lambda")
        scope = self._guesses.scope(call)
        for node in ast.walk(made):
            ast.copy_location(node, call)
            if isinstance(node, ast.Name) and isinstance(scope, ast.FunctionDef) and self._is_local(node.id, scope):
                raise refusal(call, f"{ast.unparse(call)}: the factory reads the local variable '{node.id}'")
        setattr(call, "default", made)  # noqa: B010
        return made

    @staticmethod
    def _is_local(name: str, scope: ast.FunctionDef) -> bool:
        return name in {a.arg for a in ast.walk(scope.args) if isinstance(a, ast.arg)} or any(
            isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Store) for n in ast.walk(scope)
        )

    def _inferred(self, call: ast.Call, kind: str, target: ast.expr | None) -> list[ast.expr]:
        """Infer the type arguments from what the constructor is given, else from how its target is used."""
        source = call.args[-1] if len(call.args) > (kind == "defaultdict") else None
        if kind == "deque" and call.args:
            source = call.args[0]
        if source is not None:
            _, args = parts(held := self._guesses.of(source))
            if kind == "defaultdict" and len(args) == 2:
                return args
            if kind != "defaultdict" and (found := element(held)) is not None:
                return [found]
        if kind == "Counter" and call.keywords:
            return [parse("str")]
        if target is None or isinstance(target, ast.Subscript):
            return []
        places = [use for use, _ in self._guesses.uses(target)]
        return parts(self._used_as(kind, self._factory(call) if kind == "defaultdict" else None, places))[1]

    def _used_as(self, kind: str, made: ast.expr | None, held: list[ast.expr]) -> ast.expr | None:
        """Infer a container type from the expressions that hold one, and `made`, the default of a defaultdict."""
        keys: list[ast.expr] = []
        entries: list[ast.expr] = []
        stored: list[ast.expr] = []
        for use in held:
            holder = self._guesses.parents.get(id(use))
            outer = self._guesses.parents.get(id(holder))
            if isinstance(holder, ast.Subscript) and use is holder.value:
                entries.append(holder)
                if isinstance(outer, (ast.Assign, ast.AugAssign)):
                    stored.append(outer.value)
                if kind in ("list", "deque"):
                    keys += stored[-1:]
                else:
                    keys.append(holder.slice)
            elif isinstance(holder, ast.Attribute) and isinstance(outer, ast.Call) and outer.args:
                if holder.attr in ("append", "appendleft", "add"):
                    keys.append(outer.args[0])
                elif holder.attr in ("extend", "extendleft", "update", "subtract"):
                    if (found := element(self._guesses.of(outer.args[0]))) is not None:
                        return parse(f"{kind}[{ast.unparse(found)}]")
        item = self._first(keys)
        if kind not in ("dict", "defaultdict"):
            return parse(f"{kind}[{ast.unparse(item)}]") if item is not None else None
        value = self._first(stored)
        if made is not None:
            name = ast.unparse(made)
            of = {"[]": "list", "{}": "dict", "set()": "set"}.get(name) or called(made)
            if of in ("list", "dict", "set", *_KINDS.values()):
                inner = self._factory(made) if isinstance(made, ast.Call) and of == "defaultdict" else None
                value = self._used_as(of, inner, entries) or value
            else:
                value = self._guesses.of(made) or value
        both = item is not None and value is not None
        return parse(f"{kind}[{ast.unparse(item)}, {ast.unparse(value)}]") if both else None  # type: ignore[arg-type]

    def _first(self, exprs: list[ast.expr]) -> ast.expr | None:
        return next((t for e in exprs if (t := self._guesses.of(e)) is not None), None)

    # Calls

    def visit_Call(self, node: ast.Call) -> ast.expr:
        kind = called(node)
        if kind in _KINDS.values():
            return self._construct(node)
        self._check_elements(node)
        receiver = node.func.value if isinstance(node.func, ast.Attribute) else None
        held = parts(self._guesses.of(receiver))[0] if receiver is not None else ""
        if receiver is not None and held in ("Counter", "defaultdict") and node.keywords and not node.args:
            if node.func.attr in ("update", "subtract"):  # type: ignore[attr-defined]
                values = ast.Dict([ast.Constant(k.arg) for k in node.keywords], [k.value for k in node.keywords])
                node.args, node.keywords = [ast.copy_location(values, node)], []
        joins = isinstance(node.func, ast.Attribute) and node.func.attr == "join"
        if called(node) in _CONSUMERS or joins:
            node.args = [self._walked(a) for a in node.args]
        given = [self._mapping(a) for a in node.args]
        lists = [self._listed(a) for a in node.args]
        if held in ("Counter", "deque"):
            node.args = [
                self._walked(a) if self._kind(a) == "deque" and self._takes_all(node) else a for a in node.args
            ]
        self.generic_visit(node)
        if isinstance(node.func, ast.Attribute) and len(node.args) == 1:
            name = node.func.attr
            if held == "Counter" and name in ("update", "subtract"):
                if given[0]:
                    node.func.attr = "mgen_merge"
                    node.args = [self._data(node.args[0], given[0]), ast.Constant(1 if name == "update" else -1)]
                elif not lists[0]:
                    node.args = [self._as_list(node.args[0])]
            elif held == "Counter" and name == "most_common" and ast.unparse(node.args[0]) == "None":
                node.args = []
            elif held == "defaultdict" and name == "update":
                node.args = [self._data(node.args[0], given[0])]
                node.func.value = self._data(node.func.value, held)
            elif held == "deque" and name in ("extend", "extendleft") and not lists[0]:
                node.args = [self._as_list(node.args[0])]
        if called(node) == "dict" and len(node.args) == 1:
            node.args = [self._data(node.args[0], given[0])]
        if isinstance(node.func, ast.Attribute) and held in ("Counter", "defaultdict") and node.func.attr in SHARED:
            node.func.value = self._data(node.func.value, held)
        return ast.fix_missing_locations(node)

    def visit_For(self, node: ast.For) -> list[ast.stmt]:
        """Check after each step of a loop over a deque that the body did not change its length, as Python does."""
        how = called(node.iter) if isinstance(node.iter, ast.Call) else ""
        call = node.iter if how in ("enumerate", "reversed", "zip") else None
        args = call.args if isinstance(call, ast.Call) else [node.iter]
        calls = [n for s in node.body for n in ast.walk(s) if isinstance(n, ast.Call)]
        names = {n.func.attr if isinstance(n.func, ast.Attribute) else called(n) for n in calls}
        changes = names & self._changers or any(
            self._changes_deque(n) or (isinstance(n, ast.Subscript) and isinstance(n.ctx, ast.Store))
            for s in node.body
            for n in ast.walk(s)
        )
        if not any(self._kind(a) == "deque" for a in args):
            node.iter = self._walked(node.iter)
            self.generic_visit(node)
            return [node]
        if how == "zip" or (how == "enumerate" and not (isinstance(node.target, ast.Tuple) and len(args) == 1)):
            if changes:
                raise refusal(node, f"a loop over {ast.unparse(node.iter)}, whose body may change the deque")
            self.generic_visit(node)
            return [node]
        return self._indexed(node, how, args[0], bool(changes))

    def _indexed(self, node: ast.For, how: str, source: ast.expr, changes: bool) -> list[ast.stmt]:
        """Loop over the positions of a deque, whose elements the body may replace."""
        self._loops += 1
        name, before, at = (f"mgen_{part}{self._loops}" for part in ("looped", "changes", "at"))
        place = f"{name}.data[{name}.head + {at}]" if how != "reversed" else f"{name}.data[len({name}.data) - 1 - {at}]"
        node.iter = parse(f"range(len({name}.data) - {name}.head)")
        value: ast.expr = parse(place)
        target = node.target
        if how == "enumerate":
            assert isinstance(target, ast.Tuple)
            reads = [ast.Assign([target.elts[0]], ast.Name(at, ast.Load())), ast.Assign([target.elts[1]], value)]
        else:
            reads = [ast.Assign([target], value)]
        node.target = ast.Name(at, ast.Store())
        self.generic_visit(node)
        node.body[:0] = [self._at(read, node) for read in reads]
        made = self.visit(source)
        assert isinstance(made, ast.expr)
        first = [self._assigned(name, made, node)]
        if changes:
            test = f"if {name}.changes != {before}: raise RuntimeError('deque mutated during iteration')"
            node.body[:0] = [self._at(ast.parse(test).body[0], node)]
            node.orelse[:0] = [self._at(ast.parse(test).body[0], node)]
            first.append(self._assigned(before, parse(f"{name}.changes"), node))
        return [*first, self._at(node, node)]

    @staticmethod
    def _at(made: ast.stmt, node: ast.AST) -> ast.stmt:
        for part in ast.walk(made):
            if isinstance(part, (ast.expr, ast.stmt, ast.keyword, ast.arg)) and not hasattr(part, "lineno"):
                ast.copy_location(part, node)
        return ast.fix_missing_locations(made)

    def _assigned(self, name: str, value: ast.expr, node: ast.stmt) -> ast.stmt:
        return self._at(ast.Assign([ast.Name(name, ast.Store())], value), node)

    def _kind(self, expr: ast.expr) -> str:
        return parts(self._types.get(id(expr)) or self._guesses.of(expr))[0]

    def _walked(self, expr: ast.expr) -> ast.expr:
        """Return what a loop over a collection runs over: the elements of a deque, or the dict of the others."""
        kind = self._kind(expr)
        if kind == "deque":
            return ast.copy_location(ast.Call(ast.Attribute(expr, "mgen_rest", ast.Load()), [], []), expr)
        return ast.copy_location(self._data(expr, kind), expr)

    def _comprehension(self, node: _Comprehension) -> ast.expr:
        for generator in node.generators:
            calls = {ast.unparse(n.func).split(".")[-1] for n in ast.walk(node) if isinstance(n, ast.Call)}
            if self._kind(generator.iter) == "deque" and calls & self._changers:
                raise refusal(node, f"{ast.unparse(node)} may change the deque it runs over: use a loop")
            generator.iter = self._walked(generator.iter)
        self.generic_visit(node)
        return node

    def visit_ListComp(self, node: ast.ListComp) -> ast.expr:
        return self._comprehension(node)

    def visit_SetComp(self, node: ast.SetComp) -> ast.expr:
        return self._comprehension(node)

    def visit_DictComp(self, node: ast.DictComp) -> ast.expr:
        return self._comprehension(node)

    def visit_GeneratorExp(self, node: ast.GeneratorExp) -> ast.expr:
        return self._comprehension(node)

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        """Read `d.maxlen`, which is None without a limit."""
        limited = node.attr == "maxlen" and self._kind(node.value) == "deque"
        self.generic_visit(node)
        if not limited:
            return node
        node.attr = "mgen_maxlen"
        return ast.fix_missing_locations(ast.copy_location(ast.Call(node, [], []), node))

    def visit_Compare(self, node: ast.Compare) -> ast.expr:
        """Compare a defaultdict as the dict it holds, and so a Counter with a dict."""
        sides = [self._mapping(node.left), self._mapping(node.comparators[0])]
        equal = isinstance(node.ops[0], (ast.Eq, ast.NotEq))
        self.generic_visit(node)
        if len(node.ops) == 1 and equal and sides != ["Counter", "Counter"]:
            node.left = ast.copy_location(self._data(node.left, sides[0]), node)
            node.comparators = [ast.copy_location(self._data(node.comparators[0], sides[1]), node)]
        return node

    def visit_AugAssign(self, node: ast.AugAssign) -> list[ast.stmt]:
        before = self._bound_path(node)
        kind, listed = parts(self._guesses.of(node.target))[0], self._listed(node.value)
        if kind == "deque":
            node.value = self._walked(node.value)
        self.generic_visit(node)
        if kind == "deque" and isinstance(node.op, ast.Add) and not listed:
            node.value = ast.fix_missing_locations(self._as_list(node.value))
        return [*before, node]

    def _bound_path(self, node: ast.AugAssign) -> list[ast.stmt]:
        """Bind the object and the key of `d[a][b] += v`: reading `d[a]` may add the key a, so C reads it once."""
        target = node.target
        before: list[ast.stmt] = []
        if not isinstance(target, (ast.Subscript, ast.Attribute)):
            return before
        held = target.value

        def makes(expr: ast.expr) -> bool:
            return any(isinstance(n, ast.Subscript) and self._kind(n.value) == "defaultdict" for n in ast.walk(expr))

        def bound(expr: ast.expr) -> ast.expr:
            self._loops += 1
            made = self.visit(expr)
            assert isinstance(made, ast.expr)
            before.append(self._assigned(f"mgen_at{self._loops}", made, node))
            return ast.copy_location(ast.Name(f"mgen_at{self._loops}", ast.Load()), node)

        def runs(expr: ast.expr) -> bool:
            return any(
                isinstance(n, ast.Call) or (isinstance(n, ast.Subscript) and self._kind(n.value) in _KINDS.values())
                for n in ast.walk(expr)
            )

        if makes(held):
            target.value = bound(held)
        if isinstance(target, ast.Subscript) and self._kind(held) in ("defaultdict", "Counter"):
            key = target.slice
            if runs(key) or (runs(node.value) and not isinstance(key, (ast.Name, ast.Constant))):
                target.slice = bound(key)
        return before

    def visit_Starred(self, node: ast.Starred) -> ast.expr:
        if isinstance(node.ctx, ast.Load):
            node.value = self._walked(node.value)
        self.generic_visit(node)
        return node

    def visit_Assign(self, node: ast.Assign) -> ast.stmt:
        if isinstance(node.targets[0], (ast.Tuple, ast.List)):
            node.value = self._walked(node.value)
        self.generic_visit(node)
        return node

    def visit_keyword(self, node: ast.keyword) -> ast.keyword:
        """Give a dataclass field the class itself as its factory: a call of it makes an empty collection."""
        call = self._guesses.parents.get(id(node))
        if node.arg == "default_factory" and isinstance(call, ast.Call):
            field_of = self._guesses.parents.get(id(call))
            made = node.value.body if isinstance(node.value, ast.Lambda) and not ast.unparse(node.value.args) else None
            if isinstance(node.value, ast.Name) and node.value.id in ("deque", "Counter"):
                made = ast.copy_location(ast.Call(node.value, [], []), node.value)
            if isinstance(made, ast.Call) and called(made) in _KINDS.values() and isinstance(field_of, ast.AnnAssign):
                found = self._type_of(made, field_of.annotation)
                built = self._construct(made)
                if not isinstance(built, ast.Call) or built.args or not isinstance(built.func, ast.Name):
                    raise refusal(
                        call,
                        f"{ast.unparse(node.value)} as default_factory: fill it, or give it a maxlen, in __post_init__()",
                    )
                node.value = built.func
                field_of.annotation = found
                return node
        if node.arg == "key" and isinstance(node.value, ast.Attribute) and node.value.attr == "get":
            node.value.value = self._data(node.value.value, self._kind(node.value.value))
        self.generic_visit(node)
        return node

    @staticmethod
    def _takes_all(call: ast.Call) -> bool:
        return isinstance(call.func, ast.Attribute) and call.func.attr in (
            "extend",
            "extendleft",
            "update",
            "subtract",
        )

    def _check_elements(self, node: ast.Call) -> None:
        if not (isinstance(node.func, ast.Attribute) and node.func.attr == "elements" and not node.args):
            return
        parent = self._guesses.parents.get(id(node))
        consumer = called(parent) if isinstance(parent, ast.Call) else ""
        looped = isinstance(parent, (ast.For, ast.comprehension))
        if not looped and consumer not in ("list", "sorted", "set", "sum", "max", "min", "Counter", "deque", "len"):
            if parts(self._guesses.of(node.func.value))[0] == "Counter":
                raise refusal(node, f"{ast.unparse(node)} is an iterator in Python: use list({ast.unparse(node)})")

    def _mapping(self, expr: ast.expr) -> str:
        """Return the kind of a mapping, else ''."""
        kind = parts(self._types.get(id(expr)) or self._guesses.of(expr))[0]
        return (
            "dict"
            if isinstance(expr, (ast.Dict, ast.DictComp))
            else kind
            if kind.lower().endswith("dict")
            else (kind if kind == "Counter" else "")
        )

    @staticmethod
    def _data(expr: ast.expr, kind: str) -> ast.expr:
        """Return the dict that a mapping of this kind holds."""
        return ast.Attribute(expr, DATA, ast.Load()) if kind in ("Counter", "defaultdict") else expr

    def _listed(self, expr: ast.expr) -> bool:
        views = ("range", "reversed", "keys", "values", "items", "elements", "zip", "enumerate")
        name = expr.func.attr if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Attribute) else called(expr)
        lazy = isinstance(expr, ast.GeneratorExp) or name in views
        return not lazy and parts(self._guesses.of(expr))[0] in ("list", "List", "deque") or isinstance(expr, ast.List)

    @staticmethod
    def _as_list(expr: ast.expr) -> ast.expr:
        if isinstance(expr, ast.GeneratorExp):
            return ast.ListComp(expr.elt, expr.generators)
        return ast.Call(ast.Name("list", ast.Load()), [expr], [])

    def _construct(self, call: ast.Call) -> ast.expr:
        """Return the call that makes an instance of the class for a constructor."""
        kind = called(call)
        found = self._types.get(id(call)) or self._type_of(call, self._guesses.expected(call))
        collection = self._collection(found)
        given = {k.arg or "": k.value for k in call.keywords}
        args: list[ast.expr] = []
        source: ast.expr | None = None
        if kind == "deque":
            limit = call.args[1] if len(call.args) > 1 else given.pop("maxlen") if "maxlen" in given else None
            if limit is not None and ast.unparse(limit) != "None":
                args.append(limit)
            source = call.args[0] if call.args else None
        elif kind == "Counter":
            source = call.args[0] if call.args else None
        else:
            made = self.visit(self._factory(call))
            text = ast.unparse(made)
            if text not in collection.defaults:
                collection.defaults.append(text)
                collection.shown.append(self._shown_factory(call.args[0]))
            if collection.defaults.index(text):
                args.append(ast.Constant(collection.defaults.index(text)))
            source = call.args[1] if len(call.args) > 1 else None
        if given and kind == "Counter" and source is None:
            source = ast.Dict([ast.Constant(k) for k in given], list(given.values()))
        elif given or len(call.args) > 2 or (kind == "Counter" and len(call.args) > 1):
            raise refusal(call, f"{ast.unparse(call)}: these arguments are not supported")
        built: ast.expr = ast.Call(ast.Name(collection.name, ast.Load()), args, [])
        if source is not None and ast.unparse(source) not in ("[]", "{}", "()", "''"):
            mapping, listed = self._mapping(source), self._listed(source)
            source = self.visit(source if mapping else self._walked(source))
            assert isinstance(source, ast.expr)
            method = "mgen_merge" if kind == "Counter" and mapping else "mgen_fill"
            if mapping:
                source = self._data(source, mapping)
            elif not listed:
                source = self._as_list(source)
            built = ast.Call(ast.Attribute(built, method, ast.Load()), [source], [])
        return ast.fix_missing_locations(ast.copy_location(built, call))

    # Classes

    def _shown_factory(self, factory: ast.expr) -> str:
        if not isinstance(factory, ast.Name):
            return "<function <lambda>>"
        name = factory.id
        if name in self._functions - set(self._classes):
            return f"<function {name}>"
        module = "collections." if name in _KINDS.values() else "__main__." if name in self._classes else ""
        return f"<class '{module}{name}'>"

    def _collection(self, found: ast.expr) -> Collection:
        text = ast.unparse(found)
        if text not in self.found:
            kind, args = parts(found)
            if len(args) != (2 if kind == "defaultdict" else 1):
                raise UnsupportedFeatureError(f"{text}: name the types it holds, as in {kind}[int]")
            name = "mgen_" + re.sub(r"\W+", "_", text).strip("_")
            while any(c.name == name for c in self.found.values()):
                name += "_"
            self.found[text] = Collection(kind, [ast.unparse(a) for a in args], name, text)
        return self.found[text]

    def _replace_annotations(self, tree: ast.AST) -> None:
        """Name the class in each annotation of a collection."""
        outer = self

        class Replace(ast.NodeTransformer):
            def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
                if isinstance(node.value, ast.Name) and node.value.id in _KINDS.values():
                    made = ast.Name(outer._collection(node).name, ast.Load())
                    return ast.copy_location(made, node) if hasattr(node, "lineno") else made
                self.generic_visit(node)
                return node

            def visit_Name(self, node: ast.Name) -> ast.expr:
                if node.id in _KINDS.values():
                    raise UnsupportedFeatureError(f"'{node.id}': name the types it holds, as in {node.id}[int]")
                return node

        replace = Replace()
        for node in ast.walk(tree):
            if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
                node.annotation = replace.visit(node.annotation)
            elif isinstance(node, ast.FunctionDef) and node.returns is not None:
                node.returns = replace.visit(node.returns)

    def _is_shown(self, text: str) -> bool:
        """Report whether Python shows values of a type without an address or an order that C does not know."""
        name, args = parts(parse(text))
        if name in self._classes:
            node = self._classes[name]
            methods = {m.name for m in node.body if isinstance(m, ast.FunctionDef)}
            return (
                "__repr__" in methods
                or any("dataclass" in ast.unparse(d) for d in node.decorator_list)
                or not NEUTRAL_BASES.issuperset(map(ast.unparse, node.bases))
            )
        return name != "set" and all(self._is_shown(ast.unparse(a)) for a in args)

    def _is_compared(self, text: str) -> bool:
        return parts(parse(text))[0] not in _KINDS.values()

    def _source(self, collection: Collection) -> list[ast.stmt]:
        """Return the class of a collection, with the methods that the module may use."""
        kind, key, name = collection.kind, collection.types[0], collection.name
        value = collection.types[1] if kind == "defaultdict" else "int"
        several = len(collection.defaults) > 1
        shown = all(map(self._is_shown, collection.types))
        names = {
            "name": name,
            "K": key,
            "V": value,
            "unbounded": str(UNBOUNDED),
            "kind": ", kind: int = 0" if several else "",
            "store": "\n        self.kind = kind" if several else "",
            "given": "self.kind" if several else "",
            "trim_left": _TRIM_LEFT if self._bounded else "",
            "trim_right": _TRIM_RIGHT if self._bounded else "",
        }
        text = _DEQUE if kind == "deque" else _MAPPING + (_COUNTER if kind == "Counter" else _DEFAULTDICT)
        code = text.format(**names)
        if kind == "defaultdict":
            code += f"    def __getitem__(self, key: {key}) -> {value}:\n        if key not in self.data:\n"
            texts: list[str] = []
            for at, default in enumerate(collection.defaults):
                test = f"            if self.kind == {at}:\n    " if several else ""
                code += f"{test}            self.data[key] = {default}\n"
            code += "" if collection.defaults else "            pass\n"
            code += "        return self.data[key]\n"
            code += "    def __repr__(self) -> str:\n"
            for at, factory in enumerate(collection.shown):
                test = f"        if self.kind == {at}:\n    " if at else ""
                texts.insert(0, f'{test}        return f"defaultdict({factory}, {{self.data}})"\n')
            code += "".join(texts) or "        return ''\n"
        elif kind == "Counter":
            code += _REPR_COUNTER.format(**names)
        made = ast.parse(code).body
        node = made[0]
        assert isinstance(node, ast.ClassDef)
        node.body = [
            m for m in node.body if not isinstance(m, ast.FunctionDef) or self._is_used(m.name, collection, shown)
        ]
        for stmt in made:
            for part in ast.walk(stmt):
                if isinstance(part, ast.Raise) and "the element" in ast.unparse(part):
                    setattr(part, "varies", True)  # noqa: B010  # CPython 3.14 changed the text.
                if hasattr(part, "lineno"):
                    ast.copy_location(part, self._tree.body[0] if self._tree.body else part)
            self._replace_annotations(stmt)
        return made

    def _is_used(self, method: str, collection: Collection, shown: bool) -> bool:
        """Report whether the module may call a method; others might not translate for the element type."""
        kind = collection.kind
        if method == "__repr__":
            return shown
        if method in ("__eq__", "index", "count", "remove", "__contains__") and kind == "deque":
            if not self._is_compared(collection.types[0]):
                return False
            tests = {"__eq__": {ast.Eq, ast.NotEq}, "__contains__": {ast.In, ast.NotIn}}.get(method)
            return bool(tests & self._tests) if tests else method in self._attributes
        if method == "__eq__":
            return bool({ast.Eq, ast.NotEq} & self._tests)
        operator = {f"__{prefix}{n}__": op for op, n in _OPERATORS.items() for prefix in ("", "i")}
        if method in operator:
            return operator[method] in self._operators
        if method in ("__pos__", "__neg__"):
            return (ast.UAdd if method == "__pos__" else ast.USub) in self._operators
        if method == "mgen_maxlen":
            return "maxlen" in self._attributes
        optional = {"elements", "total", "insert", "rotate", "reverse", "extendleft", "subtract", "extend", "update"}
        return method in self._attributes if method in optional else True
