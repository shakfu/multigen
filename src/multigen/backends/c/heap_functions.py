"""`heapq` as functions of the module, written in Python for each element type and converted like the program's own.

They make the comparisons of CPython's, so the list has the same order after each step.
"""

from __future__ import annotations

import ast
import copy

from .inheritance import refusal
from .tuple_values import called
from .type_guesses import Guesses, element, parse, parts

_SOURCE = """
def mgen_heap_down_{n}(heap: list[{T}], start: int, at: int) -> None:
    item: {T} = heap[at]
    while at > start:
        above = (at - 1) >> 1
        if not item < heap[above]:
            break
        heap[at] = heap[above]
        at = above
    heap[at] = item
def mgen_heap_up_{n}(heap: list[{T}], at: int) -> None:
    size = len(heap)
    start = at
    item: {T} = heap[at]
    child = 2 * at + 1
    while child < size:
        if child + 1 < size and not heap[child] < heap[child + 1]:
            child += 1
        heap[at] = heap[child]
        at = child
        child = 2 * at + 1
    heap[at] = item
    mgen_heap_down_{n}(heap, start, at)
def mgen_heappush_{n}(heap: list[{T}], item: {T}) -> None:
    heap.append(item)
    mgen_heap_down_{n}(heap, 0, len(heap) - 1)
def mgen_heappop_{n}(heap: list[{T}]) -> {T}:
    if not heap:
        raise IndexError("index out of range")
    last: {T} = heap.pop()
    if not heap:
        return last
    first: {T} = heap[0]
    heap[0] = last
    mgen_heap_up_{n}(heap, 0)
    return first
def mgen_heapify_{n}(heap: list[{T}]) -> None:
    for at in range(len(heap) // 2 - 1, -1, -1):
        mgen_heap_up_{n}(heap, at)
def mgen_heapreplace_{n}(heap: list[{T}], item: {T}) -> {T}:
    if not heap:
        raise IndexError("index out of range")
    first: {T} = heap[0]
    heap[0] = item
    mgen_heap_up_{n}(heap, 0)
    return first
def mgen_heappushpop_{n}(heap: list[{T}], item: {T}) -> {T}:
    if not heap or not heap[0] < item:
        return item
    first: {T} = heap[0]
    heap[0] = item
    mgen_heap_up_{n}(heap, 0)
    return first
"""
_ON_HEAPS = {"heappush": 2, "heappop": 1, "heapify": 1, "heapreplace": 2, "heappushpop": 2}  # And their arguments.
_CHOSEN = {"nsmallest", "nlargest"}


class _Heaps(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self._names: dict[str, str] = {}
        self._modules: set[str] = set()
        for stmt in list(tree.body):
            if isinstance(stmt, ast.ImportFrom) and stmt.module == "heapq":
                self._names.update({a.asname or a.name: a.name for a in stmt.names})
                tree.body.remove(stmt)
            elif isinstance(stmt, ast.Import) and any(a.name == "heapq" for a in stmt.names):
                self._modules |= {a.asname or a.name for a in stmt.names if a.name == "heapq"}
                stmt.names = [a for a in stmt.names if a.name != "heapq"]
                if not stmt.names:
                    tree.body.remove(stmt)
        self.used: dict[str, str] = {}  # The suffix of the functions of each element type.
        self.called: set[str] = set()
        if self._names or self._modules:
            self._guesses = Guesses(tree)
            self._classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
            self._calls = [n for n in ast.walk(tree) if isinstance(n, ast.Call) and self._function(n.func)]
            self._declare(tree)
            self.visit(tree)
            self._define(tree)

    def _function(self, node: ast.expr) -> str:
        """Return the function of heapq that an expression names, else ''."""
        if isinstance(node, ast.Name):
            return self._names.get(node.id, "")
        inside = isinstance(node, ast.Attribute) and isinstance(node.value, ast.Name) and node.value.id in self._modules
        return node.attr if inside else ""  # type: ignore[attr-defined]

    def _element(self, heap: ast.expr) -> ast.expr | None:
        """Return the type of the elements of a heap, or that of a value pushed on it."""
        name, _ = parts(held := self._guesses.of(heap))
        if held is not None and (found := element(held)) is not None:
            return found if name in ("list", "List") else None
        for call in self._calls:
            if len(call.args) == 2 and ast.unparse(call.args[0]) == ast.unparse(heap):
                if self._function(call.func) in _ON_HEAPS and (found := self._guesses.of(call.args[1])) is not None:
                    return found
        return None

    def _declare(self, tree: ast.Module) -> None:
        """Annotate each `h = []` that is used as a heap."""
        heaps = {ast.unparse(c.args[0]): c.args[0] for c in self._calls if c.args}
        outer = self

        class Annotate(ast.NodeTransformer):
            def visit_Assign(self, node: ast.Assign) -> ast.stmt:
                target = node.targets[0]
                empty = isinstance(node.value, ast.List) and not node.value.elts
                heap = heaps.get(ast.unparse(target)) if empty and len(node.targets) == 1 else None
                if heap is None or outer._guesses.of(heap) is not None or (held := outer._element(heap)) is None:
                    return node
                found = parse(f"list[{ast.unparse(held)}]")
                outer._guesses.declare(heap, found)
                assert isinstance(target, (ast.Name, ast.Attribute))
                made = ast.AnnAssign(target, found, node.value, simple=int(isinstance(target, ast.Name)))
                stmt: ast.stmt = ast.fix_missing_locations(ast.copy_location(made, node))
                return stmt

        Annotate().visit(tree)

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if self._function(node):
            raise refusal(node, f"heapq.{self._function(node)} is supported only where it is called")
        return node

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        if self._function(node):
            raise refusal(node, f"{ast.unparse(node)} is supported only where it is called")
        self.generic_visit(node)
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        name = self._function(node.func)
        if not name:
            self.generic_visit(node)
            return node
        shown = ast.unparse(node)
        held = self._element(node.args[0]) if name in _ON_HEAPS and node.args else None
        node.args = [self.visit(a) for a in node.args]
        node.keywords = [self.visit(k) for k in node.keywords]
        if name in _CHOSEN:
            return ast.fix_missing_locations(ast.copy_location(self._chosen(node, name, shown), node))
        if name not in _ON_HEAPS:
            raise refusal(node, f"heapq.{name}() is not supported")
        if len(node.args) != _ON_HEAPS[name] or node.keywords or any(isinstance(a, ast.Starred) for a in node.args):
            raise refusal(node, f"{shown}: {name}() takes {_ON_HEAPS[name]} positional arguments here")
        if held is None:
            raise refusal(node, f"{shown}: annotate {ast.unparse(node.args[0])} as list[T] with the type it holds")
        if self._has_no_order(held):
            raise refusal(node, f"{shown}: '{ast.unparse(held)}' does not define __lt__(), which orders a heap")
        suffix = self.used.setdefault(ast.unparse(held), str(len(self.used)))
        self.called.add(f"{name}_{suffix}")
        node.func = ast.copy_location(ast.Name(f"mgen_{name}_{suffix}", ast.Load()), node.func)
        return node

    def _has_no_order(self, held: ast.expr) -> bool:
        """Report whether the elements are instances of a class that defines and inherits no order."""
        found = self._classes.get(ast.unparse(held))
        if found is None or found.bases or any("order" in ast.unparse(d) for d in found.decorator_list):
            return False
        return all(not isinstance(s, ast.FunctionDef) or s.name != "__lt__" for s in found.body)

    @staticmethod
    def _chosen(node: ast.Call, name: str, shown: str) -> ast.expr:
        """Return `sorted(xs, key=f)[:n]`, which Python documents as the equal of nsmallest(n, xs, f)."""
        keys = [k.value for k in node.keywords if k.arg == "key"] + node.args[2:]
        if len(node.args) not in (2, 3) or len(keys) > 1 or len(node.keywords) + len(node.args) - 2 != len(keys):
            raise refusal(node, f"{shown}: {name}() takes a number, an iterable and key= here")
        size, source = node.args[:2]
        if any(isinstance(n, ast.Call) and called(n) not in ("len", "min", "max") for n in ast.walk(size)):
            raise refusal(node, f"{shown}: bind {ast.unparse(size)} to a variable first")
        if not isinstance(size, ast.Constant):
            size = ast.Call(ast.Name("max", ast.Load()), [size, ast.Constant(0)], [])
        options = [ast.keyword("key", keys[0])] if keys else []
        if name == "nlargest":
            options.append(ast.keyword("reverse", ast.Constant(True)))
        made = ast.Call(ast.Name("sorted", ast.Load()), [source], options)
        return ast.Subscript(made, ast.Slice(None, size), ast.Load())

    def _define(self, tree: ast.Module) -> None:
        """Add the functions that the module calls, and those that they call."""
        made: list[ast.stmt] = []
        for text, suffix in self.used.items():
            functions = ast.parse(_SOURCE.format(n=suffix, T=text)).body
            up = any(f"{name}_{suffix}" in self.called for name in _ON_HEAPS if name != "heappush")
            for function in functions:
                assert isinstance(function, ast.FunctionDef)
                name = function.name[len("mgen_") :]
                if name in self.called or name.startswith("heap_down") or (up and name.startswith("heap_up")):
                    made.append(function)
        for stmt in made:
            for part in ast.walk(stmt):
                if hasattr(part, "lineno"):
                    ast.copy_location(part, tree.body[0])
        at = next((i for i, s in enumerate(tree.body) if not isinstance(s, (ast.Expr, ast.Import, ast.ImportFrom))), 0)
        tree.body[at:at] = copy.deepcopy(made)


def rewrite_heaps(tree: ast.Module) -> dict[str, str]:
    """Replace the calls of heapq, and return the element type for the suffix of the functions made for it."""
    return {suffix: text for text, suffix in _Heaps(tree).used.items()}
