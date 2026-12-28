"""Functions as values: `Callable`, lambdas, nested functions and bound methods, rewritten as classes and functions.

- Each signature is a class with one method, and each function used as a value is a subclass that overrides it. The
  converter then counts references to it, and stores it in fields and containers, as for any instance.
- The body of a nested function or lambda becomes a function of the module, with the variables it reads from the
  functions around it as its first parameters. One that is only called needs no object.
- Python captures variables, not values. A variable that is bound once, before the function is made, is copied. Any
  other moves to an object that the functions share, a `mgen_cell`.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Iterable, Iterator
from dataclasses import dataclass, field
from typing import Any, Union

from .inheritance import refusal
from .tuple_values import called
from .type_guesses import MATCH_NAMES, Guesses, bound_texts, parse, parts, without_none

FUNCTION = "mgen_fn_"  # The class of a signature.
CALL = "mgen_call_"  # Its method.
KEY = "mgen_key"  # Which function an instance is.
ADDRESS = "mgen_address"  # mgen_address(x): the address of an object, as an int.
VALUE_CLASS = "mgen_fnv_"  # The class of one function.
_CELL = "mgen_cell_"  # The class of a shared variable.
_BUILTINS = {"len", "str", "int", "float", "bool", "abs", "print", "ord", "chr", "repr", "max", "min", "sum", "sorted"}
_HELD = {"list", "dict", "set", "str", "deque", "Counter", "defaultdict"}
_DEFAULTS = {"int": "0", "float": "0.0", "bool": "False", "str": "''", "list": "[]", "dict": "{}", "set": "set()"}
_Comprehension = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
_Function = Union[ast.FunctionDef, ast.Lambda]


@dataclass
class _Scope:
    """A function, and what it does with names."""

    node: ast.AST
    parent: _Scope | None
    name: str
    hidden: frozenset[str] = frozenset()  # Targets of the comprehensions around a lambda.
    binds: dict[str, list[ast.AST]] = field(default_factory=dict)
    calls: set[str] = field(default_factory=set)
    reads: set[str] = field(default_factory=set)
    shared: set[str] = field(default_factory=set)  # Declared nonlocal.
    globals: set[str] = field(default_factory=set)
    children: list[_Scope] = field(default_factory=list)
    captures: set[tuple[int, str]] = field(default_factory=set)  # The scope that binds a variable, and its name.


@dataclass
class _Signature:
    """One type `Callable[[A, B], R]`."""

    name: str
    params: list[str]
    returns: str
    text: str


def _imported(tree: ast.Module) -> bool:
    return any(
        isinstance(n, (ast.Name, ast.alias, ast.Attribute)) and "Callable" in ast.unparse(n) for n in ast.walk(tree)
    )


class _Types(Guesses):
    """Guesses that also know the types of functions."""

    def __init__(self, module: ast.Module) -> None:
        super().__init__(module)
        for node in ast.walk(module):
            if isinstance(node, ast.FunctionDef) and isinstance(self.scope(node), (ast.FunctionDef, ast.Lambda)):
                self._known[id(self.scope(node)), node.name] = [self.signature(node)]

    def is_class(self, expr: ast.expr) -> bool:
        """Report whether an expression names a class of the module."""
        return isinstance(expr, ast.Name) and expr.id in self._classes and self.declared(expr) is None

    def signature(self, node: ast.FunctionDef, skip: int = 0, owner: str = "") -> ast.expr:
        """Return the type `Callable[...]` of a function; an `owner` makes its instance the first parameter."""
        params = [owner] if owner else []
        params += [ast.unparse(a.annotation) if a.annotation else "int" for a in node.args.args[skip:]]
        return parse(f"Callable[[{', '.join(params)}], {ast.unparse(self.returned(node))}]")

    def returned(self, node: ast.FunctionDef) -> ast.expr:
        """Return the type that a function returns; without an annotation, that of its first `return`."""
        if node.returns is not None:
            return node.returns
        made = [n.value for n in own_nodes(node) if isinstance(n, ast.Return) and n.value is not None]
        return (self.of(made[0]) if made else None) or ast.Constant(None)

    def is_named(self, name: ast.Name) -> bool:
        """Report whether a name means a function of the module, and no variable."""
        local = any(key in self._known or key in self._values for key in self._keys(name))
        return name.id in self._functions and not local

    def method(self, expr: ast.expr) -> tuple[ast.FunctionDef, str] | None:
        """Return the method that `x.m` reads without calling it, and its class."""
        if not isinstance(expr, ast.Attribute):
            return None
        name = parts(self.of(expr.value))[0]
        if self.is_class(expr.value) and isinstance(expr.value, ast.Name):
            name = expr.value.id
        while name in self._classes:
            for item in self._classes[name].body:
                if isinstance(item, ast.FunctionDef) and item.name == expr.attr:
                    made = {ast.unparse(d) for d in item.decorator_list}
                    return (item, name) if made <= {"staticmethod", "classmethod", "abstractmethod"} else None
            name = next((ast.unparse(b) for b in self._classes[name].bases), "")
        return None

    def _guess(self, expr: ast.expr) -> ast.expr | None:
        if isinstance(expr, ast.Name) and self.is_named(expr):
            return self.signature(self._functions[expr.id])
        if isinstance(expr, ast.Attribute) and (found := self.method(expr)) is not None:
            made = {ast.unparse(d) for d in found[0].decorator_list}
            if self.is_class(expr.value) and not made:
                return self.signature(found[0], 1, found[1])
            return self.signature(found[0], 0 if "staticmethod" in made else 1)
        if isinstance(expr, ast.Lambda):
            return self.expected(expr)
        if isinstance(expr, ast.Call) and not isinstance(expr.func, ast.Attribute):
            name, args = parts(self.of(expr.func))
            if name == "Callable" and len(args) == 2:
                return args[1]
        elif isinstance(expr, ast.Call) and self.method(expr.func) is None:
            name, args = parts(self.declared(expr.func))
            if name == "Callable" and len(args) == 2:
                return args[1]
        return super()._guess(expr)


def own_nodes(node: ast.AST) -> Iterator[ast.AST]:
    """Walk a function without the functions in it."""
    for child in ast.iter_child_nodes(node):
        yield child
        if not isinstance(child, (ast.FunctionDef, ast.Lambda)):
            yield from own_nodes(child)


def _targets(node: ast.expr) -> set[str]:
    """Return the names that the targets of a comprehension bind."""
    return {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}  # type: ignore[attr-defined]


def _named(tree: ast.Module) -> set[str]:
    return {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}


class _Mapped(ast.NodeTransformer):
    """Rewrites `map(f, xs)` and `filter(f, xs)` as comprehensions, and as part of the body of a loop over them."""

    _READERS = {"sum", "min", "max", "sorted", "any", "all", "join"}  # These read a generator expression.

    def __init__(self, defined: set[str]) -> None:
        self._defined = defined
        self._count = 0

    def _is_mapped(self, node: ast.AST) -> bool:
        return (
            isinstance(node, ast.Call)
            and called(node) in ("map", "filter")
            and called(node) not in self._defined
            and not node.keywords
            and (len(node.args) == 2 or (len(node.args) > 2 and called(node) == "map"))
        )

    def _parts(self, node: ast.Call) -> tuple[ast.expr, ast.expr, ast.expr, ast.expr]:
        """Return a target, what it runs over, the call of the function, and the target as a value."""
        function, *sources = node.args
        if any(isinstance(n, ast.Call) for n in ast.walk(function)) and not isinstance(function, ast.Lambda):
            raise refusal(node, f"{ast.unparse(node)}: bind {ast.unparse(function)} to a variable first")
        self._count += 1
        names = [f"mgen_each{self._count}_{at}" for at in range(len(sources))]
        given: list[ast.expr] = [ast.Name(n, ast.Load()) for n in names]
        body: ast.expr = ast.Call(function, given, [])
        if isinstance(function, ast.Attribute) and ast.unparse(function.value) == "str":
            body = ast.Call(ast.Attribute(given[0], function.attr, ast.Load()), given[1:], [])
        if isinstance(function, ast.Constant) and function.value is None:
            body = ast.Name(names[0], ast.Load())
        elif (
            isinstance(function, ast.Lambda) and len(function.args.args) == len(sources) and not function.args.defaults
        ):
            own = dict(zip([a.arg for a in function.args.args], names))
            inner = [n for n in ast.walk(function.body) if isinstance(n, (ast.Lambda, *_Comprehension))]
            if not inner:
                body = function.body
                for name in ast.walk(body):
                    if isinstance(name, ast.Name):
                        name.id = own.get(name.id, name.id)
        targets: list[ast.expr] = [ast.Name(n, ast.Store()) for n in names]
        source = sources[0] if len(sources) == 1 else ast.Call(ast.Name("zip", ast.Load()), sources, [])
        target = targets[0] if len(targets) == 1 else ast.Tuple(targets, ast.Store())
        return target, source, body, ast.Name(names[0], ast.Load())

    def _comprehension(self, node: ast.Call, kind: Any) -> ast.expr:
        target, source, body, item = self._parts(node)
        if called(node) == "map":
            made = kind(body, [ast.comprehension(target, source, [], 0)])
        else:
            made = kind(item, [ast.comprehension(target, source, [body], 0)])
        return ast.fix_missing_locations(ast.copy_location(made, node))  # type: ignore[no-any-return]

    def visit_Call(self, node: ast.Call) -> ast.expr:
        name = ast.unparse(node.func).split(".")[-1] if isinstance(node.func, ast.Attribute) else called(node)
        if node.args and self._is_mapped(first := node.args[0]):
            assert isinstance(first, ast.Call)
            if name in self._READERS:
                node.args[0] = self._comprehension(first, ast.GeneratorExp)
            elif name in ("list", "set") and len(node.args) == 1:
                return self.visit(self._comprehension(first, ast.ListComp if name == "list" else ast.SetComp))  # type: ignore[no-any-return]
        elif self._is_mapped(node):
            raise refusal(node, f"{ast.unparse(node)}: loop over it, or make a list() of it")
        self.generic_visit(node)
        return node

    def visit_For(self, node: ast.For) -> ast.stmt:
        if self._is_mapped(node.iter):
            assert isinstance(node.iter, ast.Call)
            function = node.iter.args[0]
            changed = {
                ast.unparse(n) for s in node.body for n in ast.walk(s) if isinstance(getattr(n, "ctx", None), ast.Store)
            }
            if not isinstance(function, ast.Lambda) and changed & {
                ast.unparse(n) for n in ast.walk(function) if isinstance(n, ast.expr)
            }:
                raise refusal(node, f"the loop over {ast.unparse(node.iter)} changes {ast.unparse(function)}")
            target, source, body, item = self._parts(node.iter)
            added: list[ast.stmt] = []
            if called(node.iter) == "filter":
                added.append(ast.If(ast.UnaryOp(ast.Not(), body), [ast.Continue()], []))
                body = item
            added.append(ast.Assign([node.target], body))
            node.target, node.iter, node.body = target, source, [*added, *node.body]
            for stmt in added:
                ast.fix_missing_locations(ast.copy_location(stmt, node))
            for part in (target, source):
                ast.fix_missing_locations(ast.copy_location(part, node))
        self.generic_visit(node)
        return node

    def visit_comprehension(self, node: ast.comprehension) -> ast.comprehension:
        if self._is_mapped(node.iter):
            assert isinstance(node.iter, ast.Call)
            node.iter = self._comprehension(node.iter, ast.ListComp)
        self.generic_visit(node)
        return node


class FunctionValues(ast.NodeTransformer):
    """Rewrites the function values of a module, and adds the classes and functions they need."""

    def __init__(self, tree: ast.Module) -> None:
        self.signatures: dict[str, _Signature] = {}  # By the text of the parameters and the result.
        self.keys: dict[str, int] = {}  # The number of each class of a function.
        self._classes: list[ast.stmt] = []
        self._lifted: list[ast.stmt] = []
        self._shown: dict[str, str] = {}
        self._cells: dict[str, str] = {}
        self._values: dict[str, str] = {}
        self._tree = tree
        self._count = 0
        self.active = False
        defined = _named(tree)
        _Mapped(defined).visit(tree)
        self._inline = self._find_inline()
        self._check_decorators()
        nested = any(
            isinstance(n, ast.FunctionDef)
            for f in ast.walk(tree)
            if isinstance(f, ast.FunctionDef)
            for n in own_nodes(f)
        )
        lambdas = any(isinstance(n, ast.Lambda) and id(n) not in self._inline for n in ast.walk(tree))
        if not (nested or lambdas or _imported(tree) or self._reads_functions(defined)):
            return
        self.active = True
        self._decorate()
        self._take_aliases()
        self._used = {n.id for n in ast.walk(tree) if isinstance(n, ast.Name)} | defined
        self._used |= {a.arg for a in ast.walk(tree) if isinstance(a, ast.arg)}
        self._types = _Types(tree)
        self._texts = {id(n): ast.unparse(n) for n in ast.walk(tree) if isinstance(n, ast.Lambda)}
        self._kept = list(ast.walk(tree))  # The tables go by id(), which a node made later could take over.
        self._annotated = set(self._types._known)
        self._type_lambdas()
        self._scopes: dict[int, _Scope] = {}
        self._module = _Scope(tree, None, "module")
        for stmt in tree.body:
            for function in stmt.body if isinstance(stmt, ast.ClassDef) else [stmt]:
                if isinstance(function, ast.FunctionDef):
                    # Two leading underscores would make it a private name of the class that calls it.
                    owner = f"{stmt.name}_" if isinstance(stmt, ast.ClassDef) else ""
                    self._collect_function(function, None, name=owner + function.name.strip("_"))
                    for default in function.args.defaults:
                        self._collect(self._module, default, frozenset())
        for stmt in tree.body:
            if not isinstance(stmt, (ast.FunctionDef, ast.ClassDef)):
                self._collect(self._module, stmt, frozenset())
        self._module.binds.clear()  # Variables of the module are not captured.
        self._types.settle(tree)
        self._find_captures()
        self._in_cells = self._find_cells()
        self._name_captured()
        self._now: _Scope = self._module
        self._hidden: frozenset[str] = frozenset()
        body: list[ast.stmt] = []
        for stmt in tree.body:
            made = self.visit(stmt)
            body += [*self._lifted, *(made if isinstance(made, list) else [made])]
            self._lifted.clear()
        self._annotate(body)
        self._annotate(self._classes)
        for node in (n for stmt in body for n in ast.walk(stmt)):
            if getattr(node, "body", None) == []:  # It had only a nested function, which has moved.
                node.body = [ast.copy_location(ast.Pass(), node)]  # type: ignore[attr-defined]
        if self.signatures:
            self._classes[:0] = ast.parse("from abc import ABC, abstractmethod").body
        if any("TextIO" in ast.unparse(getattr(h, n)) for stmt in body for h, n in _annotations(stmt)):
            self._classes[:0] = ast.parse("from typing import TextIO").body
        first = 0
        for stmt in body:
            if not isinstance(stmt, (ast.Import, ast.ImportFrom)) and not isinstance(
                getattr(stmt, "value", 0), ast.Constant
            ):
                break
            first += 1
        tree.body = [*body[:first], *self._classes, *body[first:]]
        for made in self._classes:
            for part in ast.walk(made):
                if hasattr(part, "lineno") and tree.body:
                    ast.copy_location(part, self._kept[1] if hasattr(self._kept[1], "lineno") else part)

    def readable(self, message: str) -> str:
        """Return a diagnostic with the names of the program for the generated ones."""
        message = re.sub(rf"\.{CALL}\w+", "", message)
        message = re.sub(r"\bmgen_(item|each)\d+\w*", "x", message)
        shown = self._shown | {s.name: s.text for s in self.signatures.values()}
        for name in sorted(shown, key=len, reverse=True):
            message = re.sub(rf"\b{re.escape(name)}\b\*?(\(\))?", lambda _, name=name: shown[name], message)  # type: ignore[misc]
        return message

    # What the module has

    def _find_inline(self) -> set[int]:
        """Identify the lambdas that other rewrites take: a key=, and the default of a defaultdict or a field."""
        found: set[int] = set()
        for node in ast.walk(self._tree):
            if not isinstance(node, ast.Call):
                continue
            name = ast.unparse(node.func).split(".")[-1]
            if name == "defaultdict":
                found |= {id(a) for a in node.args[:1] if isinstance(a, ast.Lambda) and not ast.unparse(a.args)}
            keyed = name in ("sorted", "min", "max", "sort")
            for keyword in node.keywords:
                value = keyword.value
                if isinstance(value, ast.Lambda) and (
                    (keyed and keyword.arg == "key" and len(value.args.args) == 1 and not value.args.defaults)
                    or (name == "field" and keyword.arg == "default_factory")
                ):
                    found.add(id(value))
        return found

    def _reads_functions(self, defined: set[str]) -> bool:
        """Report whether the module may use a function or method without calling it."""
        parents = {id(child): node for node in ast.walk(self._tree) for child in ast.iter_child_nodes(node)}
        functions = {n.name for n in ast.walk(self._tree) if isinstance(n, ast.FunctionDef)}
        for node in ast.walk(self._tree):
            name = node.id if isinstance(node, ast.Name) else node.attr if isinstance(node, ast.Attribute) else ""
            parent = parents.get(id(node))
            if name not in functions or not isinstance(getattr(node, "ctx", None), ast.Load):
                continue
            if isinstance(parent, ast.Call) and node is parent.func:
                continue
            if isinstance(node, ast.Name) and isinstance(parent, (ast.List, ast.Dict, ast.Tuple, ast.Assign, ast.Call)):
                if not (isinstance(parent, ast.Call) and called(parent) == "defaultdict"):
                    return True
        return False

    def _check_decorators(self) -> None:
        functions = {s.name for s in self._tree.body if isinstance(s, ast.FunctionDef)}
        members = {f"{end}method" for end in ("static", "class", "abstract", "abc.abstract")} | {"property", "wraps"}
        for stmt in self._tree.body:
            for node in stmt.body if isinstance(stmt, ast.ClassDef) else [stmt]:
                for decorator in node.decorator_list if isinstance(node, ast.FunctionDef) else []:
                    called_function = decorator.func if isinstance(decorator, ast.Call) else decorator
                    known = members if isinstance(stmt, ast.ClassDef) else functions
                    name = ast.unparse(called_function)
                    if name not in known and not name.endswith((".setter", "contextmanager")):
                        raise refusal(node, f"@{ast.unparse(decorator)} on '{node.name}' is not supported")  # type: ignore[attr-defined]

    def _decorate(self) -> None:
        """Rewrite `@d` on a function of the module as a variable that holds `d(f)`."""
        functions = {s.name: s for s in self._tree.body if isinstance(s, ast.FunctionDef)}
        body: list[ast.stmt] = []
        for stmt in self._tree.body:
            body.append(stmt)
            if not isinstance(stmt, ast.FunctionDef) or not stmt.decorator_list:
                continue
            made: ast.expr = ast.Name(f"{stmt.name}__plain", ast.Load())
            for decorator in reversed(stmt.decorator_list):
                made = ast.Call(decorator, [made], [])
            first = stmt.decorator_list[0]
            maker = functions[called(first) if isinstance(first, ast.Call) else ast.unparse(first)]
            returns = copy.deepcopy(maker.returns)
            if returns is not None and isinstance(first, ast.Call):
                returns = parts(returns)[1][-1] if parts(returns)[1] else None
            if returns is None:
                raise refusal(stmt, f"@{ast.unparse(first)}: annotate what {maker.name}() returns")
            stored = ast.AnnAssign(ast.Name(stmt.name, ast.Store()), returns, made, 1)
            stmt.decorator_list = []
            self._shown[f"{stmt.name}__plain"] = stmt.name
            stmt.name = f"{stmt.name}__plain"
            for part in ast.walk(stored):
                ast.copy_location(part, stmt)
            body.append(stored)
        self._tree.body = body

    def _take_aliases(self) -> None:
        """Remove the import of Callable, and write out each `Name = Callable[...]`."""
        aliases: dict[str, ast.expr] = {}
        for stmt in list(self._tree.body):
            if isinstance(stmt, ast.ImportFrom) and stmt.module in ("typing", "collections.abc", "functools"):
                stmt.names = [a for a in stmt.names if a.name not in ("Callable", "wraps", "TypeAlias")]
                if not stmt.names:
                    self._tree.body.remove(stmt)
            target = stmt.targets[0] if isinstance(stmt, ast.Assign) else getattr(stmt, "target", None)
            if (
                isinstance(stmt, (ast.Assign, ast.AnnAssign))
                and isinstance(target, ast.Name)
                and stmt.value is not None
            ):
                if isinstance(stmt.value, (ast.Subscript, ast.BinOp)) and parts(stmt.value)[0] == "Callable":
                    aliases[target.id] = stmt.value
                    self._tree.body.remove(stmt)

        class Expand(ast.NodeTransformer):
            def visit_Name(self, node: ast.Name) -> ast.expr:
                found = aliases.get(node.id)
                return ast.copy_location(self.visit(copy.deepcopy(found)), node) if found is not None else node

            def visit_Constant(self, node: ast.Constant) -> ast.expr:
                if not isinstance(node.value, str):
                    return node
                return ast.copy_location(self.visit(parse(node.value)), node)  # type: ignore[no-any-return]

        for holder, name in _annotations(self._tree):
            made = Expand().visit(getattr(holder, name))
            # The converter holds instances in `dict[...]`, not `Dict[...]`.
            text = ast.unparse(made)
            setattr(holder, name, ast.copy_location(parse(_plain(made)), made) if "Callable" in text else made)

    def _type_lambdas(self) -> None:
        """Find the type of each lambda, outer ones first, and declare its parameters."""
        for node in ast.walk(self._tree):
            if not isinstance(node, ast.Lambda) or id(node) in self._inline:
                continue
            slot = without_none(self._types.expected(node))
            name, args = parts(slot)
            if name == "Callable":
                self._signature(slot, node)
            wanted = len(args[0].elts) if name == "Callable" and args and isinstance(args[0], ast.List) else -1
            if wanted < 0:
                slot = self._from_siblings(node) or self._from_calls(node)
                args = parts(slot)[1]
                assert isinstance(args[0], ast.List)
                wanted = len(args[0].elts)
            params = node.args.args
            if not len(params) - len(node.args.defaults) <= wanted <= len(params):
                raise refusal(node, f"{self._text(node)} does not take the arguments of {ast.unparse(slot)}")  # type: ignore[arg-type]
            for param, held in zip(params, args[0].elts):  # type: ignore[attr-defined]
                param.annotation = held
                self._types._known[id(node), param.arg] = [held]
            for param, default in zip(
                params[wanted:], node.args.defaults[len(node.args.defaults) - len(params) + wanted :]
            ):
                self._types._known[id(node), param.arg] = [self._typed(default, param.arg, node)]
            if len(args) < 2:
                found = self._types.of(node.body)
                if found is None:
                    raise refusal(
                        node, f"{self._text(node)}: annotate the variable that holds it as Callable[[...], ...]"
                    )
                slot = parse(f"Callable[{ast.unparse(args[0])}, {ast.unparse(found)}]")
            self._types.note(node, slot)  # type: ignore[arg-type]
            parent = self._types.parents.get(id(node))
            if isinstance(parent, ast.Assign) and isinstance(parent.targets[0], ast.Name):
                self._types.declare(parent.targets[0], slot)  # type: ignore[arg-type]

    def _from_siblings(self, node: ast.expr) -> ast.expr | None:
        """Type a function in a list or dict without an annotation as the function values beside it."""
        path: list[int] = []
        inner: ast.expr = node
        while isinstance(outer := self._types.parents.get(id(inner)), ast.Tuple):
            path.append(outer.elts.index(inner))
            inner = outer
        for beside in (
            outer.elts if isinstance(outer, ast.List) else outer.values if isinstance(outer, ast.Dict) else []
        ):
            found = self._types.of(beside) if beside is not inner else None
            for at in reversed(path):
                args = parts(found)[1]
                found = args[at] if at < len(args) else None
            if parts(found)[0] == "Callable":
                return found
        return None

    def _from_calls(self, node: ast.Lambda) -> ast.expr:
        """Type the parameters of `f = lambda x: ...` by the arguments of a call of f."""
        parent = self._types.parents.get(id(node))
        target = parent.targets[0] if isinstance(parent, ast.Assign) else None
        if not node.args.args:
            return parse("Callable[[]]")
        for use in [parent] if isinstance(parent, ast.Call) else ast.walk(self._types.scope(node)):
            if isinstance(use, ast.Call) and (
                use.func is node or (isinstance(target, ast.Name) and called(use) == target.id)
            ):
                given = [self._types.of(a) for a in use.args]
                if len(given) == len(node.args.args) and None not in given:
                    return parse(f"Callable[[{', '.join(ast.unparse(g) for g in given if g is not None)}]]")
        raise refusal(node, f"{self._text(node)}: annotate the variable that holds it as Callable[[...], ...]")

    def _text(self, node: ast.AST) -> str:
        """Return a lambda as the program has it, without the types that this pass gives its parameters."""
        return self._texts[id(node)]

    def _typed(self, expr: ast.expr, shown: str, node: ast.AST) -> ast.expr:
        found = self._types.of(expr)
        if found is None:
            raise refusal(node, f"the type of '{shown}', which a nested function reads, is not known: annotate it")
        return found

    # Scopes

    def _collect_function(
        self, node: _Function, parent: _Scope | None, hidden: frozenset[str] = frozenset(), name: str = ""
    ) -> None:
        if parent is not None:
            name = f"{parent.name}__{node.name if isinstance(node, ast.FunctionDef) else 'lambda'}"
            while name in self._used:
                name += "_"
            self._used.add(name)
        if parent is not None:
            hidden |= parent.hidden - parent.binds.keys()
        scope = self._scopes[id(node)] = _Scope(node, parent, name, hidden)
        if parent is not None:
            parent.children.append(scope)
        every = [*node.args.posonlyargs, *node.args.args, *node.args.kwonlyargs, node.args.vararg, node.args.kwarg]
        scope.binds = {a.arg: [a] for a in every if a is not None}
        for part in ast.iter_child_nodes(node):
            if not isinstance(part, ast.arguments):
                self._collect(scope, part, frozenset())

    def _collect(self, scope: _Scope, node: ast.AST, hidden: frozenset[str]) -> None:
        if isinstance(node, ast.FunctionDef):
            if scope is self._scopes.get(id(scope.node)):
                scope.binds.setdefault(node.name, []).append(node)
            for part in node.args.defaults:
                self._collect(scope, part, hidden)
            self._collect_function(node, scope)
            return
        if isinstance(node, ast.Lambda):
            for part in node.args.defaults:
                self._collect(scope, part, hidden)
            if id(node) in self._inline:
                self._collect(scope, node.body, hidden | {a.arg for a in node.args.args})
            else:
                self._collect_function(node, scope, hidden)
            return
        if isinstance(node, _Comprehension):
            hidden |= _targets(node)
        if isinstance(node, (ast.Nonlocal, ast.Global)):
            (scope.shared if isinstance(node, ast.Nonlocal) else scope.globals).update(node.names)
        elif names := list(filter(None, bound_texts(node))):
            scope.binds.setdefault(names[0], []).append(node)
        elif isinstance(node, ast.Name) and node.id not in hidden:
            if isinstance(node.ctx, ast.Load):
                scope.reads.add(node.id)
            else:
                scope.binds.setdefault(node.id, []).append(node)
        elif isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and node.func.id not in hidden:
            scope.calls.add(node.func.id)
            for child in [*node.args, *node.keywords]:
                self._collect(scope, child, hidden)
            return
        for name, value in ast.iter_fields(node):
            if name in ("annotation", "returns"):
                continue
            for child in value if isinstance(value, list) else [value]:
                if isinstance(child, ast.AST):
                    self._collect(scope, child, hidden)

    def _owner(self, scope: _Scope | None, name: str) -> _Scope | None:
        """Return the function whose variable a name is, or None for one of the module."""
        while scope is not None:
            if name in scope.globals:
                return None
            if name in scope.binds and name not in scope.shared:
                return scope
            scope = scope.parent
        return None

    def _nested(self, owner: _Scope | None, name: str) -> _Scope | None:
        """Return the nested function that a variable always is, else None."""
        binds = owner.binds.get(name, []) if owner is not None else []
        if any(isinstance(b, ast.FunctionDef) for b in binds) and len(binds) > 1:
            raise refusal(binds[1], f"the nested function '{name}' is bound more than once")
        return self._scopes.get(id(binds[0])) if binds and isinstance(binds[0], ast.FunctionDef) else None

    def _find_captures(self) -> None:
        """Find the variables that each function reads from those around it, and from those it calls."""
        every = list(self._scopes.values())
        # A nested function that is used other than by a call is an object, held by the variable of its name.
        self._objects = {
            id(found.node)
            for scope in every
            for name in scope.reads
            if (found := self._nested(self._owner(scope, name), name)) is not None
        }
        by_id = {id(s): s for s in every}
        changed = True
        while changed:
            changed = False
            for scope in every:
                wanted: set[tuple[int, str]] = set()
                for name in scope.reads | scope.calls | scope.shared:
                    owner = self._owner(scope, name)
                    found = self._nested(owner, name)
                    if found is not None and name in scope.calls:
                        wanted |= found.captures
                    if owner is not None and (found is None or name in scope.reads):
                        wanted.add((id(owner), name))
                for child in scope.children:
                    wanted |= child.captures
                wanted = {(owner_id, name) for owner_id, name in wanted if by_id[owner_id] is not scope}
                if wanted - scope.captures:
                    scope.captures |= wanted
                    changed = True

    def _find_cells(self) -> set[tuple[int, str]]:
        """Find the captured variables that change after a function that reads them is made."""
        found: set[tuple[int, str]] = set()
        by_id = {id(s): s for s in self._scopes.values()}
        for scope in self._scopes.values():
            for name in scope.shared:
                if (owner := self._owner(scope, name)) is not None:
                    found.add((id(owner), name))
            if isinstance(scope.node, ast.Lambda) or id(scope.node) in self._objects:
                found |= {(o, name) for o, name in scope.captures if not self._is_settled(by_id[o], name, scope.node)}
        return found

    def _is_settled(self, owner: _Scope, name: str, function: ast.AST) -> bool:
        """Report whether a variable has the value it keeps when a function in its scope is made."""
        binds = owner.binds[name]
        if len(binds) > 1:
            return False
        if isinstance(binds[0], ast.arg):
            return True
        stmt: ast.AST | None = binds[0]
        while stmt is not None and not isinstance(stmt, (ast.stmt, ast.ExceptHandler)):
            stmt = self._types.parents.get(id(stmt))
        around: ast.AST | None = stmt
        while around is not None and around is not owner.node:
            if isinstance(around, (ast.For, ast.While)):
                return False
            around = self._types.parents.get(id(around))
        end: Any = stmt
        if isinstance(stmt, (ast.With, ast.ExceptHandler)) or type(stmt).__name__ == "Match":
            end = stmt.body[0] if isinstance(stmt, (ast.With, ast.ExceptHandler)) else stmt.cases[0].pattern  # type: ignore[union-attr]
            return (end.lineno, end.col_offset) <= (function.lineno, function.col_offset)  # type: ignore[attr-defined]
        return (end.end_lineno, end.end_col_offset) <= (function.lineno, function.col_offset)  # type: ignore[attr-defined]

    # Generated classes

    def _signature(self, annotation: ast.expr | None, node: ast.AST) -> _Signature:
        name, args = parts(annotation)
        if name != "Callable" or len(args) != 2 or not isinstance(args[0], ast.List):
            shown = ast.unparse(annotation) if annotation is not None else "a function"
            raise refusal(
                node, f"{shown}: write the types of the parameters and the result, as in Callable[[int], str]"
            )
        params, returns = [_plain(a) for a in args[0].elts], _plain(args[1])
        text = f"Callable[[{', '.join(params)}], {returns}]"
        if (found := self.signatures.get(text)) is not None:
            return found
        tag = _tag("_".join([*params, "to", returns]))
        while f"{FUNCTION}{tag}" in {s.name for s in self.signatures.values()}:
            tag += "_"
        made = self.signatures[text] = _Signature(f"{FUNCTION}{tag}", params, returns, text)
        given = "".join(f", a{at}: {p}" for at, p in enumerate(params))
        self._classes += ast.parse(
            f"class {made.name}(ABC):\n"
            f"    def __init__(self, key: int) -> None:\n        self.{KEY}: int = key\n        self.mgen_of: int = 0\n"
            f"    @abstractmethod\n    def {CALL}{tag}(self{given}) -> {returns}:\n        ...\n"
            f"    def __eq__(self, other: {made.name}) -> bool:\n"
            f"        return self.{KEY} == other.{KEY} and self.mgen_of == other.mgen_of\n"
        ).body
        if any(isinstance(n, (ast.Is, ast.IsNot)) for n in self._kept):
            # A bound method is a new object each time it is read; a function is one object.
            same = f"self.mgen_of == 0 or {ADDRESS}(self) == {ADDRESS}(other)"
            method = f"def mgen_is(self, other: {made.name}) -> bool:\n    return self == other and ({same})"
            self._classes[-1].body += ast.parse(method).body  # type: ignore[attr-defined]
        return made

    def _value(self, signature: _Signature, call: str, fields: list[tuple[str, str]], shown: str, of: str = "") -> str:
        """Return the class of a function value: `call` runs it, with its fields as `self.x` and `{given}`."""
        given = ", ".join(f"a{at}" for at in range(len(signature.params)))
        code = call.replace("{given}", given)
        text = f"{signature.name} {fields} {code}"
        if text in self._values:
            return self._values[text]
        name = self._values[text] = f"{VALUE_CLASS}{len(self._values) + 1}"
        self.keys[name] = len(self._values)
        self._shown[name] = shown
        method = signature.name.replace(FUNCTION, CALL, 1)
        lines = [f"class {name}({signature.name}):"]
        lines.append(f"    def __init__(self{''.join(f', {f}: {t}' for f, t in fields)}) -> None:")
        lines.append(f"        super().__init__({self.keys[name]})")
        lines += [f"        self.{f}: {t} = {f}" for f, t in fields]
        if of:
            lines.append(f"        self.mgen_of = {ADDRESS}({of})")
        typed = "".join(f", a{at}: {p}" for at, p in enumerate(signature.params))
        lines.append(f"    def {method}(self{typed}) -> {signature.returns}:")
        lines.append(f"        {'' if signature.returns == 'None' else 'return '}{code}")
        self._classes += ast.parse("\n".join(lines)).body
        return name

    def _cell(self, annotation: ast.expr) -> str:
        """Return the class that holds a variable of this type."""
        held = _plain(annotation)
        if held in self._cells:
            return self._cells[held]
        name = self._cells[held] = f"{_CELL}{len(self._cells) + 1}"
        self._shown[name] = held
        default = self._default(annotation)
        optional = " | None" if default == "None" and "None" not in held else ""
        self._classes += ast.parse(
            f"class {name}:\n    def __init__(self) -> None:\n        self.value: {held}{optional} = {default}\n"
        ).body
        return name

    def _default(self, annotation: ast.expr) -> str:
        """Return a value for a variable that has none yet."""
        name, args = parts(annotation)
        if without_none(annotation) is not annotation and "None" in ast.unparse(annotation):
            return "None"
        if name == "tuple":
            return f"({', '.join(map(self._default, args))},)"
        return _DEFAULTS.get(name, "None")

    # Rewriting

    def _at(self, made: Any, node: ast.AST) -> Any:
        for part in ast.walk(made):
            if isinstance(part, (ast.expr, ast.stmt, ast.keyword, ast.arg)) and not hasattr(part, "lineno"):
                ast.copy_location(part, node)
        return made

    def _type_of(self, owner_id: int, name: str, node: ast.AST) -> ast.expr:
        """Return the type of a captured variable."""
        owner = next(s for s in self._scopes.values() if id(s) == owner_id)
        read = ast.Name(name, ast.Load())
        read.within = owner.binds[name][0]  # type: ignore[attr-defined]
        key = id(owner.node), name
        self._types._scopes[id(read)] = owner.node  # type: ignore[assignment]
        self._kept.append(read)
        found = self._types._known.get(key)
        return found[0] if found else self._typed(read, name, node)

    def _name_captured(self) -> None:
        """Name each captured variable for the functions that take it: two may have the same name in the program."""
        self._names: dict[tuple[int, str], str] = {}
        binders: dict[str, int] = {}
        for scope in self._scopes.values():
            for name in scope.binds.keys() - scope.shared:
                binders[name] = binders.get(name, 0) + 1
        for owner_id, name in dict.fromkeys(c for s in self._scopes.values() for c in sorted(s.captures, key=str)):
            in_cell = (owner_id, name) in self._in_cells
            made = f"{name}_cell" if in_cell else f"{name}_" if binders[name] > 1 or name in ("self", "cls") else name
            while made != name and made in self._used:
                made += "_"
            self._used.add(made)
            self._names[owner_id, name] = made
            if made != name:
                self._shown[f"{made}.value" if in_cell else made] = name

    def _parameters(self, scope: _Scope, node: ast.AST) -> list[tuple[str, str, ast.expr]]:
        """Return the name, type and value here of each variable that a function takes from those around it."""
        found: list[tuple[str, str, ast.expr]] = []
        for key in sorted(scope.captures, key=self._names.__getitem__):
            held = self._type_of(*key, node)
            name = self._names[key]
            if key in self._in_cells:
                found.append((name, self._cell(held), ast.Name(name, ast.Load())))
            else:
                here = key[1] if key[0] == id(self._now) else name
                if here in self._hidden:
                    raise refusal(
                        node, f"a nested function reads '{key[1]}', which a comprehension around the call hides"
                    )
                found.append((name, _plain(held), ast.Name(here, ast.Load())))
        return found

    def _lift(self, scope: _Scope, node: _Function) -> str:
        """Make the body of a nested function a function of the module, and return its name."""
        if scope.name in self._shown:
            return scope.name
        self._shown[scope.name] = node.name if isinstance(node, ast.FunctionDef) else self._text(node)
        added = [ast.arg(name, parse(held)) for name, held, _ in self._parameters(scope, node)]
        before, hidden = self._now, self._hidden
        self._now, self._hidden = scope, frozenset()
        args = node.args
        extra = args.args[len(args.args) - len(args.defaults) :] if isinstance(node, ast.Lambda) else []
        for arg in extra:
            arg.annotation = arg.annotation or self._types._known[id(node), arg.arg][0]
        body: list[ast.stmt]
        returns: ast.expr | None
        if isinstance(node, ast.FunctionDef):
            body, returns = self._body(node, scope), self._types.returned(node)
        else:
            args = ast.arguments([], [*args.args], None, [], [], None, [])
            returns = parts(self._types.of(node))[1][1]
            value = self.visit(node.body)
            body = [ast.Expr(value) if _plain(returns) == "None" else ast.Return(value)]
        args.args = [*added, *args.args]
        self._now, self._hidden = before, hidden
        made = ast.FunctionDef(scope.name, args, body, [], returns)
        if hasattr(node, "type_params"):
            made.type_params = []  # type: ignore[attr-defined,unused-ignore]
        self._lifted.append(ast.fix_missing_locations(self._at(ast.copy_location(made, node), node)))
        return scope.name

    def _body(self, node: ast.FunctionDef, scope: _Scope) -> list[ast.stmt]:
        """Rewrite the body of a function, after the cells of its variables are made."""
        body: list[ast.stmt] = []
        own = [name for name in scope.binds if (id(scope), name) in self._in_cells and name not in scope.shared]
        types = {name: self._type_of(id(scope), name, node) for name in own}
        for name, value in list(zip([a.arg for a in node.args.args][::-1], node.args.defaults[::-1])):
            if isinstance(value, ast.Lambda) or (
                isinstance(value, (ast.Name, ast.Attribute)) and self._is_function(value)
            ):
                arg = next(a for a in node.args.args if a.arg == name)
                if without_none(arg.annotation) is not arg.annotation:
                    raise refusal(node, f"the parameter '{name}' has a function as its default and may be None")
                # Python makes the default once; the function has no state, so each call may make it.
                made = self.visit(value)
                test = ast.Compare(ast.Name(name, ast.Load()), [ast.Is()], [ast.Constant(None)])
                body.append(ast.If(test, [ast.Assign([ast.Name(name, ast.Store())], made)], []))
                node.args.defaults[node.args.defaults.index(value)] = ast.Constant(None)
                arg.annotation = ast.BinOp(arg.annotation, ast.BitOr(), ast.Constant(None))  # type: ignore[arg-type]
        for name in own:
            cell = self._names[id(scope), name]
            body.append(
                ast.Assign(
                    [ast.Name(cell, ast.Store())], ast.Call(ast.Name(self._cell(types[name]), ast.Load()), [], [])
                )
            )
            if isinstance(scope.binds[name][0], ast.arg):
                body.append(ast.Assign([self._in_cell(name, ast.Store())], ast.Name(name, ast.Load())))
        for stmt in node.body:
            made = self.visit(stmt)
            body += made if isinstance(made, list) else [made] if made is not None else []
        for stmt in body:
            self._at(stmt, node)
        return body or [ast.copy_location(ast.Pass(), node)]

    def _in_cell(self, name: str, ctx: ast.expr_context) -> ast.expr:
        owner = self._owner(self._now, name)
        return ast.Attribute(ast.Name(self._names[id(owner), name], ast.Load()), "value", ctx)

    def _is_function(self, node: ast.expr) -> bool:
        """Report whether a name or attribute reads a function of the module, or a method."""
        if isinstance(node, ast.Name):
            return (
                self._owner(self._now, node.id) is None and node.id not in self._hidden and self._types.is_named(node)
            )
        return self._types.method(node) is not None

    def visit_FunctionDef(self, node: ast.FunctionDef) -> Any:
        scope = self._scopes[id(node)]
        if scope.parent is None:
            before, self._now = self._now, scope
            node.body = self._body(node, scope)
            self._now = before
            return node
        kept = [d for d in node.decorator_list if ast.unparse(d).split("(")[0].split(".")[-1] != "wraps"]
        if kept:
            raise refusal(node, f"@{ast.unparse(kept[0])} on the nested function '{node.name}'")
        if any(not isinstance(d, ast.Constant) for d in node.args.defaults):
            raise refusal(
                node, f"a parameter of the nested function '{node.name}' has a default that is not a constant"
            )
        if id(node) not in self._objects:
            self._lift(scope, node)
            return []
        made = self._closure(scope, node, self._types.signature(node))
        target = self.visit(ast.copy_location(ast.Name(node.name, ast.Store()), node))
        return self._at(ast.copy_location(ast.Assign([target], made), node), node)

    def _closure(self, scope: _Scope, node: _Function, slot: ast.expr | None) -> ast.expr:
        """Return the object of a nested function, which holds the variables it reads."""
        signature = self._signature(slot, node)
        added = self._parameters(scope, node)
        name = self._lift(scope, node)
        given = [f"self.{n}" for n, _, _ in added]
        fields, values = [(n, t) for n, t, _ in added], [v for _, _, v in added]
        call = f"{name}({', '.join([*given, *(['{given}'] if signature.params else [])])})"
        if isinstance(node, ast.Lambda):
            for param, default in zip(node.args.args[::-1], node.args.defaults[::-1]):
                if len(signature.params) < len(node.args.args):
                    held = _plain(self._types._known[id(node), param.arg][0])
                    fields.append((f"{param.arg}_given", held))
                    values.append(self.visit(default))
            extra = [f"self.{n}" for n, _ in fields[len(added) :]][::-1]
            call = f"{name}({', '.join([*given, *(['{given}'] if signature.params else []), *extra])})"
        shown = node.name if isinstance(node, ast.FunctionDef) else self._text(node)
        made = self._value(signature, call, fields, shown, "self")
        return ast.Call(ast.Name(made, ast.Load()), values, [])

    def visit_Lambda(self, node: ast.Lambda) -> ast.expr:
        if id(node) in self._inline:
            hidden, self._hidden = self._hidden, self._hidden | {a.arg for a in node.args.args}
            node.body = self.visit(node.body)
            self._hidden = hidden
            return node
        scope = self._scopes[id(node)]
        for name in sorted((scope.reads | scope.calls) & scope.hidden - scope.binds.keys()):
            raise refusal(
                node, f"{self._text(node)} reads '{name}', which a comprehension binds: use a loop, or {name}={name}"
            )
        return self._at(ast.copy_location(self._closure(scope, node, self._types.of(node)), node), node)  # type: ignore[no-any-return]

    def _comprehension(self, node: Any) -> ast.expr:
        hidden, self._hidden = self._hidden, self._hidden | _targets(node)
        self.generic_visit(node)
        self._hidden = hidden
        return node  # type: ignore[no-any-return]

    def visit_ListComp(self, node: ast.ListComp) -> ast.expr:
        return self._comprehension(node)

    def visit_SetComp(self, node: ast.SetComp) -> ast.expr:
        return self._comprehension(node)

    def visit_DictComp(self, node: ast.DictComp) -> ast.expr:
        return self._comprehension(node)

    def visit_GeneratorExp(self, node: ast.GeneratorExp) -> ast.expr:
        return self._comprehension(node)

    def visit_Nonlocal(self, node: ast.Nonlocal) -> list[ast.stmt]:
        return []

    def visit_Assign(self, node: ast.Assign) -> Any:
        target = node.targets[0]
        if len(node.targets) == 1 and isinstance(target, ast.Name) and not self._is_shared(target.id):
            key = self._types.key(target)
            if key not in self._annotated and (found := self._held(target, node.value)) is not None:
                # Without a type, the converter gives the variable the class of the first function it holds.
                self._annotated.add(key)
                self._types.declare(target, found)
                made = ast.AnnAssign(target, copy.deepcopy(found), self.visit(node.value), 1)
                return self._at(ast.copy_location(made, node), node)
        self.generic_visit(node)
        return node

    def _held(self, target: ast.Name, value: ast.expr) -> ast.expr | None:
        """Return the type of a variable that has no annotation, if it holds function values."""
        if isinstance(value, (ast.List, ast.Dict)):
            found = self._types.of(value)
            return found if found is not None and "Callable" in ast.unparse(found) else None
        given = [v for how, v in self._types._values.get(self._types.key(target), []) if not how]
        found = next((t for v in [value, *given] if parts(t := self._types.of(v))[0] == "Callable"), None)
        if found is None or without_none(found) is not found:
            return found
        branches = [b for v in given for b in ([v.body, v.orelse] if isinstance(v, ast.IfExp) else [v])]
        optional = any(isinstance(b, ast.Constant) and b.value is None for b in branches) or any(
            isinstance(b, ast.Call) and len(b.args) == 1 and ast.unparse(b.func).endswith(".get") for b in branches
        )
        return ast.BinOp(copy.deepcopy(found), ast.BitOr(), ast.Constant(None)) if optional else found

    def visit_AnnAssign(self, node: ast.AnnAssign) -> Any:
        self._refuse_field_default(node)
        if node.value is not None:
            node.value = self.visit(node.value)
        target = self.visit(node.target)
        if isinstance(node.target, ast.Name) and target is not node.target:
            if node.value is None:
                return []
            return ast.copy_location(ast.Assign([target], node.value), node)
        node.target = target
        return node

    def _refuse_field_default(self, node: ast.AnnAssign) -> None:
        if isinstance(self._types.parents.get(id(node)), ast.ClassDef) and node.value is not None:
            if parts(node.annotation)[0] == "Callable" and not isinstance(node.value, ast.Constant):
                raise refusal(
                    node,
                    f"{ast.unparse(node)}: a function as the default of a field; pass it, or set it in __post_init__()",
                )

    def visit_For(self, node: ast.For) -> ast.stmt | list[ast.stmt]:
        if isinstance(node.iter, (ast.List, ast.Tuple)) and (found := self._types.of(node.iter)) is not None:
            if "Callable" in ast.unparse(found) and (each := parts(found)[1]):
                # The converter types an unannotated literal by its elements, which are of different classes here.
                self._count += 1
                held = ast.Name(f"mgen_functions{self._count}", ast.Store())
                values = ast.copy_location(ast.List([self.visit(e) for e in node.iter.elts], ast.Load()), node)
                stored = ast.AnnAssign(held, parse(f"list[{ast.unparse(each[0])}]"), values, 1)
                node.iter = ast.copy_location(ast.Name(held.id, ast.Load()), node)
                loop = self.visit_For(node)
                return [self._at(ast.copy_location(stored, node), node), loop]
        names = {n.id for n in ast.walk(node.target) if isinstance(n, ast.Name)}
        moved = [n for n in sorted(names) if self._is_shared(n)]
        node.iter = self.visit(node.iter)
        node.body = self._all(node.body)
        node.orelse = self._all(node.orelse)
        node.body[:0] = [
            self._at(ast.Assign([self._in_cell(n, ast.Store())], ast.Name(n, ast.Load())), node) for n in moved
        ]
        return node

    def _all(self, stmts: list[ast.stmt]) -> list[ast.stmt]:
        made: list[ast.stmt] = []
        for stmt in stmts:
            new = self.visit(stmt)
            made += new if isinstance(new, list) else [new] if new is not None else []
        return made

    def _is_shared(self, name: str) -> bool:
        owner = self._owner(self._now, name)
        return owner is not None and (id(owner), name) in self._in_cells and name not in self._hidden

    def visit_ExceptHandler(self, node: ast.ExceptHandler) -> ast.ExceptHandler:
        if node.name and any(name == node.name for s in self._now.children for _, name in s.captures):
            raise refusal(node, f"a nested function reads the exception '{node.name}'")
        node.body = self._all(node.body)
        return node

    def visit_With(self, node: ast.With) -> ast.With:
        for item in node.items:
            for name in ast.walk(item.optional_vars) if item.optional_vars is not None else []:
                if isinstance(name, ast.Name) and self._is_shared(name.id):
                    raise refusal(node, f"a nested function reads '{name.id}', which is bound more than once")
        self.generic_visit(node)
        return node

    def generic_visit(self, node: ast.AST) -> ast.AST:
        if isinstance(node, MATCH_NAMES) and any(name and self._is_shared(name) for name in bound_texts(node)):
            raise refusal(node, f"a nested function reads '{bound_texts(node)[0]}', which is bound more than once")
        return super().generic_visit(node)

    def visit_NamedExpr(self, node: ast.NamedExpr) -> ast.expr:
        if self._is_shared(node.target.id):
            raise refusal(node, f"{ast.unparse(node)}: a nested function reads '{node.target.id}'; use a statement")
        node.value = self.visit(node.value)
        return node

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id in self._hidden:
            return node
        if self._is_shared(node.id):
            return self._at(ast.copy_location(self._in_cell(node.id, node.ctx), node), node)  # type: ignore[no-any-return]
        owner = self._owner(self._now, node.id)
        if owner is not None:
            if owner is self._now:
                return node
            return ast.copy_location(ast.Name(self._names[id(owner), node.id], node.ctx), node)
        if isinstance(node.ctx, ast.Load) and self._types.is_named(node):
            function = self._types._functions[node.id]
            return self._reference(node, node.id, self._types.signature(function))
        known = node.id in _BUILTINS or node.id in self._types._classes
        if known and isinstance(node.ctx, ast.Load) and self._types.declared(node) is None:
            slot = without_none(self._types.expected(node)) or self._from_siblings(node)
            if parts(slot)[0] == "Callable":
                return self._reference(node, node.id, slot)
            if node.id not in ("int", "str", "float", "bool", *self._types._classes):
                raise refusal(node, f"'{node.id}' as a value: annotate what holds it as Callable[[...], ...]")
        return node

    def _unbound(self, node: ast.Attribute, owner: str, own: ast.expr | None) -> ast.expr:
        """Return the object of `C.m`, which runs the method of C even for an instance of a subclass."""
        for name, stmt in self._types._classes.items():
            base = name
            while base in self._types._classes and base != owner:
                base = next((ast.unparse(b) for b in self._types._classes[base].bases), "")
            if name != owner and base == owner and any(getattr(s, "name", "") == node.attr for s in stmt.body):
                raise refusal(node, f"{ast.unparse(node)} as a value: '{name}' overrides it; use a lambda")
        signature = self._signature(own, node)
        rest = ", ".join(f"a{at}" for at in range(1, len(signature.params)))
        made = self._value(signature, f"a0.{node.attr}({rest})", [], ast.unparse(node))
        return self._at(ast.copy_location(ast.Call(ast.Name(made, ast.Load()), [], []), node), node)  # type: ignore[no-any-return]

    def _reference(self, node: ast.expr, name: str, own: ast.expr | None) -> ast.expr:
        """Return the object of a function of the module, a class or a builtin."""
        slot = without_none(self._types.expected(node))
        signature = self._signature(slot if parts(slot)[0] == "Callable" else own, node)
        made = self._value(signature, f"{name}({{given}})", [], name)
        return self._at(ast.copy_location(ast.Call(ast.Name(made, ast.Load()), [], []), node), node)  # type: ignore[no-any-return]

    def visit_Compare(self, node: ast.Compare) -> ast.expr:
        sides = [node.left, *node.comparators]
        identity = [op for op in node.ops if isinstance(op, (ast.Is, ast.IsNot))]
        if identity and not any(isinstance(s, ast.Constant) for s in sides):
            types = [self._types.of(s) for s in sides]
            if any(parts(t)[0] == "Callable" for t in types):
                if len(sides) > 2 or any(t is None or without_none(t) is not t for t in types):
                    raise refusal(node, f"{ast.unparse(node)}: 'is' of function values that may be None")
                call = ast.Call(ast.Attribute(self.visit(node.left), "mgen_is", ast.Load()), [self.visit(sides[1])], [])
                made = call if isinstance(identity[0], ast.Is) else ast.UnaryOp(ast.Not(), call)
                return self._at(ast.copy_location(made, node), node)  # type: ignore[no-any-return]
        self.generic_visit(node)
        return node

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        found = self._types.method(node) if isinstance(node.ctx, ast.Load) else None
        slot = without_none(self._types.expected(node)) if isinstance(node.ctx, ast.Load) else None
        wanted = parts(slot)[0] == "Callable"
        held = self._types.of(node.value) if found or wanted else None
        if (
            wanted
            and isinstance(node.value, ast.Name)
            and node.value.id == "str"
            and self._types.declared(node.value) is None
        ):
            signature = self._signature(slot, node)
            rest = ", ".join(f"a{at}" for at in range(1, len(signature.params)))
            made = self._value(signature, f"a0.{node.attr}({rest})", [], ast.unparse(node))
            return self._at(ast.copy_location(ast.Call(ast.Name(made, ast.Load()), [], []), node), node)  # type: ignore[no-any-return]
        builtin = wanted and found is None and parts(held)[0] in _HELD
        if (
            found is None
            and not builtin
            and isinstance(node.ctx, ast.Load)
            and node.attr not in ("maxlen", "default_factory")
        ):
            if parts(self._types.of(node.value))[0] in _HELD:
                raise refusal(node, f"{ast.unparse(node)} as a value: annotate what holds it as Callable[[...], ...]")
        if found is None and not builtin:
            node.value = self.visit(node.value)
            return node
        own = self._types.of(node)
        signature = self._signature(slot if wanted else own, node)
        text = ast.unparse(node)
        if self._types.is_class(node.value):
            assert found is not None and isinstance(node.value, ast.Name)
            if found[0].decorator_list:
                return self._reference(node, text, own)
            return self._unbound(node, node.value.id, own)
        made = self._value(signature, f"self.on.{node.attr}({{given}})", [("on", _plain(held))], text, "on")  # type: ignore[arg-type]
        call = ast.Call(ast.Name(made, ast.Load()), [self.visit(node.value)], [])
        return self._at(ast.copy_location(call, node), node)  # type: ignore[no-any-return]

    def visit_keyword(self, node: ast.keyword) -> ast.keyword:
        call = self._types.parents.get(id(node))
        name = ast.unparse(call.func).split(".")[-1] if isinstance(call, ast.Call) else ""
        if (
            node.arg == "key"
            and name in ("sorted", "min", "max", "sort")
            and isinstance(node.value, (ast.Name, ast.Attribute, ast.Subscript, ast.IfExp))
        ):
            value = node.value
            if self._types.is_named(value) if isinstance(value, ast.Name) else False:
                return node
            if parts(self._types.of(value))[0] != "Callable":
                return node
            item = f"mgen_item{value.col_offset}"
            made = ast.Call(value, [ast.Name(item, ast.Load())], [])
            hidden, self._hidden = self._hidden, self._hidden | {item}
            body = self.visit(self._at(ast.copy_location(made, value), value))
            self._hidden = hidden
            args = ast.arguments([], [ast.arg(item)], None, [], [], None, [])
            node.value = self._at(ast.copy_location(ast.Lambda(args, body), value), value)
            return node
        if node.arg == "default_factory" and name == "field":
            return node
        node.value = self.visit(node.value)
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        func = node.func
        if called(node) == "defaultdict" and isinstance(node.args[0] if node.args else None, ast.Name):
            node.args = [node.args[0], *(self.visit(a) for a in node.args[1:])]
            return node
        if called(node) == "isinstance":
            node.args = [self.visit(node.args[0]), *node.args[1:]]
            return node
        node.args = [self.visit(a) for a in node.args]
        node.keywords = [self.visit(k) for k in node.keywords]
        if isinstance(func, ast.Name) and func.id not in self._hidden:
            owner = self._owner(self._now, func.id)
            nested = self._nested(owner, func.id)
            if nested is not None:
                assert isinstance(nested.node, ast.FunctionDef)
                given = [value for _, _, value in self._parameters(nested, node)]
                named = {
                    n.target.id
                    for a in [*node.args, *node.keywords]
                    for n in ast.walk(a)
                    if isinstance(n, ast.NamedExpr)
                }
                if named & {n.id for n in given if isinstance(n, ast.Name)}:
                    raise refusal(
                        node, f"{ast.unparse(node)}: the function reads a name that `:=` binds here; use a statement"
                    )
                node.func = ast.copy_location(ast.Name(nested.name, ast.Load()), func)
                node.args = [*(self._at(ast.copy_location(v, node), node) for v in given), *node.args]
                return node
            if owner is None and self._types.is_named(func):
                return node
        held = self._types.of(func)
        is_method = isinstance(func, ast.Attribute) and self._types.method(func) is not None
        if parts(held)[0] != "Callable" or is_method:
            if isinstance(func, ast.Attribute):
                func.value = self.visit(func.value)
            elif not isinstance(func, ast.Name):
                node.func = self.visit(func)
            return node
        if node.keywords or any(isinstance(a, ast.Starred) for a in node.args):
            raise refusal(node, f"{ast.unparse(node)}: a call of a function value takes plain arguments")
        signature = self._signature(held, node)
        if len(node.args) != len(signature.params):
            raise refusal(node, f"{ast.unparse(node)} gives {len(node.args)} arguments to a {signature.text}")
        method = signature.name.replace(FUNCTION, CALL, 1)
        node.func = ast.copy_location(ast.Attribute(self.visit(func), method, ast.Load()), func)
        return node

    def _annotate(self, body: Iterable[ast.stmt]) -> None:
        """Name the class of each signature in the annotations."""
        outer = self

        class Replace(ast.NodeTransformer):
            def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
                if ast.unparse(node.value).split(".")[-1] != "Callable":
                    self.generic_visit(node)
                    return node
                return ast.copy_location(ast.Name(outer._signature(node, node).name, ast.Load()), node)

            def visit_Name(self, node: ast.Name) -> ast.expr:
                return outer._signature(node, node) if node.id == "Callable" else node  # type: ignore[return-value]

        for stmt in body:
            for holder, name in _annotations(stmt):
                setattr(holder, name, Replace().visit(getattr(holder, name)))


def _annotations(tree: ast.AST) -> list[tuple[ast.AST, str]]:
    """Return each node that holds an annotation, and the field it is in."""
    found: list[tuple[ast.AST, str]] = []
    for node in ast.walk(tree):
        if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
            found.append((node, "annotation"))
        elif isinstance(node, ast.FunctionDef) and node.returns is not None:
            found.append((node, "returns"))
    return found


def _plain(annotation: ast.expr) -> str:
    """Return the text of a type, without quotes."""
    if isinstance(annotation, ast.Constant) and isinstance(annotation.value, str):
        annotation = parse(annotation.value)
    text = re.sub(r"\b(List|Dict|Set|Tuple)\[", lambda m: m.group().lower(), ast.unparse(annotation))
    return re.sub(r"['\"]", "", text)


def _tag(text: str) -> str:
    return re.sub(r"\W+", "_", text).strip("_")
