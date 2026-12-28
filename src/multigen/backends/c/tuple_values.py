"""Translate tuples for the C backend.

A tuple is held as an instance of a small generated class with one field per element, such as
`mgen_tup_int_str`. Lists, dicts, fields and the cycle collector then treat it as any other instance,
and it is freed when its last reference goes. `named_tuples` does the same for a NamedTuple.

- `Unpacking` rewrites statements that only take tuples apart: `a, b = b, a`, `for i, x in enumerate(xs)`
  and `for x, y in zip(xs, ys)` build no tuple.
- `TupleTypes` names the class of each tuple type and writes its Python source, which is translated with
  the program.

`OptionalValues` rewrites the expressions that build, index, compare or print a tuple.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Callable

from ..errors import SourceLocation, UnsupportedFeatureError

PREFIX = "mgen_tup_"
FIELD = "mgen_item_"
UNPACK, ITEM, REPR = "mgen_unpack", "mgen_item", "mgen_repr"  # Calls the converter translates itself.
REST = "mgen_rest"  # The list of a starred target, from a value and the number of elements before and after it.
MATCHES = "mgen_matches"  # A test of `match` that depends on the type of a value.
_HELPERS = ("equal", "less", "atmost", "eq", "lt", "le", "gt", "ge")  # The last five compare dataclasses.


def is_tuple_helper(name: str) -> bool:
    """Report whether a function is one of the generated comparisons."""
    return any(name.startswith(f"mgen_{kind}_") for kind in _HELPERS)


class TupleTypes:
    """The tuple types of a module: a class for each."""

    def __init__(self) -> None:
        self.elements: dict[str, list[ast.expr]] = {}  # class -> the types of its elements
        self.location: dict[str, SourceLocation] = {}  # where each class is first used

    def name(self, elements: list[ast.expr], node: ast.AST) -> str:
        """Return the class of a tuple with these element types."""
        if not elements or any(isinstance(e, ast.Constant) for e in elements):
            shown = f"tuple[{', '.join(map(ast.unparse, elements)) or '()'}]"
            raise UnsupportedFeatureError(
                f"{shown} is not supported: a tuple has a fixed number of elements, one or more; use a list",
                SourceLocation.from_ast_node(node),
            )
        types = [ast.unparse(e) for e in elements]
        base = PREFIX + "_".join(re.sub(r"\W+", "_", t).strip("_").removeprefix(PREFIX) for t in types)
        name, count = base, 2
        while name in self.elements and [ast.unparse(e) for e in self.elements[name]] != types:
            name, count = f"{base}_{count}", count + 1
        if name not in self.elements:
            self.elements[name] = elements
            self.location[name] = SourceLocation.from_ast_node(node)
        return name

    def source(self, name: str, nullable: bool) -> list[ast.stmt]:
        """Return the class and its comparisons as Python statements."""
        tag, elements = name.removeprefix(PREFIX), self.elements[name]
        fields = [f"{FIELD}{at}" for at in range(len(elements))]
        params = "".join(f", {f}: {ast.unparse(e)}" for f, e in zip(fields, elements))
        stores = "\n".join(f"        self.{f}: {ast.unparse(e)} = {f}" for f, e in zip(fields, elements))
        code = f"class {name}:\n    def __init__(self{params}) -> None:\n{stores}\n"
        none = "    if x is None or y is None:\n        return x is None and y is None\n" if nullable else ""
        same = " and ".join(f"x.{f} == y.{f}" for f in fields)
        code += f"def mgen_equal_{tag}(x: {name}, y: {name}) -> bool:\n{none}    return {same}\n"
        for kind, op in (("less", "<"), ("atmost", "<=")):
            code += f"def mgen_{kind}_{tag}(x: {name}, y: {name}) -> bool:\n"
            for f in fields[:-1]:
                code += f"    if x.{f} != y.{f}:\n        return x.{f} {op} y.{f}\n"
            code += f"    return x.{fields[-1]} {op} y.{fields[-1]}\n"
        made = ast.parse(code).body
        for stmt in made:
            for node in ast.walk(stmt):
                if hasattr(node, "lineno"):
                    node.lineno = node.end_lineno = 1  # type: ignore[attr-defined]
        return made

    def readable(self, message: str) -> str:
        """Return a diagnostic in the program's terms, without the generated names."""
        for name in sorted(self.elements, key=len, reverse=True):
            shown = f"tuple[{', '.join(map(ast.unparse, self.elements[name]))}]"
            message = re.sub(rf"\b{name}\(", "(", message)
            message = re.sub(rf"\b{name}\b\*?", shown, message)
        message = re.sub(rf"\b(?:{UNPACK}|{ITEM}|{REPR}|{REST}|{MATCHES})\(", "(", message)
        return re.sub(rf"\.{FIELD}(\d+)", r"[\1]", message)


def _call(name: str, *args: ast.expr) -> ast.Call:
    return ast.Call(ast.Name(name, ast.Load()), list(args), [])


def position(expr: ast.Subscript, size: int) -> int | None:
    """Return the index a subscript of a tuple names, or None if it is not a constant in range."""
    index, sign = expr.slice, 1
    if isinstance(index, ast.UnaryOp) and isinstance(index.op, ast.USub):
        index, sign = index.operand, -1
    if not isinstance(index, ast.Constant) or type(index.value) is not int:
        return None
    at = sign * index.value
    return at % size if -size <= at < size else None


def _load(name: str) -> ast.Name:
    return ast.Name(name, ast.Load())


def _store(name: str) -> ast.Name:
    return ast.Name(name, ast.Store())


def is_items(expr: ast.expr) -> bool:
    """Report whether an expression is `d.items()`."""
    return isinstance(expr, ast.Call) and isinstance(expr.func, ast.Attribute) and expr.func.attr == "items"


def called(expr: ast.expr) -> str:
    """Return the name a call calls, else ''."""
    return expr.func.id if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) else ""


class _EachCall(ast.NodeTransformer):
    """Replaces each call of a tree by what a function returns for it, innermost first."""

    def __init__(self, replace: Callable[[ast.Call], ast.expr]) -> None:
        self._replace = replace

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        return self._replace(node)


class Unpacking:
    """Rewrites assignments to several targets, and loops over several names, to assignments of one name each."""

    def __init__(self, tree: ast.Module) -> None:
        self._defined = {s.name for s in tree.body if isinstance(s, (ast.FunctionDef, ast.ClassDef))}
        self._methods = {n.name for n in ast.walk(tree) if isinstance(n, ast.FunctionDef)}
        self._count = 0
        self.changed = False

    def pairs(self, tree: ast.Module) -> None:
        """Rewrite the calls that make a list or dict of enumerate() or zip()."""
        _EachCall(self._pairs_in).visit(tree)

    def rewrite(self, tree: ast.Module) -> None:
        """Rewrite every function of a module in place."""
        for node in ast.walk(tree):
            if isinstance(node, ast.Compare) and len(node.ops) == 1 and isinstance(node.ops[0], (ast.In, ast.NotIn)):
                side = node.comparators[0]
                if isinstance(side, ast.Tuple):
                    node.comparators[0] = ast.copy_location(ast.List(side.elts, ast.Load()), side)
            elif isinstance(node, (ast.For, ast.comprehension)) and isinstance(node.iter, ast.Tuple):
                node.iter = ast.copy_location(ast.List(node.iter.elts, ast.Load()), node.iter)
        for node in ast.walk(tree):
            if isinstance(node, ast.FunctionDef):
                node.body = self._block(node.body)

    def _name(self, kind: str) -> str:
        self._count += 1
        return f"__mgen_{kind}{self._count}_"  # The converter counts its own names, which end in the number.

    def _block(self, stmts: list[ast.stmt]) -> list[ast.stmt]:
        made: list[ast.stmt] = []
        for stmt in stmts:
            new = self._statement(stmt)
            if new != [stmt]:
                self.changed = True
                for part in new:
                    for node in ast.walk(part):
                        if isinstance(node, (ast.expr, ast.stmt)) and not hasattr(node, "lineno"):
                            ast.copy_location(node, stmt)
            made += new
        return made

    def _statement(self, stmt: ast.stmt) -> list[ast.stmt]:
        if isinstance(stmt, ast.Assign):
            return self._assign(stmt)
        if isinstance(stmt, ast.For) and (new := self._loop(stmt)) is not None:
            return self._block(new)
        for field in ("body", "orelse", "finalbody"):
            if inner := getattr(stmt, field, None):
                setattr(stmt, field, self._block(inner))
        for handler in getattr(stmt, "handlers", []):
            handler.body = self._block(handler.body)
        return [stmt]

    @staticmethod
    def _fresh(value: ast.expr) -> bool:
        """Report whether a value is the same whenever it is evaluated, and shared with nothing."""
        return isinstance(value, ast.Constant) or (
            isinstance(value, (ast.List, ast.Dict))
            and not any(isinstance(n, ast.expr) for n in ast.iter_child_nodes(value))
        )

    def _assign(self, stmt: ast.Assign) -> list[ast.stmt]:
        """Rewrite `a, b = x, y`, `a, b = f()` and `a = b = x`."""
        target, value = stmt.targets[0], stmt.value
        if len(stmt.targets) > 1:
            if isinstance(value, ast.Constant):
                return [s for t in stmt.targets for s in self._assign(ast.Assign([t], copy.deepcopy(value)))]
            held = self._name("shared")
            made: list[ast.stmt] = [ast.Assign([_store(held)], value)]
            return made + [s for t in stmt.targets for s in self._assign(ast.Assign([t], _load(held)))]
        if not isinstance(target, (ast.Tuple, ast.List)):
            return [stmt]
        at = star_of(target)
        if not isinstance(value, (ast.Tuple, ast.List)):
            return self._take_apart(target, value)
        if at is not None and len(value.elts) >= len(target.elts) - 1:
            end = at + 1 + len(value.elts) - len(target.elts)
            rest: list[ast.expr] = [ast.copy_location(ast.List(value.elts[at:end], ast.Load()), value)]
            value = ast.Tuple([*value.elts[:at], *rest, *value.elts[end:]], ast.Load())
            target = ast.Tuple([_unstarred(t) for t in target.elts], ast.Store())
        if len(value.elts) != len(target.elts):
            raise UnsupportedFeatureError(f"{ast.unparse(stmt)} raises ValueError in Python")
        if self._in_turn(target.elts, value.elts):
            return [s for t, v in zip(target.elts, value.elts) for s in self._assign(ast.Assign([t], v))]
        before: list[ast.stmt] = []
        after: list[ast.stmt] = []
        for part, given in zip(target.elts, value.elts):
            if not self._fresh(given):
                held = self._name("value")
                before.append(ast.Assign([_store(held)], given))
                given = _load(held)
            after += self._assign(ast.Assign([part], given))
        return before + after

    def _in_turn(self, targets: list[ast.expr], values: list[ast.expr]) -> bool:
        """Report whether each value may be stored before the next is read."""
        if not all(isinstance(t, ast.Name) for t in targets):
            return False
        names = [t.id for t in targets if isinstance(t, ast.Name)]
        return all(
            self._fresh(v) or (isinstance(v, ast.Name) and v.id not in names[: at + 1]) or at == 0
            for at, v in enumerate(values)
        )

    def _take_apart(self, target: ast.Tuple | ast.List, value: ast.expr) -> list[ast.stmt]:
        """Return statements that store each element of one value."""
        held, made = value, []
        if not isinstance(value, ast.Name) or value.id in {n.id for n in ast.walk(target) if isinstance(n, ast.Name)}:
            name = self._name("whole")
            made.append(ast.Assign([_store(name)], value))
            held = _load(name)
        star = star_of(target)
        size: list[ast.expr] = [ast.Constant(len(target.elts) - (star is not None))]
        if star is not None:
            size.append(ast.Constant("at least"))
        made_all: list[ast.stmt] = [*made, ast.Expr(_call(UNPACK, copy.deepcopy(held), *size))]
        stores: list[ast.stmt] = []
        for part, read in zip(target.elts, element_reads(target, held)):
            if any(isinstance(_unstarred(t), ast.Subscript) for t in target.elts):
                # A store in a list may change what a later target reads.
                name = self._name("value")
                made_all.append(ast.Assign([_store(name)], read))
                read = _load(name)
            stores += self._assign(ast.Assign([_unstarred(part)], read))
        return made_all + stores

    def _builtin(self, expr: ast.expr, name: str) -> ast.Call | None:
        return expr if isinstance(expr, ast.Call) and called(expr) == name and name not in self._defined else None

    def _pairs_in(self, call: ast.Call) -> ast.expr:
        """Rewrite list(zip(xs, ys)) to a list of tuples, and dict() of pairs to a dict comprehension."""
        name = called(call)
        if name not in ("list", "sorted", "min", "max", "set", "dict") or name in self._defined or len(call.args) != 1:
            return call
        source = call.args[0]
        if self._builtin(source, "enumerate") or self._builtin(source, "zip"):
            assert isinstance(source, ast.Call)
            size = 2 if called(source) == "enumerate" else len(source.args)
            names = [self._name("part") for _ in range(size)]
            target = ast.Tuple([_store(n) for n in names], ast.Store())
            pairs = ast.ListComp(
                ast.Tuple([_load(n) for n in names], ast.Load()), [ast.comprehension(target, source, [], 0)]
            )
            call.args = [ast.fix_missing_locations(ast.copy_location(pairs, call))]
            self.changed = True
        pairs_of = call.args[0]
        if (
            name == "dict"
            and isinstance(pairs_of, (ast.ListComp, ast.GeneratorExp))
            and isinstance(pairs_of.elt, ast.Tuple)
        ):
            if len(pairs_of.elt.elts) == 2 and not call.keywords:
                key, value = pairs_of.elt.elts
                return ast.copy_location(ast.DictComp(key, value, pairs_of.generators), call)
        return call

    def _loop(self, stmt: ast.For) -> list[ast.stmt] | None:
        """Rewrite a loop over enumerate(), zip(), tuples or a literal; None leaves the loop as it is."""
        target = stmt.target

        def loop(into: ast.expr, source: ast.expr, first: list[ast.stmt]) -> ast.For:
            return ast.copy_location(ast.For(into, source, [*first, *stmt.body], stmt.orelse), stmt)

        if isinstance(stmt.iter, (ast.ListComp, ast.Constant, ast.JoinedStr)) or (
            isinstance(stmt.iter, ast.List) and stmt.iter.elts
        ):
            name = self._name("source")
            return [ast.Assign([_store(name)], stmt.iter), loop(target, _load(name), [])]

        if (call := self._builtin(stmt.iter, "enumerate")) is not None:
            source, start = enumerate_arguments(call)
            if not isinstance(target, ast.Tuple) or len(target.elts) != 2:
                raise UnsupportedFeatureError(f"for {ast.unparse(target)} in {ast.unparse(call)}: name both values")
            if star_of(target) is not None:
                raise UnsupportedFeatureError(f"for {ast.unparse(target)} in {ast.unparse(call)}: name both values")
            count = self._name("count")
            step: list[ast.stmt] = [
                ast.Assign([target.elts[0]], _load(count)),
                ast.AugAssign(_store(count), ast.Add(), ast.Constant(1)),
            ]
            return [ast.Assign([_store(count)], start), loop(target.elts[1], source, step)]
        if (call := self._builtin(stmt.iter, "zip")) is not None:
            return self._zip(stmt, call, loop)
        if isinstance(target, ast.Tuple):
            names = [e.id for e in target.elts if isinstance(e, ast.Name)]
            if is_items(stmt.iter) and len(target.elts) == 2:
                if len(names) == 2:
                    return None
                key, value = self._name("key"), self._name("value")
                parts: list[ast.stmt] = [ast.Assign([target], ast.Tuple([_load(key), _load(value)], ast.Load()))]
                return [loop(ast.Tuple([_store(key), _store(value)], ast.Store()), stmt.iter, parts)]
            whole = self._name("item")
            return [loop(_store(whole), stmt.iter, [ast.Assign([target], _load(whole))])]
        if is_items(stmt.iter) and "items" not in self._methods:
            key, value = self._name("key"), self._name("value")
            pair = ast.Tuple([_load(key), _load(value)], ast.Load())
            both = ast.Tuple([_store(key), _store(value)], ast.Store())
            return [loop(both, stmt.iter, [ast.Assign([target], pair)])]
        return None

    def _zip(self, stmt: ast.For, call: ast.Call, loop: object) -> list[ast.stmt]:
        """Loop over the first argument, and stop where another ends."""
        target = stmt.target
        if call.keywords or len(call.args) < 2 or any(isinstance(a, ast.Starred) for a in call.args):
            raise UnsupportedFeatureError(f"{ast.unparse(call)} is not supported: zip() takes two or more iterables")
        if stmt.orelse:
            raise UnsupportedFeatureError(f"a loop over {ast.unparse(call)} with an else clause is not supported")
        if not isinstance(target, ast.Tuple) or len(target.elts) != len(call.args) or star_of(target) is not None:
            raise UnsupportedFeatureError(f"for {ast.unparse(target)} in {ast.unparse(call)}: name every value")
        before: list[ast.stmt] = []
        sources: list[ast.expr] = []
        for at, source in enumerate(call.args):
            if at and called(source) == "range":
                source = listed(source, self._name("each"))
            if not (at == 0 and called(source) == "range"):
                name = self._name("source")
                before.append(ast.Assign([_store(name)], source))
                source = _load(name)
            sources.append(source)
        count, first = self._name("count"), self._name("item")
        before.append(ast.Assign([_store(count)], ast.Constant(0)))
        body: list[ast.stmt] = [
            ast.If(ast.Compare(_load(count), [ast.GtE()], [_call("len", copy.deepcopy(s))]), [ast.Break()], [])
            for s in sources[1:]
        ]
        reads: list[ast.expr] = [_load(first), *(_call(ITEM, copy.deepcopy(s), _load(count)) for s in sources[1:])]
        body += [ast.Assign([part], read) for part, read in zip(target.elts, reads)]
        body.append(ast.AugAssign(_store(count), ast.Add(), ast.Constant(1)))
        return [*before, ast.copy_location(ast.For(_store(first), sources[0], [*body, *stmt.body], []), stmt)]


def listed(source: ast.expr, name: str) -> ast.expr:
    """Return `[name for name in source]`."""
    made = ast.ListComp(_load(name), [ast.comprehension(_store(name), source, [], 0)])
    return ast.fix_missing_locations(ast.copy_location(made, source))


def enumerate_arguments(call: ast.Call) -> tuple[ast.expr, ast.expr]:
    """Return what enumerate() runs over and its first number."""
    given = [*call.args[1:], *(k.value for k in call.keywords if k.arg == "start")]
    simple = all(isinstance(g, (ast.Constant, ast.Name)) for g in given)
    if not call.args or len(given) + 1 != len(call.args) + len(call.keywords) or len(given) > 1 or not simple:
        raise UnsupportedFeatureError(
            f"{ast.unparse(call)} is not supported: use enumerate(xs) or enumerate(xs, start)"
        )
    return call.args[0], given[0] if given else ast.Constant(0)


def star_of(target: ast.expr) -> int | None:
    """Return the position of a target's starred part, if it has one."""
    parts = target.elts if isinstance(target, (ast.Tuple, ast.List)) else []
    return next((at for at, part in enumerate(parts) if isinstance(part, ast.Starred)), None)


def _unstarred(target: ast.expr) -> ast.expr:
    return target.value if isinstance(target, ast.Starred) else target


def element_reads(target: ast.Tuple | ast.List, whole: ast.expr) -> list[ast.expr]:
    """Return what each part of a target reads of the value it takes apart."""
    size, star = len(target.elts), star_of(target)
    made: list[ast.expr] = []
    for at in range(size):
        if at == star:
            made.append(_call(REST, copy.deepcopy(whole), ast.Constant(at), ast.Constant(size - at - 1)))
            continue
        index: ast.expr = ast.Constant(at)
        if star is not None and at > star:
            index = ast.UnaryOp(ast.USub(), ast.Constant(size - at))
        made.append(ast.Subscript(copy.deepcopy(whole), index, ast.Load()))
    return made


class Substitute(ast.NodeTransformer):
    """Replaces names by expressions, except where a nested comprehension binds them."""

    def __init__(self, given: dict[str, ast.expr]) -> None:
        self._given = given

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id not in self._given or not isinstance(node.ctx, ast.Load):
            return node
        return ast.copy_location(copy.deepcopy(self._given[node.id]), node)

    def _nested(self, node: ast.ListComp | ast.SetComp | ast.DictComp) -> ast.expr:
        bound = {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}
        if bound & set(self._given):
            raise UnsupportedFeatureError(f"{ast.unparse(node)} binds a name of the comprehension around it")
        self.generic_visit(node)
        return node

    def visit_ListComp(self, node: ast.ListComp) -> ast.expr:
        return self._nested(node)

    def visit_SetComp(self, node: ast.SetComp) -> ast.expr:
        return self._nested(node)

    def visit_DictComp(self, node: ast.DictComp) -> ast.expr:
        return self._nested(node)


def parts_of(target: ast.expr, whole: ast.expr) -> dict[str, ast.expr]:
    """Return what each name of a target reads, given the value it takes apart."""
    if isinstance(target, ast.Name):
        return {target.id: whole}
    if not isinstance(target, ast.Tuple):
        raise UnsupportedFeatureError(f"the target {ast.unparse(target)} is not supported in a comprehension")
    made: dict[str, ast.expr] = {}
    for part, read in zip(target.elts, element_reads(target, whole)):
        made |= parts_of(_unstarred(part), read)
    return made
