"""Refuse programs whose result depends on two names sharing one list, dict or set.

Python binds names to objects; C copies a container's header. A copy shares a list's buffer, so
element stores agree, but a resize or a dict or set insertion reaches one copy only. Where such a
change can follow a binding that made a second name, the function is refused. Class instances are
held by pointer, as Python holds them, so an instance is never a second name itself; a container
field of one is, and a method or function that changes the instance may change that field.

A path names a value: `("xs",)`, `("self", "pos")`, `("rows", "[]")` for any element of rows.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator
from typing import Protocol

from ..converter_utils import MUTATING_METHODS
from ..errors import UnsupportedFeatureError

Path = tuple[str, ...]

ELEMENT = "[]"
_RESIZING = MUTATING_METHODS - {"sort", "reverse"}
_SHRINKING = frozenset({"pop", "remove", "clear", "discard"})


class AliasTypes(Protocol):
    """Type queries the check needs from the converter."""

    def alias_kind(self, path: Path) -> str | None:
        """Return "vec", "map", "set" or "struct" for a path holding such a value, else None."""
        ...

    def mutating_positions(self, call: ast.Call) -> set[int]:
        """Return the argument positions the callee mutates in place."""
        ...

    def mutates_receiver(self, call: ast.Call) -> bool:
        """Report whether a method call may mutate its receiver."""
        ...

    def call_captures(self, call: ast.Call) -> bool:
        """Report whether the callee may return or store one of its arguments or its receiver."""
        ...

    def instance_fields(self, path: Path) -> list[Path]:
        """Return the paths of the container fields an instance path reaches, else []."""
        ...

    def changed_instances(self, call: ast.Call) -> set[int]:
        """Return the positions of instance arguments the callee may change; -1 is the receiver."""
        ...

    def instance_split(self, path: Path) -> tuple[str, Path] | None:
        """Return (class, rest of the path) for the deepest instance a path goes through, else None."""
        ...

    def class_reaches(self, outer: str, inner: str) -> bool:
        """Report whether an instance of `outer` is, or reaches through its fields, an instance of `inner`."""
        ...

    def instance_class(self, path: Path) -> str | None:
        """Return the class of the instance a path holds, else None."""
        ...


def path_of(expr: ast.expr) -> Path | None:
    """Return the path an expression reads, or None if it builds a new value."""
    if isinstance(expr, ast.Name):
        return (expr.id,)
    if isinstance(expr, ast.Attribute):
        base = path_of(expr.value)
        return None if base is None else (*base, expr.attr)
    if isinstance(expr, ast.Subscript) and not isinstance(expr.slice, ast.Slice):
        base = path_of(expr.value)
        return None if base is None else (*base, ELEMENT)
    return None


def _sources(expr: ast.expr) -> Iterator[ast.expr]:
    """Yield the subexpressions whose value an expression may evaluate to."""
    if isinstance(expr, ast.IfExp):
        yield from _sources(expr.body)
        yield from _sources(expr.orelse)
    elif isinstance(expr, ast.BoolOp):
        for value in expr.values:
            yield from _sources(value)
    else:
        yield expr


class _Event:
    def __init__(self, paths: set[Path], anchor: ast.stmt, from_body: bool = False, kills: bool = True) -> None:
        self.paths = paths
        self.anchor = anchor
        self.from_body = from_body
        self.kills = kills


def refuse_aliasing(function: ast.FunctionDef, types: AliasTypes) -> None:
    """Raise UnsupportedFeatureError where a change through one name would miss another that Python shares."""
    for call in ast.walk(function):
        if isinstance(call, ast.Call):
            _refuse_shared_arguments(call, types)
    blocks = _block_index(function)
    for event in _events(function, types):
        live = {path for path in event.paths if types.alias_kind(path)}
        if len(live) < 2:
            continue
        event.paths = live
        for stmt in _region(event, blocks, function):
            conflict = _conflict(stmt, event.paths, types)
            if conflict is not None:
                raise UnsupportedFeatureError(
                    f"line {getattr(conflict, 'lineno', stmt.lineno)}: {ast.unparse(conflict)} changes an object that "
                    f"line {event.anchor.lineno} gave a second name; C copies it, so the other name "
                    "would not see the change. Copy it explicitly or use one name"
                )


def _refuse_shared_arguments(call: ast.Call, types: AliasTypes) -> None:
    """Refuse a call passing one object in two argument positions when the callee changes either.

    The callee sees two C values: a pointer it changes through, and a header copied before the change.
    """
    by_pointer = types.mutating_positions(call)
    changed = types.changed_instances(call) | by_pointer
    if not changed:
        return
    given: list[tuple[int, ast.expr]] = list(enumerate(call.args))
    if isinstance(call.func, ast.Attribute):
        given.append((-1, call.func.value))
    reach: dict[int, set[Path]] = {}
    copied: set[int] = set()
    for position, arg in given:
        path = path_of(arg)
        if path is not None:
            reach[position] = {p for p in (path, *types.instance_fields(path)) if types.alias_kind(p)}
            if types.alias_kind(path) and position not in by_pointer:
                copied.add(position)
    for i, first in reach.items():
        for j, second in reach.items():
            if i != j and i in changed and j in copied and any(_overlap(a, b, types) for a in first for b in second):
                raise UnsupportedFeatureError(
                    f"line {call.lineno}: {ast.unparse(call)} passes one object twice, and the callee changes it; "
                    "C copies one of the two, which would not see the change. Pass it once"
                )


def _overlap(first: Path, second: Path, types: AliasTypes) -> bool:
    """Report whether one path may name a value inside, or equal to, the other's."""
    shorter = min(len(first), len(second))
    if first[:shorter] == second[:shorter]:
        return True
    split_first, split_second = types.instance_split(first), types.instance_split(second)
    if split_first is None or split_second is None or split_first[0] != split_second[0]:
        return False
    rest = min(len(split_first[1]), len(split_second[1]))
    return split_first[1][:rest] == split_second[1][:rest]


def _same(first: Path | None, second: Path, types: AliasTypes) -> bool:
    """Report whether two paths may name one container: equal, or one field of instances of one class.

    Instances are shared by pointer, so `a.items` and `b.items` are one list when `b = a`, and so are
    `bs[0].items` and the loop target's `p.items`. Which names share an instance is not tracked.
    """
    if first is None:
        return False
    if first == second:
        return True
    split = types.instance_split(first)
    return split is not None and split == types.instance_split(second)


def _alias_sources(expr: ast.expr, types: AliasTypes) -> Iterator[tuple[Path, ast.expr]]:
    """Yield (path, expr) for each value an expression may share with an existing name."""
    for source in _sources(expr):
        path = path_of(source)
        if path is not None:
            yield path, source


def _events(function: ast.FunctionDef, types: AliasTypes) -> Iterator[_Event]:
    for stmt in ast.walk(function):
        if not isinstance(stmt, ast.stmt) or stmt is function:
            continue
        for comp in _own_nodes(stmt):
            if isinstance(comp, (ast.ListComp, ast.SetComp, ast.DictComp)):
                elt = comp.value if isinstance(comp, ast.DictComp) else comp.elt
                for path, _ in _alias_sources(elt, types):
                    source = _comprehension_source(comp, path)
                    if source is not None and types.alias_kind(source):
                        raise UnsupportedFeatureError(
                            f"line {stmt.lineno}: {ast.unparse(comp)} collects existing lists or objects, "
                            "which C would copy; build new ones in it instead"
                        )
            if isinstance(comp, ast.Call) and types.call_captures(comp):
                sources = [p for arg in comp.args for p, _ in _alias_sources(arg, types)]
                if isinstance(comp.func, ast.Attribute) and (receiver := path_of(comp.func.value)) is not None:
                    sources.append(receiver)
                bound = _assigned_name(stmt, comp)
                if bound is not None:
                    sources.append((bound,))
                paths = {p for source in sources for p in (source, (*source, ELEMENT))}
                # A captured value may be stored in, or read from, a container field of another source.
                fields = [{p for p in types.instance_fields(source) if types.alias_kind(p)} for source in sources]
                reached = [
                    bool(group or types.alias_kind(source) or types.alias_kind((*source, ELEMENT)))
                    for source, group in zip(sources, fields)
                ]
                if sum(reached) >= 2:
                    paths |= set().union(*fields)
                yield _Event(paths, stmt, kills=False)
            if (
                isinstance(comp, ast.Call)
                and isinstance(comp.func, ast.Attribute)
                and comp.func.attr in ("append", "insert", "add")
                and (receiver := path_of(comp.func.value)) is not None
            ):
                for arg in comp.args[-1:]:
                    for path, _ in _alias_sources(arg, types):
                        yield _Event({(*receiver, ELEMENT), path}, stmt)
        if isinstance(stmt, (ast.Assign, ast.AnnAssign)) and stmt.value is not None:
            targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
            for target in targets:
                target_path = path_of(target)
                if target_path is None:
                    continue
                for path, _ in _alias_sources(stmt.value, types):
                    yield _Event({target_path, path}, stmt)
                for literal in _sources(stmt.value):
                    if isinstance(literal, (ast.List, ast.Set, ast.Tuple)):
                        elements = list(literal.elts)
                    elif isinstance(literal, ast.Dict):
                        elements = list(literal.values)
                    else:
                        continue
                    for element in elements:
                        for path, _ in _alias_sources(element, types):
                            yield _Event({(*target_path, ELEMENT), path}, stmt)
        elif isinstance(stmt, ast.For) and isinstance(stmt.target, ast.Name):
            container = path_of(stmt.iter)
            if container is not None:
                yield _Event({(stmt.target.id,), (*container, ELEMENT)}, stmt, from_body=True)


def _comprehension_source(comp: ast.AST, path: Path) -> Path | None:
    """Map a comprehension element's path to the value it reads; None if it reads a fresh iterable."""
    for generator in getattr(comp, "generators", []):
        if isinstance(generator.target, ast.Name) and generator.target.id == path[0]:
            source = path_of(generator.iter)
            return None if source is None else (*source, ELEMENT, *path[1:])
    return path


def _assigned_name(stmt: ast.stmt, call: ast.Call) -> str | None:
    """Return the name a statement binds to the call's result, if it binds one."""
    if isinstance(stmt, (ast.Assign, ast.AnnAssign)) and stmt.value is not None:
        targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
        if any(source is call for source in _sources(stmt.value)) and isinstance(targets[0], ast.Name):
            return targets[0].id
    return None


def _own_nodes(stmt: ast.stmt) -> Iterator[ast.AST]:
    """Yield the expression nodes of a statement, not those of statements nested in it."""
    for field, value in ast.iter_fields(stmt):
        if field in ("body", "orelse", "finalbody", "handlers"):
            continue
        for item in value if isinstance(value, list) else [value]:
            if isinstance(item, ast.AST):
                yield from ast.walk(item)


_Blocks = dict[int, tuple[ast.AST, list[ast.stmt], str]]


def _block_index(function: ast.FunctionDef) -> _Blocks:
    """Map id(stmt) to (owner, the block holding it, the owner's field name)."""
    index: _Blocks = {}
    for owner in ast.walk(function):
        for field in ("body", "orelse", "finalbody"):
            block = getattr(owner, field, None)
            if isinstance(block, list):
                for stmt in block:
                    if isinstance(stmt, ast.stmt):
                        index[id(stmt)] = (owner, block, field)
        if isinstance(owner, ast.Try):
            for handler in owner.handlers:
                for stmt in handler.body:
                    index[id(stmt)] = (owner, handler.body, "handlers")
    return index


def _region(event: _Event, blocks: _Blocks, function: ast.FunctionDef) -> Iterator[ast.stmt]:
    """Yield the statements that may run after the event while its names may still share an object."""
    roots = {path[0] for path in event.paths}

    def kills(stmt: ast.stmt) -> bool:
        if not event.kills or not isinstance(stmt, (ast.Assign, ast.AnnAssign)) or stmt.value is None:
            return False
        targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
        return any(isinstance(t, ast.Name) and t.id in roots for t in targets)

    def scan(block: list[ast.stmt], start: int, out: list[ast.stmt]) -> bool:
        for stmt in block[start:]:
            if kills(stmt):
                return True
            out.append(stmt)
        return False

    out: list[ast.stmt] = []
    current: ast.stmt = event.anchor
    if event.from_body:
        assert isinstance(current, ast.For)
        if scan(current.body, 0, out):
            yield from out
            return
    else:
        owner, block, _ = blocks[id(current)]
        if scan(block, block.index(current) + 1, out):
            yield from out
            return
    while id(current) in blocks:
        owner, block, field = blocks[id(current)]
        if isinstance(owner, (ast.For, ast.While)) and field == "body":
            if isinstance(owner, ast.While):
                out.append(ast.Expr(owner.test, lineno=owner.lineno, col_offset=owner.col_offset))
            scan(owner.body, 0, out)
        if isinstance(owner, ast.Try) and field in ("body", "orelse", "handlers"):
            for handler in owner.handlers:
                out.extend(handler.body)
            out.extend(owner.orelse)
            out.extend(owner.finalbody)
        if owner is function or not isinstance(owner, ast.stmt):
            break
        _, outer, _ = blocks[id(owner)]
        if scan(outer, outer.index(owner) + 1, out):
            break
        current = owner
    yield from out


def _conflict(stmt: ast.stmt, paths: set[Path], types: AliasTypes) -> ast.AST | None:
    """Return the node in stmt that changes one of the paths in a way a C copy would not share."""
    for node in ast.walk(stmt):
        for path in paths:
            if _changes(node, path, types):
                return node
    return None


def _changes(node: ast.AST, path: Path, types: AliasTypes) -> bool:
    kind = types.alias_kind(path)
    if kind is None:
        return False
    struct = kind == "struct"

    def touches(other: Path | None) -> bool:
        return other is not None and (other[: len(path)] == path or path[: len(other)] == other)

    def holds(instance: Path | None) -> bool:
        if instance is None:
            return False
        if len(instance) < len(path) and path[: len(instance)] == instance:
            return True
        # Another name for an instance that reaches this path's field.
        split, owner = types.instance_split(path), types.instance_class(instance)
        return split is not None and owner is not None and types.class_reaches(owner, split[0])

    if isinstance(node, ast.Call):
        changed = types.changed_instances(node)
        if not struct and isinstance(node.func, ast.Attribute) and -1 in changed and holds(path_of(node.func.value)):
            return True
        if not struct and any(holds(path_of(node.args[i])) for i in changed if 0 <= i < len(node.args)):
            return True
        if isinstance(node.func, ast.Attribute):
            receiver = path_of(node.func.value)
            if receiver is not None:
                if (
                    struct
                    and touches(receiver)
                    and types.alias_kind(receiver) == "struct"
                    and types.mutates_receiver(node)
                ):
                    return True
                if not struct and _same(receiver, path, types) and node.func.attr in _RESIZING:
                    return True
                if path[-1:] == (ELEMENT,) and _same(receiver, path[:-1], types) and node.func.attr in _SHRINKING:
                    return True
        for position in types.mutating_positions(node):
            if position < len(node.args):
                argument = path_of(node.args[position])
                if (struct and touches(argument)) or (not struct and _same(argument, path, types)):
                    return True
        return False
    targets: list[ast.expr] = []
    if isinstance(node, ast.Assign):
        targets = node.targets
    elif isinstance(node, (ast.AugAssign, ast.AnnAssign)):
        targets = [node.target]
    for target in targets:
        stored = path_of(target)
        if stored is None:
            continue
        if isinstance(node, ast.AugAssign) and _same(stored, path, types) and not struct:
            return True
        if struct and len(stored) > len(path) and stored[: len(path)] == path:
            return True
        if kind in ("map", "set") and isinstance(target, ast.Subscript) and _same(stored, (*path, ELEMENT), types):
            return True
    return False
