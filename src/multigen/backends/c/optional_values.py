"""Translate `T | None`, where T is int, float, bool, str or a container, for the C backend.

A C int has no value for None, so `int | None` is held as an instance of a small generated class,
`mgen_opt_int`, and None is NULL. References, fields, containers and the cycle collector then treat
it as they treat `C | None`. A tagged struct would need no allocation, but it would need its own case
in each of those places, and a `str` in it would need an owner.

Three steps:

- `declare` replaces the annotations by the generated classes, and adds the classes to the module.
- `mark_module` marks each read of a name that a test such as `x is not None` has shown to hold a value.
- `OptionalValues` rewrites each statement before its conversion: it wraps a value stored in an optional
  slot, and reads the value where one is needed. None there raises TypeError where Python does. Where
  Python would store or pass None against an annotation, the program stops with a message.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Iterable
from contextlib import ExitStack
from typing import TYPE_CHECKING, Any

from ..converter_utils import escape_string_for_c_family
from ..errors import UnsupportedFeatureError
from .call_arguments import SPREAD
from .chained_comparisons import Once
from .exception_classes import BUILTIN, EXIT
from .inheritance import UP, cast
from .match_statements import ANY, MAPPING, SEQUENCE
from .module_state import ENUM_PREFIX
from .named_expressions import assigned_names
from .tuple_values import (
    FIELD,
    ITEM,
    MATCHES,
    REPR,
    REST,
    UNPACK,
    Substitute,
    TupleTypes,
    called,
    enumerate_arguments,
    is_items,
    is_tuple_helper,
    listed,
    parts_of,
    position,
    star_of,
)

if TYPE_CHECKING:
    from .converter import MultiGenPythonToCConverter

PREFIX = "mgen_opt_"
VALUE = "mgen_value"
_SCALARS = {"int": "int", "float": "double", "bool": "bool", "str": "char*"}
_CONTAINERS = ("list", "dict", "set")
_HELPERS = ("truth", "text", "equals", "same", "or")

# Python source, translated with the program; only the helpers it uses are kept.
_CLASS = """
class {name}:
    def __init__(self, mgen_value: {type}) -> None:
        self.mgen_value: {type} = mgen_value

def mgen_truth_{tag}(x: {name}) -> bool:
    return x is not None and {truth}

def mgen_text_{tag}(x: {name}) -> str:
    return "None" if x is None else {text}
"""
_SCALAR_HELPERS = """
def mgen_equals_{tag}(x: {name}, y: {type}) -> bool:
    return x is not None and x.mgen_value == y

def mgen_same_{tag}(x: {name}, y: {name}) -> bool:
    if x is None or y is None:
        return x is None and y is None
    return x.mgen_value == y.mgen_value

def mgen_or_{tag}(x: {name}, y: {type}) -> {type}:
    return x.mgen_value if x is not None and {truth} else y
"""


def is_none(expr: ast.expr | None) -> bool:
    """Report whether an expression is the constant None."""
    return isinstance(expr, ast.Constant) and expr.value is None


def is_helper(name: str) -> bool:
    """Report whether a function is one of the generated helpers."""
    return any(name.startswith(f"mgen_{kind}_") for kind in _HELPERS) or is_tuple_helper(name)


def class_for(annotation: ast.expr) -> str | None:
    """Return the name of the class that holds `annotation | None`, or None if the type is not supported."""
    if isinstance(annotation, ast.Name):
        return f"{PREFIX}{annotation.id}" if annotation.id in _SCALARS else None
    named = annotation.value if isinstance(annotation, ast.Subscript) else None
    if isinstance(named, ast.Name) and named.id in _CONTAINERS:
        return PREFIX + re.sub(r"\W+", "_", ast.unparse(annotation)).strip("_")
    return None


def dict_values(tree: ast.Module) -> list[ast.expr]:
    """Return the value types of the annotated dicts, if the program calls `get` without a default."""
    if not any(
        isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute) and n.func.attr == "get" and len(n.args) == 1
        for n in ast.walk(tree)
    ):
        return []
    return [
        n.slice.elts[1]
        for n in ast.walk(tree)
        if isinstance(n, ast.Subscript)
        and isinstance(n.value, ast.Name)
        and n.value.id == "dict"
        and isinstance(n.slice, ast.Tuple)
        and len(n.slice.elts) == 2
    ]


def declare(tree: ast.Module, types: dict[str, ast.expr]) -> None:
    """Add the class and helpers of each optional type to the module, after the program's own definitions."""
    for name, annotation in types.items():
        python_type, tag = ast.unparse(annotation), name.removeprefix(PREFIX)
        scalar = python_type in _SCALARS
        truth = {"str": 'x.mgen_value != ""', "bool": "x.mgen_value"}.get(
            python_type, "x.mgen_value != 0" if scalar else "len(x.mgen_value) != 0"
        )
        if python_type == "float":
            truth = "x.mgen_value != 0.0"
        source = (_CLASS + (_SCALAR_HELPERS if scalar else "")).format(
            name=name,
            tag=tag,
            type=python_type,
            truth=truth,
            text="x.mgen_value" if python_type == "str" else "str(x.mgen_value)",
        )
        made = ast.parse(source).body
        for stmt in made:
            for node in ast.walk(stmt):
                if hasattr(node, "lineno"):
                    node.lineno = node.end_lineno = 1  # type: ignore[attr-defined]
                if isinstance(node, ast.Attribute):
                    setattr(node, "known", True)  # noqa: B010  # Each helper tests for None first.
        tree.body[:0] = made[:1]  # First: other classes may have such fields.
        tree.body.extend(made[1:])


def readable(message: str, tuples: TupleTypes) -> str:
    """Return a diagnostic in the program's terms, without the generated names."""
    message = tuples.readable(message)
    while match := re.search(rf"\b{PREFIX}\w+\((?!\))", message):
        depth, end = 1, match.end()
        while end < len(message) and depth:
            depth += {"(": 1, ")": -1}.get(message[end], 0)
            end += 1
        message = message[: match.start()] + message[match.end() : end - 1] + message[end:]
    message = message.replace(f".{VALUE}", "")
    return re.sub(rf"\b{PREFIX}(\w+?)\b\*?", r"\1 | None", message)


# Which names hold a value


def _facts(test: ast.expr) -> tuple[set[str], set[str]]:
    """Return the names that are not None if the test is true, and if it is false."""
    if isinstance(test, ast.NamedExpr):
        return _facts(test.target)
    if isinstance(test, ast.Name):
        return {test.id}, set()
    if isinstance(test, ast.Call) and called(test) == MATCHES:
        return {n.id for n in test.args[:1] if isinstance(n, ast.Name)}, set()
    if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
        true, false = _facts(test.operand)
        return false, true
    if isinstance(test, ast.BoolOp):
        which = 0 if isinstance(test.op, ast.And) else 1
        shown: set[str] = set()
        for value in test.values:
            shown = (shown - assigned_names([value])) | _facts(value)[which]
        return (shown, set()) if which == 0 else (set(), shown)
    if isinstance(test, ast.Compare) and len(test.ops) == 1:
        sides = [test.left, test.comparators[0]]
        sides = [side.target if isinstance(side, ast.NamedExpr) else side for side in sides]
        names = {side.id for side in sides if isinstance(side, ast.Name)}
        if any(map(is_none, sides)):
            if isinstance(test.ops[0], (ast.IsNot, ast.NotEq)):
                return names, set()
            if isinstance(test.ops[0], (ast.Is, ast.Eq)):
                return set(), names
    return set(), set()


def _mark(node: ast.AST, known: set[str]) -> None:
    """Mark the reads of names in `known`, and of those the expression itself tests first."""
    if isinstance(node, ast.Name):
        if node.id in known and isinstance(node.ctx, ast.Load):
            setattr(node, "known", True)  # noqa: B010
    elif isinstance(node, ast.BoolOp):
        if isinstance(node, Once):
            _mark(node.bound, known)
        for value in node.values:
            _mark(value, known)
            known = (known - assigned_names([value])) | _facts(value)[0 if isinstance(node.op, ast.And) else 1]
    elif isinstance(node, ast.IfExp):
        true, false = _facts(node.test)
        _mark(node.test, known)
        known = known - assigned_names([node.test])
        _mark(node.body, known | true)
        _mark(node.orelse, known | false)
    elif isinstance(node, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
        for generator in node.generators:
            _mark(generator.iter, known)
            known = known - _stored([generator.target])
            for test in generator.ifs:
                _mark(test, known)
                known = known | _facts(test)[0]
        for part in [node.key, node.value] if isinstance(node, ast.DictComp) else [node.elt]:
            _mark(part, known)
    else:
        for child in ast.iter_child_nodes(node):
            _mark(child, known)


def _stored(nodes: Iterable[ast.AST]) -> set[str]:
    return {
        n.id for node in nodes for n in ast.walk(node) if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load)
    }


def _holds_value(expr: ast.expr | None) -> bool:
    """Report whether a marked expression cannot yield None."""
    if isinstance(expr, ast.Constant):
        return expr.value is not None
    if isinstance(expr, (ast.Name, ast.Call)):
        return getattr(expr, "known", False)
    if isinstance(expr, ast.NamedExpr):
        return _holds_value(expr.value)
    if isinstance(expr, ast.IfExp):
        return _holds_value(expr.body) and _holds_value(expr.orelse)
    if isinstance(expr, ast.BoolOp):
        return _holds_value(expr.values[-1]) and (isinstance(expr.op, ast.Or) or all(map(_holds_value, expr.values)))
    literals = (ast.List, ast.Dict, ast.Set, ast.ListComp, ast.SetComp, ast.DictComp, ast.JoinedStr)
    return isinstance(expr, (ast.BinOp, ast.UnaryOp, ast.Compare, *literals))


def _call_len(expr: ast.expr) -> ast.expr:
    return ast.Call(ast.Name("len", ast.Load()), [expr], [])


def _text_of(expr: ast.expr) -> ast.expr:
    return ast.copy_location(ast.Call(ast.Name("str", ast.Load()), [expr], []), expr)


def _shown_type(c_type: str) -> str:
    return _PYTHON_NAMES.get(c_type, c_type.rstrip("*").removeprefix(ENUM_PREFIX))


def parameters_by_c_name(tree: ast.Module) -> dict[str, tuple[ast.FunctionDef, list[str]]]:
    """Return the functions of a module by the names they have in C, each with its parameters after self."""
    found = {}
    for stmt in tree.body:
        if isinstance(stmt, ast.FunctionDef):
            found[stmt.name] = (stmt, [a.arg for a in stmt.args.args])
        elif isinstance(stmt, ast.ClassDef):
            for method in stmt.body:
                if isinstance(method, ast.FunctionDef):
                    name = "new" if method.name == "__init__" else method.name
                    found[f"{stmt.name}_{name}"] = (method, [a.arg for a in method.args.args[1:]])
    return found


def _reads_value_only(
    functions: dict[str, tuple[ast.FunctionDef, list[str]]],
    function: tuple[ast.FunctionDef, list[str]],
    at: int,
    as_text: bool,
    seen: set[tuple[int, int]],
) -> bool:
    """Report whether a parameter is only used where an Enum member and its value give the same result."""
    node, names = function
    if (id(node), at) in seen:
        return True
    seen.add((id(node), at))
    if at >= len(names):
        return False
    allowed: set[int] = set()

    def test(expr: ast.expr) -> None:
        if isinstance(expr, ast.BoolOp):
            for value in expr.values:
                test(value)
        allowed.add(id(expr))

    for sub in ast.walk(node):
        if isinstance(sub, ast.BinOp) and not (isinstance(sub.op, ast.Mod) and isinstance(sub.left, ast.Constant)):
            allowed |= {id(sub.left), id(sub.right)}
        elif isinstance(sub, ast.Compare) and not any(isinstance(op, (ast.Is, ast.IsNot)) for op in sub.ops):
            allowed |= {id(sub.left), *map(id, sub.comparators)}
        elif isinstance(sub, ast.UnaryOp):
            test(sub.operand)
        elif isinstance(sub, (ast.If, ast.While, ast.IfExp, ast.Assert)):
            test(sub.test)
        elif isinstance(sub, ast.comprehension):
            allowed.add(id(sub.iter))
            for condition in sub.ifs:
                test(condition)
        elif isinstance(sub, ast.For):
            allowed.add(id(sub.iter))
        elif isinstance(sub, ast.Subscript) and isinstance(sub.ctx, ast.Load):
            allowed |= {id(sub.value), id(sub.slice)}
        elif isinstance(sub, ast.Slice):
            allowed |= {id(sub.lower), id(sub.upper), id(sub.step)}
        elif isinstance(sub, ast.AugAssign):
            allowed |= {id(sub.target), id(sub.value)}
        elif isinstance(sub, ast.FormattedValue) and as_text and sub.conversion == -1:
            allowed.add(id(sub.value))
        elif isinstance(sub, ast.Attribute):
            allowed.add(id(sub.value))
        elif isinstance(sub, ast.Call):
            name = called(sub)
            if (
                name in ("print", "str", EXIT)
                and as_text
                or name in ("range", "int", "float", "bool", "abs", "len", "ord", "chr")
            ):
                allowed |= set(map(id, sub.args))
            elif isinstance(sub.func, ast.Attribute) and sub.func.attr in ("get", "startswith", "endswith", "find"):
                allowed |= set(map(id, sub.args[:1]))
            elif name in functions and not sub.keywords:
                for i, arg in enumerate(sub.args):
                    if isinstance(arg, ast.Name) and arg.id == names[at]:
                        if _reads_value_only(functions, functions[name], i, as_text, seen):
                            allowed.add(id(arg))
    return all(
        id(n) in allowed or isinstance(n.ctx, ast.Store)
        for n in ast.walk(node)
        if isinstance(n, ast.Name) and n.id == names[at]
    )


def mark_module(tree: ast.Module) -> None:
    """Mark the reads in every function that cannot be None."""
    defined = {stmt.name for stmt in tree.body if isinstance(stmt, (ast.FunctionDef, ast.ClassDef))}
    for node in ast.walk(tree):
        if isinstance(node, ast.Call) and isinstance(node.func, ast.Name):
            if node.func.id in {"set", "int", "float", "str", "len", "sorted"} - defined:
                setattr(node, "known", True)  # noqa: B010
    for node in ast.walk(tree):
        if isinstance(node, ast.FunctionDef):
            mark_known(node.body)


def mark_known(stmts: list[ast.stmt], known: set[str] | None = None) -> set[str] | None:
    """Mark the reads that cannot be None; return the names known after the block, or None if it never ends."""
    known = set(known or ())
    for stmt in stmts:
        known -= assigned_names(e for e in ast.iter_child_nodes(stmt) if isinstance(e, ast.expr))
        after = _mark_statement(stmt, known)
        if after is None:
            return None
        known = after
    return known


def _join(*ends: set[str] | None) -> set[str] | None:
    reached = [end for end in ends if end is not None]
    return set.intersection(*reached) if reached else None


def _mark_statement(stmt: ast.stmt, known: set[str]) -> set[str] | None:
    if isinstance(stmt, ast.If):
        _mark(stmt.test, known)
        true, false = _facts(stmt.test)
        return _join(mark_known(stmt.body, known | true), mark_known(stmt.orelse, known | false))
    if isinstance(stmt, ast.While):
        known = known - _stored(stmt.body)
        _mark(stmt.test, known)
        true, false = _facts(stmt.test)
        mark_known(stmt.body, known | true)
        mark_known(stmt.orelse, known | false)
        # A break leaves without the test being false.
        leaves = stmt.orelse or any(isinstance(n, ast.Break) for n in ast.walk(stmt))
        return known - _stored(stmt.orelse) if leaves else known | false
    if isinstance(stmt, ast.For):
        _mark(stmt.iter, known)
        known = known - _stored([stmt.target, *stmt.body])
        mark_known(stmt.body, known)
        mark_known(stmt.orelse, known)
        return known - _stored(stmt.orelse)
    if isinstance(stmt, ast.Try):
        interrupted = known - _stored(stmt.body)
        tried = mark_known([*stmt.body, *stmt.orelse], known)
        ends = [mark_known(handler.body, interrupted) for handler in stmt.handlers]
        mark_known(stmt.finalbody, known - _stored([stmt]))
        end = _join(tried, *ends)
        return None if end is None else end - _stored(stmt.finalbody)
    if isinstance(stmt, ast.With):
        for item in stmt.items:
            _mark(item.context_expr, known)
        return mark_known(stmt.body, known - _stored(i.optional_vars for i in stmt.items if i.optional_vars))
    _mark(stmt, known)
    if isinstance(stmt, (ast.Return, ast.Raise, ast.Break, ast.Continue)):
        return None
    if isinstance(stmt, ast.Assert):
        return known | _facts(stmt.test)[0]
    if isinstance(stmt, ast.AugAssign):
        return known | _stored([stmt.target])
    stored = _stored([stmt])
    if isinstance(stmt, (ast.Assign, ast.AnnAssign)) and _holds_value(stmt.value):
        targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
        return (known - stored) | {target.id for target in targets if isinstance(target, ast.Name)}
    return known - stored


# Wrapping and reading values

_PYTHON_NAMES = {"int": "int", "double": "float", "bool": "bool", "char*": "str"}
_ARITHMETIC = {
    ast.Add: "+",
    ast.Sub: "-",
    ast.Mult: "*",
    ast.Div: "/",
    ast.FloorDiv: "//",
    ast.Mod: "%",
    ast.Pow: "** or pow()",
    ast.LShift: "<<",
    ast.RShift: ">>",
    ast.BitAnd: "&",
    ast.BitOr: "|",
    ast.BitXor: "^",
}
_ORDERINGS = {ast.Lt: "<", ast.LtE: "<=", ast.Gt: ">", ast.GtE: ">="}
_UNARY = {ast.USub: "-", ast.UAdd: "+", ast.Invert: "~"}


class OptionalValues:
    """Rewrites a function's statements so that the converter sees only plain values and class instances."""

    def __init__(self, converter: MultiGenPythonToCConverter, types: dict[str, ast.expr], tuples: TupleTypes) -> None:
        self._converter = converter
        self._types = types
        self._classes = set(types)
        self._tuples = tuples
        self._names = 0

    # Types

    def _type(self, expr: ast.expr) -> str:
        try:
            return self._converter._known_type(expr) or ""
        except UnsupportedFeatureError:
            return ""

    def is_optional(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to one of the generated classes."""
        return c_type.endswith("*") and c_type[:-1] in self._classes

    def holds(self, slot: str, c_type: str) -> bool:
        """Report whether a slot's type is the optional type that holds c_type."""
        annotation = self._types.get(slot[:-1]) if self.is_optional(slot) else None
        return annotation is not None and self._converter._annotation_c_type(annotation) == c_type

    def is_tuple(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to a tuple."""
        return c_type.endswith("*") and c_type[:-1] in self._tuples.elements

    def is_row(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to a tuple, plain or named, whose elements are read by position."""
        return self._converter.is_row(c_type)

    def fields(self, c_type: str) -> list[str]:
        """Return the C types of a tuple's elements."""
        return list(self._converter.defined_structs[c_type[:-1]]["attributes"].values())

    def _temporary(self, kind: str) -> str:
        self._names += 1
        return f"__mgen_{kind}_{self._names}"

    def _held(self, slot: str) -> str:
        return str(self._converter.defined_structs[slot[:-1]]["attributes"][VALUE])

    def _held_or_none(self, name: str) -> str:
        return self._held(f"{name}*") if name in self._converter.defined_structs else ""

    def _slot_for(self, c_type: str) -> str:
        """Return the optional type that holds c_type or None, else ''."""
        if self.is_optional(c_type):
            return c_type
        structs = self._converter.defined_structs
        return next((f"{n}*" for n in sorted(self._classes) if n in structs and self._held(f"{n}*") == c_type), "")

    def _helper(self, kind: str, slot: str, *args: ast.expr) -> ast.expr:
        name = f"mgen_{kind}_{slot[:-1].removeprefix(PREFIX)}"
        if name not in self._converter.function_return_types:
            raise UnsupportedFeatureError(
                f"{ast.unparse(args[0])} may be None here; test it with `is not None` and use the value"
            )
        return ast.copy_location(ast.Call(ast.Name(name, ast.Load()), list(args), []), args[0])

    # Members of an Enum that are ints or strings

    def is_member(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to a member of an IntEnum, StrEnum, (int, Enum) or (str, Enum)."""
        return c_type.endswith("*") and c_type[:-1] in self._converter._valued

    def _plain_type(self, c_type: str) -> str:
        """Return the type of the value that is needed of an expression of type c_type."""
        if self.is_member(c_type):
            return str(self._converter.defined_structs[c_type[:-1]]["attributes"]["value"])
        return self._held(c_type) if self.is_optional(c_type) else c_type

    def _keeps_kind(self, expr: ast.expr, made: ast.expr, slot: str) -> None:
        """Refuse to store a member as an int or str, whose repr() differs, or another value as a member."""
        held = self._type(made)
        shown = _shown_type(slot), _shown_type(held)
        if self.is_member(held) and slot != held and not is_none(made):
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} is stored as {shown[0]}, which would lose that it is a member of {shown[1]}: "
                f"use {ast.unparse(expr)}.value"
                if slot in _PYTHON_NAMES
                else f"{ast.unparse(expr)} is stored as {shown[0]}, but it is a member of {shown[1]}"
            )
        if self.is_member(slot) and held in _PYTHON_NAMES:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is stored as a {shown[0]}: use {shown[0]}(value)")

    def _member_truth(self, made: ast.expr) -> ast.expr:
        value = self._value(made, None)
        if not self._converter._may_be_none(made):
            return value
        zero = ast.Constant("" if self._type(value) == "char*" else 0)
        return self._unless_none(made, ast.Compare(value, [ast.NotEq()], [zero]))

    def _unless_none(self, made: ast.expr, test: ast.expr) -> ast.expr:
        """Return `made is not None and test`."""
        if self._converter._has_effects(made) or any(isinstance(n, ast.Call) for n in ast.walk(made)):
            raise UnsupportedFeatureError(f"{ast.unparse(made)} may be None here: bind it to a variable first")
        some = ast.Compare(made, [ast.IsNot()], [ast.Constant(None)])
        return ast.fix_missing_locations(ast.copy_location(ast.BoolOp(ast.And(), [some, test]), made))

    def _member_values(self, source: ast.expr) -> ast.expr:
        """Return the values of a container's members, for sum(), any(), all() and join(); any other value as it is."""
        if not self.is_member(self._key(self._type(source))):
            return source
        name = self._temporary("item")
        read = ast.Attribute(ast.Name(name, ast.Load()), "value", ast.Load())
        made = ast.ListComp(read, [ast.comprehension(ast.Name(name, ast.Store()), source, [], 0)])
        return self.expression(ast.fix_missing_locations(ast.copy_location(made, source)))

    def _searched(self, expr: ast.List | ast.Set, kind: str) -> ast.expr:
        """Rewrite a display that is searched for a value of type `kind`: members of another type become their values."""
        made = [self.expression(e) for e in expr.elts]
        kinds = {kind, *map(self._type, made)}
        if not any(map(self.is_member, kinds)):
            return self.fit(expr, self._list_of(kind)) if isinstance(expr, ast.List) and made else self.expression(expr)
        new = copy.copy(expr)
        new.elts = made if len(kinds) == 1 else [self._value(e, None) for e in made]
        return new

    def _compare_members(self, expr: ast.Compare, left: ast.expr, right: ast.expr) -> ast.expr:
        """Compare values of which one is a member, or look for or in one."""
        op, new = expr.ops[0], copy.copy(expr)
        kinds = [self._type(left), self._type(right)]
        same = kinds[0] == kinds[1]
        if isinstance(op, (ast.In, ast.NotIn)):
            element = self._key(kinds[1])
            if self.is_member(element) and element != kinds[0]:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)} looks for a {_shown_type(kinds[0])} among members of {_shown_type(element)}"
                )
            new.left = left if element == kinds[0] else self._value(left, None)
            new.comparators = [self._value(right, None)]
            return new
        if isinstance(op, (ast.Is, ast.IsNot)) or (same and isinstance(op, (ast.Eq, ast.NotEq))):
            if not same:
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares values of two types by identity; use ==")
            new.left, new.comparators = left, [right]
            return new
        if any(self._plain_type(kind) not in _PYTHON_NAMES for kind in kinds) or any(map(self.is_optional, kinds)):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares values of two types")
        new.left, new.comparators = self._value(left, None), [self._value(right, None)]
        if isinstance(op, (ast.Eq, ast.NotEq)):
            for side, kind in zip((left, right), kinds):
                if self.is_member(kind) and self._converter._may_be_none(side):
                    new.ops = [ast.Eq()]
                    equal = self._unless_none(side, new)
                    return equal if isinstance(op, ast.Eq) else ast.copy_location(ast.UnaryOp(ast.Not(), equal), expr)
        return new

    def _takes_member(self, name: str, at: int, arg: ast.expr) -> bool:
        """Report whether a function reads its int or str parameter only in ways that do not show a member's kind."""
        function = self._converter._functions.get(name)
        kind = self._type(arg)
        if function is None or not self.is_member(kind):
            return False
        as_text = self._converter._valued[kind[:-1]][1]
        slots = self._converter._param_types.get(name, [])
        return (
            at < len(slots)
            and slots[at] == self._plain_type(kind)
            and _reads_value_only(self._converter._functions, function, at, as_text, set())
        )

    # Statements

    def statement(self, stmt: ast.stmt) -> ast.stmt:
        """Return the statement with the expressions of its first line rewritten; a body follows on its own turn."""
        if getattr(stmt, "rewritten", False):
            return stmt
        if (called_store := self._converter._class_operators.statement(stmt)) is not None:
            return self.statement(called_store)
        new: Any = copy.copy(stmt)
        new.rewritten = True
        if isinstance(stmt, (ast.If, ast.While, ast.Assert)):
            new.test = self.truth(stmt.test)
        elif isinstance(stmt, ast.For):
            if is_items(stmt.iter) and isinstance(stmt.target, ast.Tuple):
                new.iter = copy.copy(stmt.iter)
                new.iter.func = copy.copy(new.iter.func)
                new.iter.func.value = self._attribute_owner(new.iter.func)
            else:
                new.iter = self._iterable(stmt.iter)
        elif isinstance(stmt, ast.AnnAssign):
            new.target = self._target(stmt.target)
            if stmt.value is not None:
                new.value = self.fit(stmt.value, self._converter._annotation_c_type(stmt.annotation))
        elif isinstance(stmt, ast.Assign) and len(stmt.targets) == 1:
            new.targets = [self._target(stmt.targets[0])]
            target = new.targets[0]
            # A name without a declaration takes its type from the value; the type engine only guesses it.
            declared = self._converter.variable_context
            slot = declared.get(target.id, "") if isinstance(target, ast.Name) else self._type(self._loaded(target))
            new.value = self.fit(stmt.value, slot)
        elif isinstance(stmt, ast.AugAssign):
            return self._augmented(stmt, new)
        elif isinstance(stmt, ast.Return) and stmt.value is not None:
            name = self._converter.current_function or ""
            new.value = self.fit(stmt.value, self._converter.function_return_types.get(name, ""))
        elif isinstance(stmt, ast.Expr):
            if isinstance(stmt.value, ast.Yield) and stmt.value.value is not None:
                made = getattr(self._converter, "_current_gen_vec_type", "")
                new.value = copy.copy(stmt.value)
                new.value.value = self.fit(stmt.value.value, self._element(made))
            else:
                new.value = self.expression(stmt.value)
        elif isinstance(stmt, ast.Raise) and isinstance(stmt.exc, ast.Call) and called(stmt.exc) == EXIT:
            new.exc = copy.copy(stmt.exc)
            new.exc.args = [self._exit_argument(a) for a in stmt.exc.args]
        elif isinstance(stmt, ast.Raise) and stmt.exc is not None:
            new.exc = self.expression(self._message_as_text(stmt.exc))
        elif isinstance(stmt, ast.With):
            new.items = [copy.copy(item) for item in stmt.items]
            for item in new.items:
                item.context_expr = self.expression(item.context_expr)
        return new  # type: ignore[no-any-return]

    def _message_as_text(self, exc: ast.expr) -> ast.expr:
        """Make `ValueError(x)` `ValueError(str(x))` unless x is a str; KeyError shows a repr instead."""
        if not isinstance(exc, ast.Call) or len(exc.args) != 1 or called(exc) not in BUILTIN - {"KeyError"}:
            return exc
        if isinstance(exc.args[0], (ast.Constant, ast.JoinedStr)) or self._type(exc.args[0]) == "char*":
            return exc
        new = copy.copy(exc)
        new.args = [ast.copy_location(ast.Call(ast.Name("str", ast.Load()), exc.args, []), exc)]
        return ast.fix_missing_locations(new)

    def _exit_argument(self, expr: ast.expr) -> ast.expr:
        """Rewrite the argument of SystemExit; None ends the program with status 0."""
        made = self.expression(expr)
        if self.is_member(kind := self._type(made)) and not self._converter._valued[kind[:-1]][1]:
            if self._plain_type(kind) == "char*":
                return self.expression(_text_of(expr))
            raise UnsupportedFeatureError(f"exit with {ast.unparse(expr)}: use {ast.unparse(expr)}.value")
        return self._value(made, 'mgen_exit_text("", 0)')

    @staticmethod
    def _loaded(target: ast.expr) -> ast.expr:
        loaded = copy.copy(target)
        if isinstance(loaded, (ast.Name, ast.Attribute, ast.Subscript)):
            loaded.ctx = ast.Load()
        return loaded

    def _target(self, target: ast.expr) -> ast.expr:
        """Rewrite the path to a stored value; the slot itself keeps its type."""
        new = copy.copy(target)
        if isinstance(new, ast.Attribute):
            new.value = self.expression(new.value)
        elif isinstance(new, ast.Subscript):
            new.value = self._checked(new.value, "'NoneType' object does not support item assignment")
            held = self._type(new.value)
            if self.is_member(self._type(new.slice)) and held.startswith("map_"):
                new.slice = self.fit(new.slice, self._key(held))
            else:
                new.slice = self._fit_key(new.slice, held)
        return new

    def _augmented(self, stmt: ast.AugAssign, new: ast.AugAssign) -> ast.stmt:
        target = self._loaded(self._target(stmt.target))
        slot = self._type(target)
        if self.is_member(slot):
            raise UnsupportedFeatureError(
                f"{ast.unparse(stmt)}: {ast.unparse(target)} would no longer be a member of {_shown_type(slot)}; "
                "bind the result to another variable"
            )
        if not self.is_optional(slot):
            new.target = self._target(stmt.target)  # type: ignore[assignment]
            if isinstance(stmt.op, ast.Add) and "_" in slot:
                new.value = (
                    self.fit(stmt.value, slot) if self._takes_type(stmt.value, slot) else self._iterable(stmt.value)
                )
            elif isinstance(stmt.op, ast.BitOr) and slot.startswith("map_"):
                new.value = self.fit(stmt.value, slot)
            else:
                new.value = self._operand(stmt.value, self._operator_text(stmt.op, slot, "NoneType", "="))
            return new
        if self._held(slot) not in _PYTHON_NAMES or self._converter._has_effects(target):
            raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: bind the value to a variable first")
        target = copy.copy(target)
        if getattr(stmt.target, "known", False):
            setattr(target, "known", True)  # noqa: B010
        result = ast.copy_location(ast.BinOp(target, stmt.op, stmt.value), stmt)
        store = ast.copy_location(
            ast.Assign([self._target(stmt.target)], self._wrap(self._binary(result, "="), slot)), stmt
        )
        setattr(store, "rewritten", True)  # noqa: B010
        return store

    # Expressions

    def fit(self, expr: ast.expr, slot: str) -> ast.expr:
        """Rewrite a value for a slot of C type `slot`; '' leaves the type to the value."""
        made = self._fitted(expr, slot)
        if slot and self._converter._valued:
            self._keeps_kind(expr, made, slot)
        return self._as_base(made, slot)

    def _as_base(self, made: ast.expr, slot: str) -> ast.expr:
        """Cast an instance of a subclass to the class of a slot."""
        hierarchy = self._converter._hierarchy
        if slot.endswith("*") and hierarchy.related(slot[:-1]) and hierarchy.extends(self._type(made)[:-1], slot[:-1]):
            return cast(UP, slot[:-1], made)
        return made

    def _fitted(self, expr: ast.expr, slot: str) -> ast.expr:
        if is_none(expr) or not slot:
            return self.expression(expr)
        if self.is_optional(slot):
            if isinstance(expr, ast.Name) and self._type(expr) == slot:
                return expr
            if isinstance(expr, ast.IfExp):
                return self._conditional(expr, slot)
            if isinstance(expr, (ast.List, ast.Dict, ast.Set, ast.ListComp, ast.SetComp, ast.DictComp)):
                return self._wrap(self.fit(expr, self._held(slot)), slot)
            return self._wrap(self.expression(expr), slot)
        if isinstance(expr, ast.Tuple) and self.is_tuple(slot):
            return self._build(expr, slot)
        from .converter import _empty_call

        new: Any = copy.copy(expr)
        element, key = self._element(slot), self._key(slot)
        if element and (isinstance(expr, (ast.List, ast.Set, ast.Dict)) or _empty_call(expr)):
            new.c_type = slot
        if element and _empty_call(expr):
            return new  # type: ignore[no-any-return]
        if element and isinstance(expr, (ast.List, ast.Set)):
            new.elts = [self.fit(item, element) for item in expr.elts]
            return new  # type: ignore[no-any-return]
        if element and isinstance(expr, ast.Dict):
            new.keys = [k and self.fit(k, key) for k in expr.keys]
            new.values = [self.fit(v, element) for v in expr.values]
            return new  # type: ignore[no-any-return]
        if element and isinstance(expr, (ast.ListComp, ast.SetComp, ast.DictComp)):
            return self._comprehension(expr, element)
        if isinstance(expr, ast.IfExp):
            return self._conditional(expr, slot)
        made = self.expression(expr)
        return made if self.is_member(self._type(made)) else self._value(made, None)

    def _takes_type(self, expr: ast.expr, slot: str) -> bool:
        """Report whether a literal takes its type from the container it is compared with, sought in or added to."""
        from .converter import _empty_kind, _literal_kind

        kind = _literal_kind(expr)
        return kind != "" and slot.startswith(kind) and (self._nests(slot) or _empty_kind(expr) != "")

    @staticmethod
    def _nests(container: str) -> bool:
        """Report whether a container holds containers, whose empty literals take their type from it."""
        from .converter import _row_type

        return _row_type(container) is not None

    def _element(self, container: str) -> str:
        from .converter import _ELEMENT_OF_CONTAINER, _entry_types

        entry = _entry_types(container)
        return entry[1] if entry else _ELEMENT_OF_CONTAINER.get(container, "")

    def _key(self, container: str) -> str:
        """Return the type of what `in` looks for in a container, and of what a loop over it gives."""
        from .converter import _entry_types

        entry = _entry_types(container)
        return entry[0] if entry else self._element(container)

    def _fit_key(self, expr: ast.expr, container: str) -> ast.expr:
        """Rewrite the key of a dict, the element of a set or the index of a list."""
        key = self._key(container)
        return (
            self.fit(expr, key)
            if self._converter._is_instance(key) and not container.startswith("vec_")
            else self.plain(expr)
        )

    def _wrap(self, expr: ast.expr, slot: str) -> ast.expr:
        if is_none(expr) or self._type(expr) == slot:
            return expr
        return ast.copy_location(ast.Call(ast.Name(slot[:-1], ast.Load()), [expr], []), expr)

    def _value(self, expr: ast.expr, failure: str | None) -> ast.expr:
        """Read the value of a rewritten expression that may be None; `failure` is the C that runs for None."""
        member = self.is_member(self._type(expr))
        if not member and not self.is_optional(self._type(expr)):
            return expr
        read = ast.copy_location(ast.Attribute(expr, "value" if member else VALUE, ast.Load()), expr)
        if failure is None:
            needed = _PYTHON_NAMES.get(
                held := self._plain_type(self._type(expr)), held.split("_")[0].replace("vec", "list")
            )
            text = (
                f"{readable(ast.unparse(expr), self._tuples)} is None where the program needs a value of type {needed}"
            )
            text = f"line {getattr(expr, 'lineno', 0)}: {text}"
            failure = f'mgen_unsupported("{escape_string_for_c_family(text)}")'
        setattr(read, "failure", failure)  # noqa: B010
        return read

    def plain(self, expr: ast.expr) -> ast.expr:
        """Rewrite an expression whose value may not be None here: the program stops if it is."""
        return self._value(self.expression(expr), None)

    @staticmethod
    def _type_error(text: str, exact: bool = True) -> str:
        return f'{"mgen_raise" if exact else "mgen_throw"}(MGEN_ERROR_TYPE, "{escape_string_for_c_family(text)}")'

    def _checked(self, expr: ast.expr, text: str) -> ast.expr:
        """Rewrite an operand for which Python raises TypeError if it is None."""
        return self._value(self.expression(expr), self._type_error(text))

    def _operand(self, expr: ast.expr, failure: str) -> ast.expr:
        return self._value(self.expression(expr), failure)

    def _iterable(self, expr: ast.expr) -> ast.expr:
        return self._items(self._checked(expr, "'NoneType' object is not iterable"))

    def _before(self, first: ast.expr, later: Iterable[ast.expr], whole: ast.expr) -> None:
        """Refuse a check that would raise before the operands after it have run."""
        if (
            isinstance(first, ast.Attribute)
            and hasattr(first, "failure")
            and (first.attr == VALUE or self._converter._may_be_none(first.value))
        ):
            if any(map(self._converter._has_effects, later)):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(whole)}: {ast.unparse(first)} may be None, which Python finds after the other "
                    "operand has run; test it with `is not None` first"
                )

    def truth(self, expr: ast.expr) -> ast.expr:
        """Rewrite an expression that is only tested for truth."""
        new: Any = copy.copy(expr)
        if isinstance(expr, Once):
            return self._once(expr)
        if isinstance(expr, ast.BoolOp):
            new.values = [self.truth(value) for value in expr.values]
            return new  # type: ignore[no-any-return]
        if isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.Not):
            new.operand = self.truth(expr.operand)
            return new  # type: ignore[no-any-return]
        made = self.expression(expr)
        slot = self._type(made)
        if self.is_member(slot):
            return self._member_truth(made)
        return self._helper("truth", slot, made) if self.is_optional(slot) else made

    def expression(self, expr: ast.expr) -> ast.expr:
        """Rewrite an expression; the result may still be optional."""
        if (method_call := self._converter._class_operators.call(expr)) is not None:
            return self.expression(method_call)
        if isinstance(expr, ast.Name):
            if not (getattr(expr, "known", False) and self.is_optional(self._type(expr))):
                return expr
            read = ast.copy_location(ast.Attribute(expr, VALUE, ast.Load()), expr)
            setattr(read, "known", True)  # noqa: B010
            return read
        if isinstance(expr, ast.Constant) or (
            isinstance(expr, ast.Attribute)
            and (expr.attr == VALUE or expr.attr.startswith(FIELD) or hasattr(expr, "by_position"))
        ):
            return expr
        if isinstance(expr, ast.Tuple):
            return self._build(expr, "")
        new: Any = copy.copy(expr)
        if isinstance(expr, ast.Attribute):
            converter = self._converter
            if (
                converter._getters
                and (name := converter._struct_of(expr.value))
                and converter._is_getter(name, expr.attr)
            ):
                called_getter = ast.copy_location(ast.Call(expr, [], []), expr)
                if converter._has_effects(called_getter):
                    raise UnsupportedFeatureError(
                        f"{ast.unparse(expr)} calls a property that has effects: annotate the type of {ast.unparse(expr.value)}"
                    )
                return self._call(called_getter)
            new.value = self._attribute_owner(expr)
        elif isinstance(expr, ast.BinOp):
            return self._binary(expr)
        elif isinstance(expr, ast.UnaryOp):
            if isinstance(expr.op, ast.Not):
                return self.truth(expr)
            new.operand = self._checked(expr.operand, f"bad operand type for unary {_UNARY[type(expr.op)]}: 'NoneType'")
        elif isinstance(expr, ast.NamedExpr):
            return self._named(expr)
        elif isinstance(expr, ast.Compare) and len(expr.ops) == 1:
            return self._compare(expr)
        elif isinstance(expr, Once):
            return self._once(expr)
        elif isinstance(expr, ast.BoolOp):
            return self._bool_op(expr)
        elif isinstance(expr, ast.IfExp):
            return self._conditional(expr, "")
        elif isinstance(expr, ast.Subscript):
            if isinstance(expr.value, ast.Tuple) and (at := position(expr, len(expr.value.elts))) is not None:
                return self.expression(expr.value.elts[at])
            new.value = self._checked(expr.value, "'NoneType' object is not subscriptable")
            if self.is_row(held := self._type(new.value)):
                return self._item(new, held)
            self._before(new.value, [expr.slice], expr)
            if isinstance(expr.slice, ast.Slice):
                new.slice = copy.copy(expr.slice)
                for name in ("lower", "upper", "step"):
                    if (bound := getattr(expr.slice, name)) is not None:
                        setattr(new.slice, name, self.plain(bound))
            else:
                new.slice = self._fit_key(expr.slice, self._type(new.value))
        elif isinstance(expr, ast.Call):
            return self._call(expr)
        elif isinstance(expr, (ast.ListComp, ast.SetComp, ast.DictComp)):
            return self._comprehension(expr, "")
        elif isinstance(expr, ast.JoinedStr):
            new.values = [self._field(value) for value in expr.values]
        elif isinstance(expr, (ast.List, ast.Set)):
            new.elts = self._elements(expr.elts)
            kinds = {self._type(e) for e in new.elts}
            if len(kinds) == 1 and self.is_tuple(kind := kinds.pop()):
                made_by = (
                    self._converter._comprehension_vec_type if isinstance(expr, ast.List) else self._converter._set_type
                )
                new.c_type = made_by(kind)
        elif isinstance(expr, ast.Dict):
            new.keys = [k and self.expression(k) for k in expr.keys]
            new.values = self._elements(expr.values)
            keys, kinds = ({self._type(e) for e in side if e} for side in (new.keys, new.values))
            if len(keys) == len(kinds) == 1 and any(map(self.is_tuple, keys | kinds)):
                new.c_type = self._map_of(keys.pop(), kinds.pop())
        return new  # type: ignore[no-any-return]

    def _elements(self, exprs: list[ast.expr]) -> list[ast.expr]:
        """Rewrite the elements of an unannotated literal: optional if any of them is."""
        made = [self.expression(e) for e in exprs]
        slot = next((t for t in map(self._type, made) if self.is_optional(t)), "")
        return [self._wrap(e, slot) for e in made] if slot else self._as_one_class(made)

    def _as_one_class(self, made: list[ast.expr]) -> list[ast.expr]:
        """Convert instances of several classes to the class they all inherit from."""
        hierarchy = self._converter._hierarchy
        if not hierarchy.base:
            return made
        types = {self._type(e) for e in made if not is_none(e)}
        if len(types) < 2 or not all(t.endswith("*") and t[:-1] in hierarchy.classes for t in types):
            return made
        base = hierarchy.common({t[:-1] for t in types})
        if not base:
            return made
        return [e if is_none(e) or self._type(e) == f"{base}*" else cast(UP, base, e) for e in made]

    # Tuples

    def _build(self, expr: ast.Tuple, slot: str) -> ast.expr:
        """Return the call that builds a tuple; its type is `slot`, or follows from the elements."""
        if slot:
            types = self.fields(slot)
            if len(types) != len(expr.elts):
                shown = readable(slot[:-1], self._tuples)
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not a {shown}: it has {len(expr.elts)} elements")
            made = [self.fit(e, t) for e, t in zip(expr.elts, types)]
        else:
            made = [self.expression(e) for e in expr.elts]
            slot = self._tuple_type(expr, [self._type(e) for e in made])
        return ast.copy_location(ast.Call(ast.Name(slot[:-1], ast.Load()), made, []), expr)

    def _tuple_type(self, expr: ast.Tuple, types: list[str]) -> str:
        """Return the type of a tuple with elements of these C types; a new one gets its class now."""
        elements = [self._annotation(t) for t in types]
        for element, node in zip(elements, expr.elts):
            if element is None:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)}: the type of {ast.unparse(node)} is not known here; annotate the tuple"
                )
        name = self._tuples.name([e for e in elements if e is not None], expr)
        if name not in self._converter.defined_structs:
            self._converter.define(name)
        return f"{name}*"

    def _annotation(self, c_type: str) -> ast.expr | None:
        """Return the annotation that declares a C type, or None if there is none."""
        if c_type in _PYTHON_NAMES:
            return ast.Name(_PYTHON_NAMES[c_type], ast.Load())
        if c_type.endswith("*") and c_type[:-1] in self._converter._shared_classes:
            return ast.Name(c_type[:-1], ast.Load())
        element, key = self._element(c_type), self._key(c_type)
        held = self._annotation(element) if element else None
        if held is None:
            return None
        kind = {"vec": "list", "set": "set", "map": "dict"}[c_type[:3]]
        if kind == "dict":
            if (named := self._annotation(key)) is None:
                return None
            held = ast.Tuple([named, held], ast.Load())
        return ast.Subscript(ast.Name(kind, ast.Load()), held, ast.Load())

    def _item(self, expr: ast.Subscript, slot: str) -> ast.expr:
        """Return the read of one element of a tuple."""
        at = position(expr, len(self.fields(slot)))
        if at is None:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)}: the index of a tuple must be a constant in range")
        return self._read_item(expr.value, at)

    def _read_item(self, value: ast.expr, at: int) -> ast.expr:
        slot, name = self._type(value), f"{FIELD}{at}"
        if slot and not self.is_tuple(slot):
            name = list(self._converter.defined_structs[slot[:-1]]["attributes"])[at]
        read = ast.copy_location(ast.Attribute(value, name, ast.Load()), value)
        setattr(read, "by_position", True)  # noqa: B010
        if not getattr(value, "known", False):
            setattr(read, "failure", self._type_error("'NoneType' object is not subscriptable"))  # noqa: B010
        return read

    def _as_row(self, expr: ast.Tuple, slot: str) -> ast.expr:
        """Return a tuple display as the tuple it is compared with."""
        return self.fit(expr, slot) if self.is_tuple(slot) else self._build(expr, slot)

    def _by_name(self, call: ast.Call, method: ast.Attribute) -> ast.expr:
        """Return what `p._replace(x=v)` or `p._asdict()` makes, written with p's fields."""
        value = method.value
        slot = self._type(value)
        given = {k.arg: k.value for k in call.keywords}
        fields = list(self._converter.defined_structs[slot[:-1]]["attributes"])
        if call.args or None in given or (given and method.attr == "_asdict"):
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: write each field that changes as `name=value`")
        if unknown := [name for name in given if name not in fields]:
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: '{slot[:-1]}' has no field '{unknown[0]}'")
        effects = self._converter._has_effects
        simple = isinstance(value, (ast.Name, ast.Attribute)) and not effects(value)
        dropped = len(given) == len(fields) and (not simple or self._converter._may_be_none(value))
        if dropped or any(map(effects, given.values())):
            raise UnsupportedFeatureError(
                f"{ast.unparse(call)}: bind the tuple, and values that have effects, to names"
            )
        first, again = value, value
        if not simple:
            name = self._temporary("row")
            first, again = ast.NamedExpr(ast.Name(name, ast.Store()), value), ast.Name(name, ast.Load())
        reads: dict[str, ast.expr] = {}
        for field in fields:
            reads[field] = given.get(field) or ast.Attribute(copy.deepcopy(first), field, ast.Load())
            first = first if field in given else again
        made: ast.expr = ast.Call(ast.Name(slot[:-1], ast.Load()), list(reads.values()), [])
        if method.attr == "_asdict":
            names = [ast.Constant(f.removeprefix("__mgen_kw_")) for f in fields]
            made = ast.Dict(list(names), list(reads.values()))
        return self.expression(ast.fix_missing_locations(ast.copy_location(made, call)))

    def _items(self, expr: ast.expr) -> ast.expr:
        """Return what a loop or reduction over a tuple or class instance runs over; any other value as it is."""
        if (source := self._converter._class_operators.items(expr)) is not None:
            return self._items(self.expression(source))
        slot = self._type(expr)
        if not self.is_row(slot):
            return expr
        repeatable = isinstance(expr, (ast.Name, ast.Attribute)) and not self._converter._has_effects(expr)
        if len(set(self.fields(slot))) != 1 or not repeatable:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)}: only a tuple held by a name, with elements of one type, can be iterated over"
            )
        made = ast.List([self._read_item(expr, at) for at in range(len(self.fields(slot)))], ast.Load())
        return self.expression(ast.copy_location(made, expr))

    def _pairs(self, expr: ast.expr) -> ast.expr:
        """Return `[(k, v) for k, v in d.items()]` for `d.items()` used as a value."""
        key, value = self._temporary("key"), self._temporary("value")
        pair = ast.Tuple([ast.Name(key, ast.Load()), ast.Name(value, ast.Load())], ast.Load())
        target = ast.Tuple([ast.Name(key, ast.Store()), ast.Name(value, ast.Store())], ast.Store())
        made = ast.ListComp(pair, [ast.comprehension(target, expr, [], 0)])
        rewritten = self.expression(ast.fix_missing_locations(ast.copy_location(made, expr)))
        setattr(rewritten, "distinct", True)  # noqa: B010
        return rewritten

    def _compare_tuples(self, expr: ast.Compare, left: ast.expr, right: ast.expr) -> ast.expr:
        slot, op = self._type(left), expr.ops[0]
        if slot != self._type(right):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares values of two types")
        tag = slot[:-1].removeprefix("mgen_tup_")
        kind, swap = {
            ast.Eq: ("equal", False),
            ast.NotEq: ("equal", False),
            ast.Lt: ("less", False),
            ast.LtE: ("atmost", False),
            ast.Gt: ("less", True),
            ast.GtE: ("atmost", True),
        }.get(type(op), ("", False))
        if not kind:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares tuples by identity; use ==")
        if swap:
            if self._converter._has_effects(left) or self._converter._has_effects(right):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: bind the operands to variables first")
            left, right = right, left
        made: ast.expr = ast.Call(ast.Name(f"mgen_{kind}_{tag}", ast.Load()), [left, right], [])
        made = ast.copy_location(made, expr)
        return ast.copy_location(ast.UnaryOp(ast.Not(), made), expr) if isinstance(op, ast.NotEq) else made

    def sort_parts(self, element: ast.expr) -> list[ast.expr] | None:
        """Return the values that order a sort key, if it is a tuple held by a name; else None."""
        slot = self._type(element)
        if self.is_member(slot):
            return [self._value(element, None)]
        if not self.is_tuple(slot):
            return None
        if not isinstance(element, (ast.Name, ast.Attribute)):
            raise UnsupportedFeatureError(f"The sort key {ast.unparse(element)} is a tuple that a call returns")
        parts: list[ast.expr] = []
        for at in range(len(self.fields(slot))):
            read = self._read_item(element, at)
            parts += self.sort_parts(read) or [read]
        return parts

    def _sorted_by_items(self, call: ast.Call, held: str) -> None:
        """Give sorted(), min(), max() or sort() of tuples the key that orders them."""
        element = self._key(held)
        if not (self.is_tuple(element) or self.is_member(element)) or any(k.arg == "key" for k in call.keywords):
            return
        item: ast.expr = ast.Name("__mgen_item", ast.Load())
        if getattr(call.args[0] if call.args else None, "distinct", False) and "_" in self.fields(element)[1]:
            # Python never compares the values of d.items(): no two keys are equal.
            item = ast.Subscript(item, ast.Constant(0), ast.Load())
        source = ast.comprehension(ast.Name("__mgen_item", ast.Store()), ast.Name("__mgen_unsorted", ast.Load()), [], 0)
        keys = ast.fix_missing_locations(ast.copy_location(ast.ListComp(item, [source]), call))
        setattr(call, "shown", copy.copy(call))  # noqa: B010
        call.keywords = [ast.keyword("key", keys), *call.keywords]

    def _attribute_owner(self, expr: ast.Attribute) -> ast.expr:
        owner = self.expression(expr.value)
        if self.is_member(kind := self._type(owner)):
            known = self._converter.function_return_types
            if expr.attr in ("name", "value") or f"{kind[:-1]}_{expr.attr}" in known:
                return owner
        text = f"'NoneType' object has no attribute '{expr.attr}'"
        return self._value(owner, f'mgen_raise(MGEN_ERROR_ATTRIBUTE, "{text}")')

    def _operator_text(self, op: ast.operator, left: str, right: str, suffix: str = "") -> str:
        """Return the C that raises Python's TypeError for an operator applied to None."""
        symbol = _ARITHMETIC.get(type(op), "?")
        if suffix:
            symbol = f"{symbol.split()[0]}{suffix}"

        def named(c_type: str) -> str | None:
            if c_type == "NoneType":
                return c_type
            if c_type.startswith(("vec_", "map_", "set_")):
                return {"vec": "list", "map": "dict", "set": "set"}[c_type[:3]]
            return _PYTHON_NAMES.get(c_type)

        first, second = named(left), named(right)
        if first in ("str", "list") and isinstance(op, ast.Add):
            return self._type_error(f'can only concatenate {first} (not "NoneType") to {first}')
        numbers = {"int", "float", "bool", "NoneType"}
        exact = {first, second} <= numbers or (first == "NoneType" and isinstance(op, ast.Add) and second is not None)
        return self._type_error(f"unsupported operand type(s) for {symbol}: '{first}' and '{second}'", exact)

    def _binary(self, expr: ast.BinOp, suffix: str = "") -> ast.expr:
        shown = ast.Dict
        if isinstance(expr.op, ast.BitOr) and isinstance(expr.left, shown) != isinstance(expr.right, shown):
            # A dict display takes its type from the other side.
            typed = expr.right if isinstance(expr.left, shown) else expr.left
            slot = self._type(self.expression(typed))
            left, right = self.fit(expr.left, slot), self.fit(expr.right, slot)
        else:
            left, right = self.expression(expr.left), self.expression(expr.right)
        if self._converter._hierarchy.base and isinstance(expr.op, ast.Add):
            literal = (ast.List, ast.ListComp)
            if isinstance(right, literal) and self._converter._hierarchy.related(self._element(self._type(left))[:-1]):
                right = self.fit(expr.right, self._type(left))
            elif isinstance(left, literal) and self._converter._hierarchy.related(
                self._element(self._type(right))[:-1]
            ):
                left = self.fit(expr.left, self._type(right))
        kinds = [
            "NoneType" if is_none(side) else "" if self.is_optional(kind := self._type(side)) else kind
            for side in (left, right)
        ]
        new = copy.copy(expr)
        new.left = self._value(left, self._operator_text(expr.op, "NoneType", kinds[1], suffix))
        held = kinds[0] or (self._held(self._type(left)) if self.is_optional(self._type(left)) else "")
        new.right = self._value(right, self._operator_text(expr.op, held, "NoneType", suffix))
        self._before(new.left, [expr.right], expr)
        return new

    def _compare(self, expr: ast.Compare) -> ast.expr:
        op, new = expr.ops[0], copy.copy(expr)
        raw = [expr.left, expr.comparators[0]]
        if any(map(is_none, raw)):
            # A name known to hold a value is still compared as it is stored.
            sides = [side if isinstance(side, ast.Name) else self.expression(side) for side in raw]
            new.left, new.comparators = sides[0], [sides[1]]
            named = [side for side in raw if isinstance(side, ast.Name)]
            if named and self._type(named[0]) in {*_PYTHON_NAMES, *map(self._held_or_none, self._classes)}:
                # The name took its type from a value that is never None, as in `y = x` where x is known.
                return ast.copy_location(ast.Constant(isinstance(op, (ast.IsNot, ast.NotEq))), expr)
            return new
        # A tuple display takes its type from the other side.
        left = raw[0] if isinstance(raw[0], ast.Tuple) else self.expression(raw[0])
        if isinstance(raw[1], ast.Tuple) and self.is_row(self._type(left)):
            right = self._as_row(raw[1], self._type(left))
        elif (
            isinstance(raw[1], (ast.List, ast.Set)) and isinstance(op, (ast.In, ast.NotIn)) and self._converter._valued
        ):
            right = self._searched(raw[1], self._type(left))
        elif isinstance(raw[1], ast.List) and isinstance(op, (ast.In, ast.NotIn)) and raw[1].elts:
            right = self.fit(raw[1], self._list_of(self._type(left)))
        elif isinstance(raw[1], ast.List) and self.is_tuple(self._element(self._type(left))):
            right = self.fit(raw[1], self._type(left))
        elif self._nests(self._type(left)) and self._takes_type(raw[1], self._type(left)):
            right = self.fit(raw[1], self._type(left))
        else:
            right = self.expression(raw[1])
            if isinstance(op, (ast.In, ast.NotIn)):
                right = self._items(right)
        if isinstance(raw[0], ast.Tuple):
            wanted = self._type(right)
            wanted = self._key(wanted) if isinstance(op, (ast.In, ast.NotIn)) else wanted
            left = self._as_row(raw[0], wanted) if self.is_row(wanted) else self.expression(raw[0])
        if self._nests(slot := self._type(right)):
            slot = self._key(slot) if isinstance(op, (ast.In, ast.NotIn)) else slot
            left = self.fit(raw[0], slot) if self._takes_type(raw[0], slot) else left
        if not isinstance(op, (ast.In, ast.NotIn)) and any(self.is_tuple(self._type(side)) for side in (left, right)):
            return self._compare_tuples(expr, left, right)
        if self._converter._valued and any(
            self.is_member(kind) or (isinstance(op, (ast.In, ast.NotIn)) and self.is_member(self._key(kind)))
            for kind in map(self._type, (left, right))
        ):
            return self._compare_members(expr, left, right)
        slots = [self.is_optional(self._type(side)) for side in (left, right)]
        if isinstance(op, (ast.In, ast.NotIn)):
            if self.is_optional(self._element(self._type(right))) and self._type(right).startswith("vec_"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: a search of a list that may hold None")
            new.left = self._as_base(self._value(left, None), self._key(self._type(right)))
            new.comparators = [
                self._value(right, self._type_error("argument of type 'NoneType' is not iterable", False))
            ]
            return new
        if any(slots) and isinstance(op, (ast.Is, ast.IsNot)):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares values by identity; use ==")
        if any(slots) and isinstance(op, (ast.Eq, ast.NotEq)):
            if not all(slots) and slots[1]:
                if self._converter._has_effects(left) or self._converter._has_effects(right):
                    raise UnsupportedFeatureError(f"{ast.unparse(expr)}: bind the operands to variables first")
                left, right = right, left
            slot = self._type(left)
            if self._held(slot) == "double" and isinstance(right, ast.Constant) and type(right.value) is int:
                right = ast.copy_location(ast.Constant(float(right.value)), right)
            equal = self._helper("same" if all(slots) else "equals", slot, left, right)
            return equal if isinstance(op, ast.Eq) else ast.copy_location(ast.UnaryOp(ast.Not(), equal), expr)
        symbol = _ORDERINGS.get(type(op), "")

        def failure(first: str, second: str) -> str:
            names = [_PYTHON_NAMES.get(t, "NoneType" if t == "NoneType" else "") for t in (first, second)]
            text = f"'{symbol}' not supported between instances of '{names[0]}' and '{names[1]}'"
            return self._type_error(text, all(names))

        kinds = [self._type(left), self._type(right)]
        new.left = self._value(left, failure("NoneType", kinds[1]))
        new.comparators = [self._value(right, failure(self._held(kinds[0]) if slots[0] else kinds[0], "NoneType"))]
        self._before(new.left, [raw[1]], expr)
        return new

    def _conditional(self, expr: ast.IfExp, slot: str) -> ast.expr:
        new = copy.copy(expr)
        new.test = self.truth(expr.test)
        if slot:
            new.body, new.orelse = self.fit(expr.body, slot), self.fit(expr.orelse, slot)
            return new
        new.body, new.orelse = self.expression(expr.body), self.expression(expr.orelse)
        return self._same_slot(new)

    def _empties_typed(self, values: list[ast.expr]) -> list[ast.expr]:
        """Give each empty container the type of the other values, one of which an expression results in."""
        from .converter import _empty_kind

        kinds = [_empty_kind(value) for value in values]
        types = {self._type(value) for value, kind in zip(values, kinds) if not kind}
        if not any(kinds) or len(types) != 1 or not all(map((slot := types.pop()).startswith, kinds)):
            return values
        return [self.fit(value, slot) if kind else value for value, kind in zip(values, kinds)]

    def _same_slot(self, new: ast.IfExp) -> ast.expr:
        """Give both branches one type: optional if either may be None."""
        branches = new.body, new.orelse = self._empties_typed([new.body, new.orelse])
        types = [self._type(branch) for branch in branches]
        if any(map(self.is_member, types)) and types[0] != types[1] and not any(map(is_none, branches)):
            raise UnsupportedFeatureError(
                f"{ast.unparse(new)} has values of the types {' and '.join(map(_shown_type, types))}"
            )
        if any(map(is_none, branches)) or any(map(self.is_optional, types)):
            slot = next(
                (s for b, t in zip(branches, types) if not is_none(b) and (s := self._slot_for(t))),
                "",
            )
            if slot:
                new.body, new.orelse = self._wrap(new.body, slot), self._wrap(new.orelse, slot)
                return new
        new.body, new.orelse = self._as_one_class([new.body, new.orelse])
        return new

    def _named(self, expr: ast.NamedExpr) -> ast.expr:
        new = copy.copy(expr)
        target: ast.expr = expr.target
        declared = not isinstance(target, ast.Name) or target.id in self._converter.variable_context
        new.value = self.fit(expr.value, self._type(target) if declared else "")
        self._converter._declare_named(new)
        return new

    def _once(self, expr: Once) -> ast.expr:
        new = copy.copy(expr)
        new.bound = self.expression(expr.bound)
        if kind := self._type(new.bound):
            self._converter.variable_context[new.name] = kind
        with self._converter._naming_operands([expr.bound], [ast.Name(new.name, ast.Load())]):
            new.values = [self.truth(value) for value in expr.values]
        return new

    def _bool_op(self, expr: ast.BoolOp) -> ast.expr:
        values = self._empties_typed([self.expression(value) for value in expr.values])
        if not any(is_none(v) or self.is_optional(t := self._type(v)) or self.is_member(t) for v in values):
            new = copy.copy(expr)
            new.values = values
            return new
        result = values[-1]
        for value in reversed(values[:-1]):
            slot = self._type(value)
            optional = self.is_optional(slot)
            simple = isinstance(result, (ast.Constant, ast.Name)) and not is_none(result)
            if optional and simple and isinstance(expr.op, ast.Or) and self._type(result) == self._held(slot):
                if self._held(slot) in _PYTHON_NAMES:
                    result = self._helper("or", slot, value, result)
                    continue
            if self._converter._has_effects(value) or any(isinstance(n, ast.Call) for n in ast.walk(value)):
                # The rewritten form reads the operand twice.
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: bind {ast.unparse(value)} to a variable first")
            test = self._helper("truth", slot, value) if optional else value
            if self.is_member(slot):
                test = self._member_truth(value)
            chosen: ast.expr = value
            if optional and isinstance(expr.op, ast.Or):
                chosen = ast.copy_location(ast.Attribute(value, VALUE, ast.Load()), value)
                setattr(chosen, "known", True)  # noqa: B010
            branches = (chosen, result) if isinstance(expr.op, ast.Or) else (result, value)
            result = self._same_slot(ast.copy_location(ast.IfExp(test, *branches), expr))
        return result

    def _field(self, value: ast.expr) -> ast.expr:
        """Rewrite a field of an f-string: None prints as None, but has no format specification."""
        if not isinstance(value, ast.FormattedValue):
            return value
        new = copy.copy(value)
        if value.format_spec is None:
            new.value = self._text(value.value)
        elif self.is_member(kind := self._type(value.value)) and not self._converter._valued[kind[:-1]][0]:
            text = ast.Call(ast.Name("str", ast.Load()), [value.value], [])
            new.value = self.expression(ast.copy_location(text, value))
        else:
            new.value = self._checked(value.value, "unsupported format string passed to NoneType.__format__")
        return new

    def _text(self, expr: ast.expr) -> ast.expr:
        """Rewrite an expression that is printed, or passed to str()."""
        if is_none(expr):
            return ast.copy_location(ast.Constant("None"), expr)
        made = self.expression(expr)
        slot = self._type(made)
        if self.is_tuple(slot):
            return ast.copy_location(ast.Call(ast.Name(REPR, ast.Load()), [made], []), expr)
        return self._helper("text", slot, made) if self.is_optional(slot) else made

    def _list_of(self, element: str) -> str:
        try:
            return self._converter._comprehension_vec_type(element) if element else ""
        except UnsupportedFeatureError:
            return ""

    def _map_of(self, key: str, value: str) -> str:
        """Return the type of a dict that holds tuples, else ''."""
        from .converter import _map_of, _register_instance_containers

        for c_type in filter(self.is_tuple, (key, value)):
            _register_instance_containers(c_type[:-1])
        return _map_of(key, value) or ""

    def _builtin(self, expr: ast.expr, name: str) -> bool:
        return called(expr) == name and name not in self._converter.function_return_types

    def _taken_apart(self, expr: ast.expr, at: int) -> ast.expr:
        """Give a `for` over tuples, enumerate() or zip() one plain name, and a counter or partner lists."""
        new: Any = copy.copy(expr)
        generator: Any = copy.copy(new.generators[at])
        later = [copy.copy(g) for g in new.generators[at + 1 :]]
        new.generators = [*new.generators[:at], generator, *later]
        given: dict[str, ast.expr] = {}
        generator.unpacked = []

        def named(target: ast.expr) -> ast.expr:
            if isinstance(target, ast.Name):
                return target
            name = self._temporary("item")
            given.update(parts_of(target, ast.Name(name, ast.Load())))
            generator.unpacked.append((name, target))
            return ast.copy_location(ast.Name(name, ast.Store()), target)

        source, target = generator.iter, generator.target
        size = len(target.elts) if isinstance(target, ast.Tuple) else 0
        if self._builtin(source, "enumerate"):
            generator.iter, start = enumerate_arguments(source)
            if size != 2 or not isinstance(target.elts[0], ast.Name):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: name both values of enumerate()")
            generator.counter = (target.elts[0].id, start)
            generator.target = target.elts[1]
            if self._builtin(generator.iter, "zip"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: enumerate(zip()) in a comprehension")
        elif self._builtin(source, "zip"):
            if size != len(source.args) or size < 2 or source.keywords:
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: name every value of zip()")
            partners = []
            for into, given_list in zip(target.elts[1:], source.args[1:]):
                if self._builtin(given_list, "range"):
                    given_list = listed(given_list, self._temporary("each"))
                partners.append((named(into).id, self._iterable(given_list)))  # type: ignore[attr-defined]
            generator.partners = partners
            generator.iter, generator.target = source.args[0], target.elts[0]
        if is_items(generator.iter) and not generator.iter.args:
            if isinstance(generator.target, ast.Name) or not all(
                isinstance(e, ast.Name) for e in getattr(generator.target, "elts", [])
            ):
                key, value = (ast.Name(self._temporary(n), ast.Load()) for n in ("key", "value"))
                pair = ast.Tuple([key, value], ast.Load())
                given.update(parts_of(generator.target, pair))
                if isinstance(generator.target, ast.Tuple):
                    if len(generator.target.elts) != 2:
                        raise UnsupportedFeatureError(f"{ast.unparse(expr)}: items() gives two values at a time")
                    named_parts = zip((key.id, value.id), generator.target.elts)
                    generator.unpacked += [(n, t) for n, t in named_parts if not isinstance(t, ast.Name)]
                generator.target = ast.Tuple(
                    [ast.Name(key.id, ast.Store()), ast.Name(value.id, ast.Store())], ast.Store()
                )
        else:
            generator.target = named(generator.target)
        if given:
            replace = Substitute(given)
            generator.ifs = [replace.visit(copy.deepcopy(test)) for test in generator.ifs]
            for inner in later:
                inner.iter = replace.visit(copy.deepcopy(inner.iter))
                # A later `for` may bind a name again.
                given = {k: v for k, v in given.items() if k not in _stored([inner.target])}
                replace = Substitute(given)
                inner.ifs = [replace.visit(copy.deepcopy(test)) for test in inner.ifs]
            for field in ("elt", "key", "value"):
                if (part := getattr(new, field, None)) is not None:
                    setattr(new, field, replace.visit(copy.deepcopy(part)))
        return new  # type: ignore[no-any-return]

    def _rest(self, call: ast.Call) -> ast.expr:
        """Return the list that a starred target takes of a list, str or tuple."""
        source, *counts = call.args
        before, after = (c.value for c in counts if isinstance(c, ast.Constant) and isinstance(c.value, int))
        made: ast.expr
        if self.is_row(slot := self._type(source)):
            taken = range(before, len(self.fields(slot)) - after)
            if len({self.fields(slot)[at] for at in taken}) != 1:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(source)}: a starred target takes one or more elements of a tuple, all of one type"
                )
            made = ast.List([self._read_item(source, at) for at in taken], ast.Load())
        else:
            end = ast.UnaryOp(ast.USub(), ast.Constant(after)) if after else None
            made = ast.Subscript(source, ast.Slice(ast.Constant(before), end), ast.Load())
            if slot == "char*":
                made = listed(made, self._temporary("each"))
        return self.expression(ast.fix_missing_locations(ast.copy_location(made, call)))

    def elements_of(self, expr: ast.expr) -> list[ast.expr] | None:
        """Return the reads of each element of a tuple, or None for another value."""
        if not self.is_row(slot := self._type(expr)):
            return None
        again = ast.Name(expr.target.id, ast.Load()) if isinstance(expr, ast.NamedExpr) else expr
        whole = [expr] + [again] * (len(self.fields(slot)) - 1)
        return [ast.Subscript(copy.deepcopy(w), ast.Constant(at), ast.Load()) for at, w in enumerate(whole)]

    def _pattern(self, call: ast.Call) -> ast.expr:
        """Return the test of a pattern on a value: its type decides all but the length of a list and None."""
        value, *given = call.args
        kind, *sizes = (g.value for g in given if isinstance(g, ast.Constant))
        if kind == ANY:
            call.args = [self.expression(value), *given]
            return call
        slot = self._type(value)
        plain = self._plain_type(slot)
        items = self.is_row(plain)
        fits = {
            SEQUENCE: items or plain.startswith("vec_"),
            MAPPING: plain.startswith("map_"),
            "int": plain in ("int", "bool"),
            "tuple": items,
        }
        prefixes = {"list": "vec_", "dict": "map_", "set": "set_"}
        if isinstance(kind, str) and kind in prefixes:
            fits[kind] = plain.startswith(prefixes[kind])
        tests: list[ast.expr] = []
        matched = bool(fits.get(str(kind), kind in (plain, _PYTHON_NAMES.get(plain))))
        if self.is_optional(slot) or (items and self._converter._may_be_none(value)):
            tests.append(ast.Compare(copy.deepcopy(value), [ast.IsNot()], [ast.Constant(None)]))
        if isinstance(kind, bool):
            matched = plain == "bool"
            setattr(value, "known", True)  # noqa: B010
            tests.append(value if kind else ast.UnaryOp(ast.Not(), value))
        if kind == SEQUENCE and matched:
            size, least = sizes[0], len(sizes) > 1
            if items:
                count = len(self.fields(plain))
                matched = count == size or (least and count > int(str(size)))
            else:
                setattr(value, "known", True)  # noqa: B010
                op = ast.GtE() if least else ast.Eq()
                tests.append(ast.Compare(_call_len(value), [op], [ast.Constant(size)]))
        if not matched:
            wanted = f"a {kind!s}" if kind in (SEQUENCE, MAPPING) else str(kind)
            if kind == SEQUENCE and sizes:
                wanted += f" of {'at least ' if len(sizes) > 1 else ''}{sizes[0]!s}"
            shown = _shown_type(slot) or "a value of unknown type"
            raise UnsupportedFeatureError(f"{ast.unparse(value)} is {shown}, which never matches {wanted}")
        made = tests[0] if len(tests) == 1 else ast.BoolOp(ast.And(), tests) if tests else ast.Constant(True)
        return self.expression(ast.fix_missing_locations(ast.copy_location(made, call)))

    def _check_shape(self, target: ast.expr, c_type: str) -> None:
        """Refuse to take a value apart into another number of names, for which Python raises ValueError."""
        if not isinstance(target, (ast.Tuple, ast.List)):
            return
        size, star = len(self.fields(c_type)) if self.is_row(c_type) else -1, star_of(target)
        if size < len(target.elts) - 1 if star is not None else size != len(target.elts):
            least = f"at least {len(target.elts) - 1}" if star is not None else str(len(target.elts))
            raise UnsupportedFeatureError(f"{ast.unparse(target)} needs tuples of {least} elements to take apart")
        fields = self.fields(c_type)
        if star is not None:
            fields[star : star + 1 + size - len(target.elts)] = [""]
        for part, field in zip(target.elts, fields):
            self._check_shape(part, field)

    def _comprehension(
        self, expr: ast.ListComp | ast.SetComp | ast.DictComp, slot: str, tested: bool = False
    ) -> ast.expr:
        """Rewrite a comprehension; the elements of a `tested` one are only tested for truth."""
        new: Any = expr
        with ExitStack() as scopes:
            for at in range(len(expr.generators)):
                new = self._taken_apart(new, at)
                generator = new.generators[at]
                if is_items(generator.iter):
                    generator.iter = copy.copy(generator.iter)
                    generator.iter.func = copy.copy(generator.iter.func)
                    generator.iter.func.value = self._attribute_owner(generator.iter.func)
                else:
                    generator.iter = self._iterable(generator.iter)
                types = self._converter._comprehension_types(generator)
                for name, target in generator.unpacked:
                    self._check_shape(target, types[name])
                scopes.enter_context(self._converter._scoped_types(types))
                generator.ifs = [self.truth(test) for test in generator.ifs]
            if isinstance(expr, ast.DictComp):
                new.key, new.value = self.expression(new.key), self.fit(new.value, slot)
            else:
                new.elt = self.truth(new.elt) if tested else self.fit(new.elt, slot)
        return new  # type: ignore[no-any-return]

    def _call(self, expr: ast.Call) -> ast.expr:
        converter = self._converter
        method = expr.func if isinstance(expr.func, ast.Attribute) else None
        if method is not None and method.attr in ("_replace", "_asdict") and self.is_row(self._type(method.value)):
            return self._by_name(expr, method)
        new = copy.copy(expr)
        if method is not None and not converter._names_library(method):
            func = copy.copy(method)
            func.value = self._attribute_owner(method)
            self._before(func.value, expr.args, expr)
            new.func = func
        new = converter._with_every_argument(new)
        name = expr.func.id if isinstance(expr.func, ast.Name) else ""
        own = name in converter.function_return_types or name in converter.defined_structs
        if name in ("print", "str") and not own:
            new.args = [self._text(arg) for arg in new.args]
            return new
        if name in ("repr", "hash", "isinstance", "id", "type") and not own and new.args:
            if self.is_member(self._type(new.args[0])):
                new.args = [self.expression(new.args[0]), *new.args[1:]]
                return new
        if self._converter._valued and len(new.args) == 1:
            if (name in ("sum", "any", "all") and not own) or (method is not None and method.attr == "join"):
                new.args = [self._member_values(new.args[0])]
        if name in converter.exception_map and any(self.is_member(self._type(a)) for a in new.args):
            if name == "KeyError":
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)}: use .value of the member, as a KeyError shows its repr"
                )
            new.args = [self.expression(_text_of(a)) for a in new.args]
            return new
        if name in ("bool", "any", "all") and not own and len(new.args) == 1:
            source = new.args[0]
            if name == "bool":
                tested = self.truth(source)
                new.args = [tested]
                return tested if called(tested).startswith("mgen_truth_") else new
            if isinstance(source, (ast.ListComp, ast.SetComp)):
                new.args = [self._comprehension(source, "", tested=True)]
                return new
        if name == "len" and not own and len(new.args) == 1:
            new.args = [self._checked(new.args[0], "object of type 'NoneType' has no len()")]
            if self.is_row(slot := self._type(new.args[0])) and isinstance(new.args[0], (ast.Name, ast.Attribute)):
                return ast.copy_location(ast.Constant(len(self.fields(slot))), expr)
            return new
        if name == ITEM:
            held = self._type(new.args[0])
            if not held.startswith("vec_") and held != "char*":
                raise UnsupportedFeatureError(f"zip() of {ast.unparse(new.args[0])}: use lists, strings or ranges")
            return self.expression(ast.copy_location(ast.Subscript(new.args[0], new.args[1], ast.Load()), expr))
        if name == REST:
            return self._rest(new)
        if name == SPREAD:
            new.args = [self.expression(new.args[0]), *new.args[1:3], self.expression(new.args[3]), new.args[4]]
            return new
        if name == MATCHES:
            return self._pattern(new)
        if name == UNPACK:
            if self.is_optional(self._type(new.args[0])):
                new.args = [self._checked(new.args[0], "cannot unpack non-iterable NoneType object"), *new.args[1:]]
            slot, count = self._type(new.args[0]), new.args[1]
            assert isinstance(count, ast.Constant) and isinstance(count.value, int)
            size = len(self.fields(slot)) if self.is_row(slot) else count.value
            least = "at least " if len(new.args) > 2 else ""
            if size < count.value or (size > count.value and not least):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(new.args[0])} has {size} elements, not {least}{count.value}: "
                    "Python raises ValueError"
                )
            return new
        if is_items(expr) and not new.args and method is not None and isinstance(new.func, ast.Attribute):
            if self._type(new.func.value).startswith("map_"):
                return self._pairs(new)
        if name in ("sorted", "min", "max", "sum") and not own:
            if name in ("min", "max") and len(new.args) > 1 and isinstance(new.args[0], (ast.Name, ast.Tuple)):
                first = self.expression(new.args[0])
                if self.is_tuple(self._type(first)):
                    new.args = [ast.copy_location(ast.List(new.args, ast.Load()), expr)]
            if name in ("min", "max") and len(new.args) > 1:
                kinds = {self._type(arg) for arg in new.args}
                if any(map(self.is_member, kinds)):
                    if len(kinds) > 1:
                        raise UnsupportedFeatureError(f"{ast.unparse(expr)}: use .value of the member")
                    new.args = [ast.copy_location(ast.List(new.args, ast.Load()), expr)]
            if len(new.args) == 1:
                new.args = [self._items(self.plain(new.args[0]))]
                copied = new.args[0]
                held = self._type(copied)
                if name != "sum" and (self.is_tuple(self._key(held)) or self.is_member(self._key(held))):
                    self._sorted_by_items(new, held)
                    if (
                        name == "sorted"
                        and held.startswith("vec_")
                        and not isinstance(copied, (ast.ListComp, ast.List))
                    ):
                        new.args = [listed(copied, "__mgen_item")]
                return new
        slots: list[str] = []
        callee = name if own else ""
        if method is not None and isinstance(new.func, ast.Attribute):
            held = self._type(new.func.value)
            element = self._element(held)
            if method.attr == "get" and len(new.args) == 1 and (slot := self._slot_for(element)):
                if not self.is_optional(element):
                    return self._get(new.func.value, self.plain(new.args[0]), slot, expr)
            if method.attr == "sort":
                self._sorted_by_items(new, held)
            if self.is_optional(element) and method.attr in ("index", "count", "remove", "sort"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: the list may hold None")
            if element:
                last = {"append": 0, "insert": 1, "get": 1, "setdefault": 1, "index": 0, "count": 0, "remove": 0}.get(
                    method.attr
                )
                if method.attr == "pop" and held.startswith("map_"):
                    last = 1
                slots = [""] * (last or 0) + [element] if last is not None else []
                literal = (ast.List, ast.ListComp) if method.attr == "extend" else (ast.Dict, ast.DictComp)
                fits = converter._hierarchy.related(element[:-1]) or hasattr(expr, "splice")
                if method.attr in ("extend", "update") and fits:
                    slots = [held if isinstance(arg, literal) else "" for arg in new.args]
                key = self._key(held)
                stores = method.attr in ("add", "setdefault") and self.is_member(self._type(new.args[0]))
                if stores or (self.is_member(key) and held.startswith(("map_", "set_"))):
                    if method.attr in ("get", "setdefault", "pop", "add", "remove", "discard"):
                        slots = [key, *slots[1:]]
                if method.attr in ("update", "extend") and new.args and self._takes_type(new.args[0], held):
                    slots = [held]
                if self._converter._is_instance(key := self._key(held)) and held.startswith(("map_", "set_")):
                    if method.attr in ("get", "setdefault", "pop", "add", "remove", "discard"):
                        slots = [key, *slots[1:]]
            else:
                struct = converter._struct_of(new.func.value)
                callee = f"{struct}_{method.attr}"
                slots = converter._param_types.get(callee, [])
        elif own:
            struct_info = converter.defined_structs.get(name)
            if struct_info is None:
                slots = converter._param_types.get(name, [])
            elif struct_info.get("is_dataclass"):
                slots = list(struct_info["given"].values())
            else:
                callee = f"{name}_new"
                slots = converter._param_types.get(callee, [])
        new.args = [
            self.fit(arg, slots[i])
            if i < len(slots) and slots[i] and not self._takes_member(callee, i, arg)
            else self.plain(arg)
            for i, arg in enumerate(new.args)
        ]
        return new

    def _get(self, place: ast.expr, key: ast.expr, slot: str, call: ast.Call) -> ast.expr:
        """Return `d[key] if key in d else None` for `d.get(key)`."""
        if self._converter._has_effects(place) or self._converter._has_effects(key):
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: bind the dict and the key to variables first")
        found = ast.Compare(key, [ast.In()], [place])
        value = self._wrap(ast.copy_location(ast.Subscript(place, key, ast.Load()), call), slot)
        made = ast.IfExp(found, value, ast.Constant(None))
        return ast.fix_missing_locations(ast.copy_location(made, call))
