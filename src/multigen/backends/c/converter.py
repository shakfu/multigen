"""C code emitter for MultiGen with integrated runtime libraries and sophisticated py2c conversion.

This module provides sophisticated Python-to-C conversion capabilities adapted from CGen
while maintaining MultiGen's architecture and API compatibility.

Supported Features:
- Type-annotated function definitions
- Basic data types (int, float, bool, str)
- Variable declarations with type annotations
- Basic arithmetic and comparison operations
- Control structures (if/else, while, for with range)
- Function calls and method calls
- Return statements
- Container operations (list, dict, set)
- Object-oriented programming (classes, methods, constructors)
- Memory management with runtime support
- Comprehensions (list, dict, set) with range iteration and conditional filtering
"""

from __future__ import annotations

import ast
import builtins
import copy
import math
import operator
import pathlib
import re
import sys
from collections.abc import Callable, Iterable, Iterator
from contextlib import ExitStack, contextmanager
from dataclasses import dataclass
from itertools import permutations
from typing import Any

from ...frontend.ast_analyzer import is_typevar_call
from ..converter_utils import (
    get_augmented_assignment_operator,
    get_standard_binary_operator,
    get_standard_comparison_operator,
    get_standard_unary_operator,
    normalize_ast,
)
from ..errors import SourceLocation, TypeMappingError, UnsupportedFeatureError
from ..preferences import BackendPreferences, CPreferences
from .c_text import NUL, c_size, c_text
from .call_arguments import (
    ABSENT,
    CHECKED,
    GIVEN,
    KEYWORD,
    REQUIRED,
    SPREAD,
    Parameters,
    arranged,
    rewrite_arguments,
    shown_call,
)
from .call_depth import count_calls
from .chained_comparisons import Once, rewrite_chains
from .class_members import SETTER, rewrite_members
from .class_operators import ClassOperators, dataclass_option, field_option, implicit_methods, operands, prepare
from .collection_types import Collections
from .container_codegen import ContainerCodeGenerator
from .containers import CContainerSystem
from .effects import EffectAnalysis
from .enhanced_type_inference import EnhancedTypeInferenceEngine, InferredType, TypeConfidence
from .enum_classes import is_enum_class, readable_members, rewrite_enums
from .exception_classes import (
    CAUGHT,
    EXIT,
    RAISE,
    TEXT_FIELD,
    ExceptionClasses,
    rewrite_exits,
    uses_exceptions,
)
from .ext.stc.nested_containers import NestedContainerManager
from .finally_blocks import LEFT, RAISES, Leave, RaiseAgain, finally_number, rewrite_finally
from .function_values import ADDRESS, KEY, FunctionValues
from .heap_functions import rewrite_heaps
from .inferred_types import InferredTypes
from .inheritance import CLASS_NAME, DOWN, IS, TEXT, UP, Hierarchy, cast, cast_to, refusal
from .match_statements import rewrite_matches
from .module_state import ENUM_PREFIX, GLOBAL_FIELD, MEMBER, PYTHON_MAIN, STATICS, STATICS_CLASS, bound_names
from .named_expressions import assigned_names, check_named, own_named, typed_as_target
from .named_tuples import rewrite_named_tuples
from .optional_values import (
    VALUE,
    OptionalValues,
    class_for,
    declare,
    dict_values,
    is_helper,
    mark_module,
    parameters_by_c_name,
    readable,
)
from .reserved_names import C_RESERVED_NAMES
from .reversed_values import Reversed
from .sequence_forms import rewrite_sequences
from .short_forms import IN_TURN, LAST_KEY, rewrite_short_forms
from .string_methods import RESULTS, SAFE_METHODS, CStringMethodConverter, convert_method
from .text_formats import POW_MOD, is_lone, is_truncated, rewrite_formats
from .text_streams import FILE_TYPE, LINES, RETURNS, STREAM_MODES, file_mode, readable_streams, rewrite_streams
from .tuple_values import (
    FIELD,
    MATCHES,
    PREFIX as TUPLE_PREFIX,
    REPR,
    REST,
    UNPACK,
    TupleTypes,
    Unpacking,
    called,
    is_items,
    is_tuple_helper,
    position,
)
from .type_aliases import rewrite_type_aliases
from .unbound_names import BOUND, RAN, UnboundNames
from .whole_floats import BITS, SHOWS, WholeFloats

# C leaves a non-volatile local indeterminate after longjmp if it changed since setjmp.
_VOLATILE_SCALARS = ("int", "long long", "double", "bool", "char*", "const char*")
_SCALAR_DECLARATION = re.compile(r"^(\s*)(long long|const char\*|char\*|int|double|bool) (\w+)\b(?! *\()")


# Skips string literals and comments; C requires int for main and its first parameter.
_C_INT_KEYWORD = re.compile(
    r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|//[^\n]*|/\*.*?\*/|\bint\b(?!\s+(?:main|__mgen_argc)\b)', re.S
)


def _widen_python_int(code: str) -> str:
    """Emit Python int as `long long`.

    The converter's type strings keep "int" as the label for a Python int, so
    its comparisons and the vec_int container names stay valid.
    """
    return _C_INT_KEYWORD.sub(lambda m: "long long" if m.group() == "int" else m.group(), code)


def _names_assigned_in_try(function: ast.FunctionDef) -> set[str]:
    """Collect the names a try body assigns, which a handler or later code may read."""
    names: set[str] = set()
    looped: set[str] = set()
    for node in ast.walk(function):
        if isinstance(node, ast.Try):
            for stmt in node.body:
                for inner in ast.walk(stmt):
                    if isinstance(inner, ast.Assign):
                        targets = inner.targets
                    elif isinstance(inner, (ast.AugAssign, ast.AnnAssign, ast.NamedExpr, ast.For)):
                        targets = [inner.target]
                    else:
                        continue
                    held = names if not isinstance(inner, ast.For) else looped
                    every = [n for t in targets for n in ast.walk(t) if isinstance(n, ast.Name)]
                    held.update(n.id for n in every if isinstance(n.ctx, ast.Store))
    # A for target that nothing reads after its loop stays out: volatile would slow the loop.
    return names | (looped & _outliving_loop_targets(function) if looped - names else set())


class _Elements(dict[str, str]):
    """Element types by container; a list of any container type that the backend implements is known without an entry."""

    def get(self, container: str, default: Any = None) -> Any:
        held = container[4:]
        nested = container.startswith("vec_") and _is_container_type(held) and _is_implemented(held)
        return super().get(container) or (held if nested else default)

    def __missing__(self, container: str) -> str:
        if (held := self.get(container)) is None:
            raise KeyError(container)
        return str(held)


_ELEMENT_OF_CONTAINER = _Elements(
    {
        "vec_int": "int",
        "vec_double": "double",
        "vec_cstr": "char*",
        "vec_bool": "bool",
        **{f"vec_{row}": row for row in ("vec_int", "vec_double", "vec_cstr", "vec_bool")},
        "set_int": "int",
        "set_double": "double",
        "set_str": "char*",
        "set_bool": "bool",
    }
)
# Containers whose elements are STC cstr: elements are read as their char*.
_CSTR_CONTAINERS = frozenset({"vec_cstr", "set_str"})


def _slot_type(c_type: str) -> str:
    """Return the C type of a variable, parameter, field or element that holds a value of this type label."""
    return f"{c_type}*" if _is_container_type(c_type) else c_type


def _inside(code: str, opening: str, closing: str) -> str | None:
    """Return X if `code` is `opening X closing` and those brackets match each other, else None."""
    if not (code.startswith(opening) and code.endswith(closing)):
        return None
    depth = 0
    for at, char in enumerate(code):
        depth += {"(": 1, ")": -1}.get(char, 0)
        if depth == 0:
            return code[len(opening) : -len(closing)] if at == len(code) - 1 else None
    return None


def _address(code: str) -> str:
    """Return the pointer to a container, whose code is an lvalue: `(*xs)` gives `xs`."""
    inner = _inside(code, "(*", ")")
    return f"&{code}" if inner is None else inner


def _made_box(code: str) -> str | None:
    """Return the call that makes a container if `code` is one handed to the statement, else None."""
    match = re.match(r"\(\*\(\w+\*\)mgen_box_temp\(", code)
    return _inside(code, match.group(), "))") if match else None


_MADE_INSTANCE = re.compile(r"\(\(\w+\*\)mgen_temp_own\(")


def _box_temp(c_type: str, value: str) -> str:
    """Return a container lvalue that lives until the statement ends, made from a C value."""
    return f"(*({c_type}*)mgen_box_temp({c_type}_box({value})))"


def _typed(code: str, c_type: str) -> str:
    """Give the C for `[]`, `{}` or `set()`, which names no type, the type of the slot it fills."""
    if _is_container_type(c_type) and code == "{0}":
        return f"(*({c_type}*)mgen_box_temp({c_type}_new()))"
    return code


def _stored(code: str, c_type: str) -> str:
    """Return what a slot of this type holds for a converted value: for a container, its address."""
    return _address(_typed(code, c_type)) if _is_container_type(c_type) else code


def _declare(c_type: str, name: str, code: str) -> str:
    """Return the declaration of a name that only reads a value."""
    return f"{_slot_type(c_type)} {name} = {_stored(code, c_type)}"


def _element_read(container_type: str, ref: str) -> str:
    """Read the element a container ref points to; a cstr element is read as its char*, a row as an lvalue."""
    if _vec_row(container_type):
        return f"(**{ref})"
    return f"(char*)cstr_str({ref})" if container_type in _CSTR_CONTAINERS else f"*{ref}"


def _subscript_type(container_type: str) -> str | None:
    """Return the C type of `c[i]` for a list or a map, else None."""
    if types := _entry_types(container_type):
        return types[1]
    return _ELEMENT_OF_CONTAINER.get(container_type) if container_type.startswith("vec_") else None


# Dicts with tuple keys: map_<tuple class>_<value> -> (key, value). Filled by _map_of.
_TUPLE_KEYED: dict[str, tuple[str, str]] = {}
# Dicts of class instances: map_int_P_ptr and map_str_P_ptr -> P*. Filled by _register_instance_containers.
_INSTANCE_MAP_VALUES: dict[str, str] = {}


# The module's own classes whose instances may be keys. Filled by _find_key_classes for each conversion.
_KEY_CLASSES: set[str] = set()


def is_key_class(name: str) -> bool:
    """Report whether instances of a class may be dict keys and set elements."""
    return name.startswith((TUPLE_PREFIX, ENUM_PREFIX)) or name.removesuffix("*") in _KEY_CLASSES


def _register_instance_containers(class_name: str) -> None:
    """Name the containers that hold a class's instances by pointer: vec_P_ptr, map_int_P_ptr and map_str_P_ptr.

    The tables are module-wide; a name always means the same element type, so entries never conflict.
    """
    pointer, row = f"{class_name}*", f"vec_{class_name}_ptr"
    _ELEMENT_OF_CONTAINER[row] = pointer
    _ELEMENT_OF_CONTAINER[f"vec_{row}"] = row
    for key in ("int", "str"):
        _INSTANCE_MAP_VALUES[f"map_{key}_{class_name}_ptr"] = pointer
        _INSTANCE_MAP_VALUES[f"map_{key}_{row}"] = row
    if is_key_class(class_name):
        _ELEMENT_OF_CONTAINER[f"set_{class_name}_ptr"] = pointer


_SCALAR_TYPES = frozenset({"int", "double", "bool", "char*"})
_LITERALS = (ast.List, ast.Set, ast.Dict)
_BITWISE_OPS = (ast.BitAnd, ast.BitOr, ast.BitXor)
_PYTHON_SCALARS = {"int": "int", "double": "float", "bool": "bool", "char*": "str", "cstr": "str", "str": "str"}


def _canonical_type(c_type: str) -> str:
    """Return one name per type: `const char*` is `char*`."""
    return "char*" if c_type == "const char*" else c_type


# Builtins with no side effects: evaluating one twice gives the same value.
_PURE_BUILTINS = frozenset({"len", "abs", "min", "max", "ord"})


def _may_have_effects(expr: ast.expr) -> bool:
    """Whether evaluating expr calls anything other than a side-effect-free builtin, or makes a tuple."""
    return any(
        isinstance(n, ast.Call)
        and not (isinstance(n.func, ast.Name) and (n.func.id in _PURE_BUILTINS or n.func.id.startswith(TUPLE_PREFIX)))
        for n in ast.walk(expr)
    )


def _python_type(c_type: str) -> str:
    """Return the Python spelling of a converter type, for diagnostics."""
    c_type = _canonical_type(c_type)
    if c_type in _PYTHON_SCALARS:
        return _PYTHON_SCALARS[c_type]
    if c_type.startswith(("vec_", "set_")):
        element = _ELEMENT_OF_CONTAINER.get(c_type, c_type[4:])
        element = element if element == "char*" else element.rstrip("*")
        return f"{'list' if c_type.startswith('vec_') else 'set'}[{_python_type(element)}]"
    if c_type.startswith("map_"):
        if types := _entry_types(c_type):
            return f"dict[{', '.join(_python_type(t if t == 'char*' else t.rstrip('*')) for t in types)}]"
        _, key, value = c_type.split("_", 2)
        return f"dict[{_python_type(key)}, {_python_type(value)}]"
    return c_type


def _empty_call(expr: ast.expr) -> bool:
    """Whether expr is `set()`, `list()` or `dict()`: an empty container typed by the slot it fills."""
    return (
        isinstance(expr, ast.Call)
        and isinstance(expr.func, ast.Name)
        and expr.func.id in ("set", "list", "dict")
        and not expr.args
        and not expr.keywords
    )


def _literal_kind(expr: ast.expr) -> str:
    """Return how the C type of a literal, or of a call that makes an empty container, starts; '' for another value."""
    name = expr.func.id if _empty_call(expr) and isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) else ""
    kinds = {"list": "vec_", "dict": "map_", "set": "set_"}
    return kinds[name] if name else {ast.List: "vec_", ast.Dict: "map_", ast.Set: "set_"}.get(type(expr), "")


def _empty_kind(expr: ast.expr) -> str:
    """As _literal_kind, for an empty container only."""
    return _literal_kind(expr) if _is_empty(expr) else ""


def _in_place_ops(c_type: str) -> tuple[type[ast.operator], ...]:
    """Return the operators whose `x op= y` changes a str or container of a type."""
    kinds: dict[str, tuple[type[ast.operator], ...]]
    kinds = {"set_": _SET_OPS, "map_": (ast.BitOr,), "vec_": (ast.Add, ast.Mult)}
    return kinds.get(c_type[:4], (ast.Add,))


def _is_empty(expr: ast.expr) -> bool:
    """Whether expr is `[]`, `{}`, or a call that makes an empty container."""
    return (
        _empty_call(expr)
        or (isinstance(expr, ast.List) and not expr.elts)
        or (isinstance(expr, ast.Dict) and not expr.keys)
    )


def _names_container(expr: ast.expr) -> bool:
    return isinstance(expr, ast.Name) and expr.id in ("list", "dict", "set")


def _article(c_type: str) -> str:
    """Return the Python type of c_type with its indefinite article."""
    name = _python_type(c_type)
    return f"{'an' if name[0] in 'aeiou' else 'a'} {name}"


def _python_constant(expr: ast.expr) -> ast.Constant | None:
    """Return the number, str, bool or None an expression writes, perhaps with a minus sign; else None."""
    operand = expr.operand if isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.USub) else expr
    return operand if isinstance(operand, ast.Constant) else None


def _article_of(name: str) -> str:
    return f"{'an' if name[0] in 'AEIOUaeiou' else 'a'} {name}"


def _literal_slots(container_type: str) -> tuple[str | None, str | None]:
    """Return the (key, element) C types a literal of `container_type` holds; the key is None for a list or set."""
    if types := _entry_types(container_type):
        return types
    if container_type.startswith(("vec_", "set_")):
        return None, _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
    return None, None


# C11 keywords, plus C23 keywords and the stdbool.h macros. A Python name spelled like one is
# renamed; int, float and bool are refused when bound, since they also name Python types.
_C_KEYWORDS = frozenset(
    "auto break case char const continue default do double else enum extern float for goto if inline int long "
    "register restrict return short signed sizeof static struct switch typedef union unsigned void volatile while "
    "alignas alignof bool constexpr false nullptr static_assert thread_local true typeof typeof_unqual".split()
)
_PYTHON_TYPE_KEYWORDS = frozenset({"int", "float", "bool"})


_LIST_CONSUMERS = ("sum", "min", "max", "sorted")
_CONSUMERS = frozenset({*_LIST_CONSUMERS, "any", "all"})


def _refuse_generator_contexts(tree: ast.Module) -> None:
    """Refuse a generator expression that is not the one argument of a builtin in _CONSUMERS, or of join().

    C builds a list in its place, which gives Python's result where every element is consumed. any() and all()
    stop early, so their calls are marked: normalize_ast makes a generator expression a list comprehension.
    """
    consumed: set[int] = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute) and node.func.attr == "join":
            consumed |= {id(a) for a in node.args}
        elif (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id in _CONSUMERS
            and len(node.args) == 1
            and (not node.keywords or node.func.id in ("sorted", "min", "max"))
        ):
            consumed.add(id(node.args[0]))
            if isinstance(node.args[0], ast.GeneratorExp):
                setattr(node, "lazy", True)  # noqa: B010
    for node in ast.walk(tree):
        if isinstance(node, ast.GeneratorExp) and id(node) not in consumed:
            raise UnsupportedFeatureError(
                f"Generator expression {ast.unparse(node)} is only supported as the argument of "
                "sum(), min(), max(), sorted(), any() or all(), or of str.join(); use a list comprehension",
                SourceLocation.from_ast_node(node),
            )


_VIEW_METHODS = frozenset({"keys", "values", "items"})
# Set operators, and the methods that apply one to any iterable: into a new set, or into the set itself.
_SET_OPS: tuple[type[ast.operator], ...] = (ast.BitOr, ast.BitAnd, ast.Sub, ast.BitXor)
_SET_OPERATIONS = dict(zip(("union", "intersection", "difference", "symmetric_difference"), _SET_OPS))
_SET_UPDATES = dict(
    zip(("update", "intersection_update", "difference_update", "symmetric_difference_update"), _SET_OPS)
)
_SET_TESTS = frozenset({"issubset", "issuperset", "isdisjoint"})
_SET_READERS = frozenset({*_SET_OPERATIONS, *_SET_UPDATES, *_SET_TESTS})


_READS_VIEW = frozenset(
    {"len", "sum", "min", "max", "any", "all", "sorted", "list", "set", "dict", "enumerate", "zip", "bool"}
)
_SHOWS_VIEW = frozenset({"print", "str"})


def _refuse_kept_views(tree: ast.Module) -> None:
    """Refuse d.keys(), d.values() or d.items() unless it is read at once.

    A view follows its dict and equals no list; the list built for it would do neither.
    """
    if _VIEW_METHODS & {n.name for n in ast.walk(tree) if isinstance(n, ast.FunctionDef)}:
        return  # A class of the module has a method of that name.
    read: set[int] = set()
    for node in ast.walk(tree):
        readers: list[ast.expr] = []
        if isinstance(node, (ast.For, ast.comprehension)):
            readers = [node.iter]
        elif isinstance(node, (ast.If, ast.While, ast.IfExp)):
            readers = [node.test]
        elif isinstance(node, (ast.AugAssign, ast.Expr, ast.YieldFrom)):
            readers = [node.value]
        elif isinstance(node, ast.UnaryOp):
            readers = [node.operand]
        elif isinstance(node, ast.Compare):
            readers = [c for op, c in zip(node.ops, node.comparators) if isinstance(op, (ast.In, ast.NotIn))]
        elif isinstance(node, ast.FormattedValue):
            readers = [node.value] if not _is_view(node.value, "items") else []
        elif isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute):
            readers = node.args if node.func.attr in ("join", "extend", *_SET_READERS) else []
        elif isinstance(node, ast.Call) and isinstance(node.func, ast.Name):
            shows = node.func.id in _SHOWS_VIEW
            if shows or node.func.id in _READS_VIEW:
                readers = [a for a in node.args if not (shows and _is_view(a, "items"))]
        read.update(map(id, readers))
    for node in ast.walk(tree):
        if isinstance(node, ast.expr) and _is_view(node, *_VIEW_METHODS) and id(node) not in read:
            shown = ast.unparse(node)
            raise UnsupportedFeatureError(
                f"{shown} is only supported where it is read at once; use list({shown})",
                SourceLocation.from_ast_node(node),
            )


def _is_view(expr: ast.expr, *methods: str) -> bool:
    """Whether expr calls one of these dict methods without arguments."""
    return (
        isinstance(expr, ast.Call)
        and isinstance(expr.func, ast.Attribute)
        and expr.func.attr in methods
        and not (expr.args or expr.keywords)
    )


def _hoist_loop_calls(tree: ast.Module) -> None:
    """Bind a call or element a `for` loop iterates over to a name first, so the loop runs over a variable.

    A generator function is left alone: C collects it eagerly, which would run its side effects before the loop's.
    """
    generators = {
        node.name
        for node in ast.walk(tree)
        if isinstance(node, ast.FunctionDef)
        and any(isinstance(inner, (ast.Yield, ast.YieldFrom)) for inner in ast.walk(node))
    }
    count = 0
    for node in ast.walk(tree):
        for field in ("body", "orelse", "finalbody"):
            block = getattr(node, field, None)
            if not isinstance(block, list):
                continue
            hoisted: list[ast.stmt] = []
            for stmt in block:
                call = stmt.iter if isinstance(stmt, ast.For) else None
                if isinstance(
                    call, (ast.Subscript, ast.BinOp, ast.NamedExpr, ast.ListComp, ast.SetComp, ast.DictComp)
                ) or (
                    isinstance(call, ast.Call)
                    and not (isinstance(call.func, ast.Name) and call.func.id in ("range", *generators))
                    and not (isinstance(call.func, ast.Attribute) and call.func.attr in _VIEW_METHODS)
                ):
                    assert isinstance(stmt, ast.For)
                    name = f"__mgen_loop{count or ''}"
                    count += 1
                    hoisted.append(ast.copy_location(ast.Assign([ast.Name(name, ast.Store())], call), call))
                    stmt.iter = ast.copy_location(ast.Name(name, ast.Load()), call)
                hoisted.append(stmt)
            block[:] = hoisted


def _is_place(expr: ast.expr) -> bool:
    """Whether expr is a name, or a field or element reached from one."""
    while isinstance(expr, (ast.Attribute, ast.Subscript)):
        expr = expr.value
    return isinstance(expr, ast.Name)


def _named_functions(tree: ast.Module) -> set[str]:
    """Return the functions and classes a module defines, which replace the builtins of the same name."""
    return {s.name for s in tree.body if isinstance(s, (ast.FunctionDef, ast.ClassDef))}


def _later_parts(generators: list[ast.comprehension]) -> list[ast.expr]:
    """Return what a comprehension evaluates for each element of its first `for`, besides its result."""
    return [test for g in generators for test in g.ifs] + [g.iter for g in generators[1:]]


def _free_names(node: ast.AST) -> set[str]:
    """Return the names an expression reads, without those its comprehensions bind."""
    if isinstance(node, ast.Name):
        return {node.id}
    found: set[str] = set().union(*map(_free_names, ast.iter_child_nodes(node)))
    if isinstance(node, _COMPREHENSION_NODES):
        return (found - _comprehension_targets(node)) | _free_names(node.generators[0].iter)
    return found


def _refuse_unbound_targets(tree: ast.Module) -> None:
    """Refuse a comprehension that reads a name before its own later `for` binds it: Python raises NameError."""
    for node in ast.walk(tree):
        if not isinstance(node, _COMPREHENSION_NODES) or len(node.generators) < 2:
            continue
        bound: set[str] = set()
        for at, generator in enumerate(node.generators):
            targets = {n.id for n in ast.walk(generator.target) if isinstance(n, ast.Name)}
            unbound = _comprehension_targets(node) - bound
            early = _free_names(generator.iter) & unbound if at else set()
            bound |= targets
            early = early.union(*(_free_names(test) & (unbound - targets) for test in generator.ifs))
            if early:
                raise refusal(node, f"{ast.unparse(node)} reads '{sorted(early)[0]}' before its `for` binds it")


class _BuiltByComprehension(ast.NodeTransformer):
    """Rewrite list(x), set(x), dict(d) and the key= of a sort, min() or max() as comprehensions.

    `key=f` becomes `key=[f(item) for item in __mgen_unsorted]`; the caller fills in the list.
    """

    def __init__(self, tree: ast.Module) -> None:
        self._defined = _named_functions(tree)

    def visit_Call(self, node: ast.Call) -> ast.expr:
        shown = copy.deepcopy(node)
        self.generic_visit(node)
        if isinstance(node.func, ast.Attribute) and node.func.attr == "sort":
            return self._keyed(node)
        name = node.func.id if isinstance(node.func, ast.Name) else ""
        if name in self._defined:
            return node
        if name == "sorted":
            node = self._keyed(node)
            if len(node.args) == 1 and any(k.arg == "key" for k in node.keywords):
                node.args[0] = self._comprehension(ast.ListComp, node.args[0], shown)  # The copy that is sorted.
            return node
        if name in ("min", "max") and node.keywords:
            if len(node.args) > 1 and any(k.arg == "key" for k in node.keywords):
                node.args = [ast.copy_location(ast.List(node.args, ast.Load()), node)]
            setattr(node, "shown", shown)  # noqa: B010
            return self._keyed(node)
        if name not in ("list", "set", "dict") or node.keywords or len(node.args) > 1:
            return node
        built: ast.expr
        if not node.args:
            if name == "set":
                return node
            built = ast.List([], ast.Load()) if name == "list" else ast.Dict([], [])
        elif name == "dict":
            key, value = "__mgen_key", "__mgen_value"
            items = ast.Call(ast.Attribute(node.args[0], "items", ast.Load()), [], [])
            target = ast.Tuple([ast.Name(key, ast.Store()), ast.Name(value, ast.Store())], ast.Store())
            generator = ast.comprehension(target, items, [], 0)
            built = ast.DictComp(ast.Name(key, ast.Load()), ast.Name(value, ast.Load()), [generator])
        else:
            return self._comprehension(ast.ListComp if name == "list" else ast.SetComp, node.args[0], shown)
        return ast.fix_missing_locations(ast.copy_location(built, node))

    @staticmethod
    def _comprehension(kind: type[ast.ListComp | ast.SetComp], source: ast.expr, call: ast.Call) -> ast.expr:
        """Return `[item for item in source]`, or the set of the same; diagnostics show `call` in its place."""
        if isinstance(source, ast.GeneratorExp):
            built = kind(source.elt, source.generators)
        else:
            built = kind(ast.Name("__mgen_item", ast.Load()), [_each("__mgen_item", source)])
        setattr(built, "shown", call)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(built, call))

    def _keyed(self, call: ast.Call) -> ast.Call:
        for keyword in call.keywords:
            if keyword.arg != "key":
                continue
            key, name = keyword.value, "__mgen_item"
            item = ast.Name(name, ast.Load())
            if isinstance(key, ast.Constant) and key.value is None:
                call.keywords.remove(keyword)
                break
            if isinstance(key, ast.Lambda) and len(key.args.args) == 1:
                name, body = key.args.args[0].arg, key.body
            elif isinstance(key, ast.Name):
                body = ast.Call(key, [item], [])
            elif (
                isinstance(key, ast.Attribute)
                and key.attr == "get"
                and call.args
                and ast.unparse(call.args[0]) == ast.unparse(key.value)
            ):
                body = ast.Subscript(key.value, item, ast.Load())  # `max(d, key=d.get)`: every key is in `d`.
            elif isinstance(key, ast.Attribute) and isinstance(key.value, ast.Name) and key.value.id == "str":
                body = ast.Call(ast.Attribute(item, key.attr, ast.Load()), [], [])
            else:
                raise UnsupportedFeatureError(
                    f"key={ast.unparse(key)} is not supported: use a function's name, str.<method> or a lambda",
                    SourceLocation.from_ast_node(call),
                )
            keys = ast.ListComp(body, [_each(name, ast.Name("__mgen_unsorted", ast.Load()))])
            keyword.value = ast.fix_missing_locations(ast.copy_location(keys, key))
            break
        return call


def _each(name: str, source: ast.expr) -> ast.comprehension:
    """Return `for name in source`."""
    return ast.comprehension(ast.Name(name, ast.Store()), source, [], 0)


class _DeleteItems(ast.NodeTransformer):
    """Rewrite `del c[k]` as `c.pop(k)`, and `del c[i:j]` as a clear() of a part: their effects are modelled."""

    def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
        self.generic_visit(node)
        if isinstance(node.slice, ast.Slice) and isinstance(node.ctx, ast.Store):
            raise UnsupportedFeatureError(
                f"Assigning to the slice {ast.unparse(node)} is not supported", SourceLocation.from_ast_node(node)
            )
        return node

    def visit_Delete(self, node: ast.Delete) -> list[ast.stmt]:
        pops: list[ast.stmt] = []
        for target in node.targets:
            if not isinstance(target, ast.Subscript):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(node)} is not supported: del takes a list or dict element",
                    SourceLocation.from_ast_node(node),
                )
            method, given = "pop", [target.slice]
            if isinstance(part := target.slice, ast.Slice):
                method, given = "clear", []
                for bound in (part.lower, part.upper):  # Whether it is given, and its value.
                    given += [ast.Constant(bound is not None), bound or ast.Constant(0)]
                given.append(part.step or ast.Constant(1))
            pop = ast.Call(ast.Attribute(target.value, method, ast.Load()), given, [])
            pop.is_delete = True  # type: ignore[attr-defined]
            pops.append(ast.fix_missing_locations(ast.copy_location(ast.Expr(pop), node)))
        return pops


class _SetDefaults(ast.NodeTransformer):
    """Rewrite `d.setdefault(k, v).append(x)` as `if k not in d: d[k] = v` and `d[k].append(x)`.

    Left alone where `k` or `v` has effects, or a class of the program defines `setdefault`.
    """

    def __init__(self, tree: ast.Module) -> None:
        """Find the module's effect-free functions."""
        self._effects = EffectAnalysis(tree)
        self._active = not any(isinstance(n, ast.FunctionDef) and n.name == "setdefault" for n in ast.walk(tree))

    def visit_Expr(self, node: ast.Expr) -> ast.stmt | list[ast.stmt]:
        change = node.value
        made = change.func.value if isinstance(change, ast.Call) and isinstance(change.func, ast.Attribute) else None
        if (
            not self._active
            or not isinstance(change, ast.Call)
            or not isinstance(change.func, ast.Attribute)
            or not isinstance(made, ast.Call)
            or not isinstance(made.func, ast.Attribute)
            or made.func.attr != "setdefault"
            or len(made.args) != 2
            or made.keywords
            or not _is_place(made.func.value)
            or any(self._effects.in_expression(n, lambda _: False) for n in (made.func.value, *made.args))
        ):
            return node
        held, (key, value) = made.func.value, made.args

        def element(ctx: ast.expr_context) -> ast.Subscript:
            return ast.Subscript(copy.deepcopy(held), copy.deepcopy(key), ctx)

        missing = ast.Compare(copy.deepcopy(key), [ast.NotIn()], [copy.deepcopy(held)])
        change.func.value = element(ast.Load())
        store = ast.If(missing, [ast.Assign([element(ast.Store())], value)], [])
        for new in (store, node):
            for inner in ast.walk(new):
                if isinstance(inner, (ast.expr, ast.stmt)) and not hasattr(inner, "lineno"):
                    ast.copy_location(inner, node)
        return [store, node]


class _Unquote(ast.NodeTransformer):
    """Replace a quoted annotation, or a quoted part of one, by the expression it quotes."""

    def visit_Constant(self, node: ast.Constant) -> ast.expr:
        if not isinstance(node.value, str):
            return node
        quoted = ast.parse(node.value, mode="eval").body
        return ast.copy_location(quoted, node)


class _WithoutNone(ast.NodeTransformer):
    """Replace `C | None` and `Optional[C]` in an annotation by `C`, and `T | None` by the class that holds a T."""

    def __init__(self, classes: set[str]) -> None:
        self._classes = classes
        self.nullable: set[str] = set()
        self.types: dict[str, ast.expr] = {}  # class that holds a T or None -> T
        self.tuples = TupleTypes()

    def visit_BinOp(self, node: ast.BinOp) -> ast.expr:
        sides = [node.left, node.right]
        named = [side for side in sides if not (isinstance(side, ast.Constant) and side.value is None)]
        if isinstance(node.op, ast.BitOr) and len(named) == 2 and not isinstance(node.left, ast.BinOp):
            raise UnsupportedFeatureError(
                f"C backend does not support union types: {ast.unparse(node)}", SourceLocation.from_ast_node(node)
            )
        return self._class_or(node, named[0]) if isinstance(node.op, ast.BitOr) and len(named) == 1 else node

    def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
        name = node.value.id if isinstance(node.value, ast.Name) else getattr(node.value, "attr", "")
        if name == "Optional":
            return self._class_or(node, node.slice)
        self.generic_visit(node)
        if name in ("tuple", "Tuple"):
            elements = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
            return ast.copy_location(ast.Name(self.tuples.name(elements, node), ast.Load()), node)
        return node

    def _class_or(self, union: ast.expr, named: ast.expr) -> ast.expr:
        if isinstance(named, ast.Name) and named.id in self._classes:
            self.nullable.add(named.id)
            return named
        named = self.visit(named)
        if isinstance(named, ast.Name) and named.id in self.tuples.elements:
            self.nullable.add(named.id)
            return named
        if (name := class_for(named)) is None:
            raise UnsupportedFeatureError(
                f"C backend does not support the union type {ast.unparse(union)}; only an int, float, bool, str, "
                "list[T], dict[K, V], set[T] or an instance of a class of this module may be None",
                SourceLocation.from_ast_node(union),
            )
        self.types[name] = named
        return ast.copy_location(ast.Name(name, ast.Load()), union)


def _unquote_annotations(tree: ast.Module) -> None:
    """Unquote every annotation: `list["Node"]` was read as list[int]."""
    for node in ast.walk(tree):
        if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
            node.annotation = _Unquote().visit(node.annotation)
        elif isinstance(node, ast.FunctionDef) and node.returns is not None:
            node.returns = _Unquote().visit(node.returns)


def _imports_collections(tree: ast.Module) -> bool:
    return any(
        (isinstance(s, ast.ImportFrom) and s.module in ("collections", "typing"))
        or (isinstance(s, ast.Import) and any(a.name in ("collections", "typing") for a in s.names))
        for s in tree.body
    )


def _rename_c_keywords(tree: ast.Module) -> None:
    """Rename identifiers C would read differently: keywords, and bound names the C headers declare.

    `long = 3` emitted `long long long = 3`. A function named `pow` was folded into gcc's builtin
    and replaced libm's `pow` for the runtime too. Names the program only reads, such as `abs`
    in `abs(x)`, are the Python builtins and keep their spelling.

    Raises:
        UnsupportedFeatureError: The program binds int, float or bool.
    """
    bound: set[str] = {stmt.name for stmt in tree.body if isinstance(stmt, (ast.FunctionDef, ast.ClassDef))}
    for node in ast.walk(tree):
        name = None
        if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
            name = node.id
        elif isinstance(node, ast.arg):
            name = node.arg
        elif isinstance(node, ast.ExceptHandler):
            name = node.name
        elif isinstance(node, (ast.FunctionDef, ast.ClassDef)) and node.name in _C_KEYWORDS:
            name = node.name
        if name in _PYTHON_TYPE_KEYWORDS:
            raise UnsupportedFeatureError(
                f"Binding the name {name!r} is not supported", SourceLocation.from_ast_node(node)
            )
        if name:
            bound.add(name)
    library = C_RESERVED_NAMES & bound
    # A user's make_Point() is not the constructor of Point.
    methods_of = {
        s.name: [m.name for m in s.body if isinstance(m, ast.FunctionDef)]
        for s in tree.body
        if isinstance(s, ast.ClassDef)
    }
    generated = {f"{c}_{m}" for c, names in methods_of.items() for m in (*names, "new")} | {
        f"make_{c}" for c in methods_of
    }
    library |= generated & {stmt.name for stmt in tree.body if isinstance(stmt, ast.FunctionDef)}

    def renamed(name: str) -> str:
        reserved = (name in _C_KEYWORDS and name not in _PYTHON_TYPE_KEYWORDS) or name in library
        return f"__mgen_kw_{name}" if reserved else name

    top_level = {id(stmt) for stmt in tree.body}
    methods = _C_KEYWORDS
    # A dataclass field is declared as a name and read as an attribute; math.log and xs.index() are neither.
    fields = {
        stmt.target.id
        for cls in tree.body
        if isinstance(cls, ast.ClassDef)
        for stmt in cls.body
        if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name)
    }
    modules = {a.asname or a.name for n in ast.walk(tree) if isinstance(n, ast.Import) for a in n.names}
    not_fields = {id(n.func) for n in ast.walk(tree) if isinstance(n, ast.Call)} | {
        id(n)
        for n in ast.walk(tree)
        if isinstance(n, ast.Attribute) and isinstance(n.value, ast.Name) and n.value.id in modules
    }
    if not any(isinstance(n, ast.FunctionDef) and n.name == "union" for n in ast.walk(tree)):
        methods = methods - {"union"}  # The set method, which is not a C name.
    for node in ast.walk(tree):
        if isinstance(node, ast.Name):
            node.id = renamed(node.id)
        elif isinstance(node, ast.arg):
            node.arg = renamed(node.arg)
        elif isinstance(node, ast.ExceptHandler) and node.name:
            node.name = renamed(node.name)
        elif isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            # A method is emitted as Class_method, so only a keyword needs renaming there.
            if id(node) in top_level or node.name in _C_KEYWORDS:
                node.name = renamed(node.name)
        elif isinstance(node, ast.Attribute) and (
            node.attr in (methods if id(node) in not_fields else _C_KEYWORDS)
            or (node.attr in fields and id(node) not in not_fields)
        ):
            node.attr = renamed(node.attr)
        elif isinstance(node, ast.keyword) and node.arg:
            node.arg = renamed(node.arg)


@contextmanager
def _located(node: ast.AST) -> Iterator[None]:
    """Give a refusal raised within node the node's line, unless a nested statement already did."""
    try:
        yield
    except UnsupportedFeatureError as e:
        if e.context.location is None:
            e.context.location = SourceLocation.from_ast_node(node)
        raise


# Builtins that reach the generic call path: a call to one there would bind to a C function of the
# same name (libc round) or to nothing. len, bool, abs, any, all and print are handled with the runtime.
_FOLD_UNARY: dict[type, Any] = {
    ast.USub: operator.neg,
    ast.UAdd: operator.pos,
    ast.Not: operator.not_,
    ast.Invert: operator.invert,
}
_FOLD_BINARY: dict[type, Any] = {
    ast.Add: operator.add,
    ast.Sub: operator.sub,
    ast.Mult: operator.mul,
    ast.Div: operator.truediv,
    ast.FloorDiv: operator.floordiv,
    ast.Mod: operator.mod,
    ast.Pow: operator.pow,
    ast.LShift: operator.lshift,
    ast.RShift: operator.rshift,
    ast.BitAnd: operator.and_,
    ast.BitOr: operator.or_,
    ast.BitXor: operator.xor,
}
# Python type of a module constant -> the converter's type label and its C declaration.
_CONSTANT_TYPES: dict[type, tuple[str, str]] = {
    bool: ("bool", "static const bool"),
    int: ("int", "static const int"),
    float: ("double", "static const double"),
    str: ("char*", "static char* const"),
}


class NotConstantError(UnsupportedFeatureError):
    """A module variable's value that needs code to run; other errors of _fold_constant name a mistake in it."""


def _fold_constant(node: ast.expr, known: dict[str, Any]) -> Any:
    """Evaluate a module constant's initializer: scalar literals, earlier constants, and operators on them.

    C needs a constant expression at file scope, and a C `const` variable is not one, so the value is
    computed here. Raises UnsupportedFeatureError for anything else.
    """
    if isinstance(node, ast.Constant) and type(node.value) in _CONSTANT_TYPES:
        value = node.value
    elif isinstance(node, ast.Name) and node.id in known:
        value = known[node.id]
    elif isinstance(node, ast.UnaryOp) and type(node.op) in _FOLD_UNARY:
        operand = _fold_constant(node.operand, known)
        if isinstance(operand, str) and not isinstance(node.op, ast.Not):
            raise UnsupportedFeatureError(f"{ast.unparse(node)} raises TypeError")
        value = _FOLD_UNARY[type(node.op)](operand)
    elif isinstance(node, ast.BinOp) and type(node.op) in _FOLD_BINARY:
        left, right = _fold_constant(node.left, known), _fold_constant(node.right, known)
        if isinstance(left, str) or isinstance(right, str):
            # Only concatenation: `"-" * n` could be any size.
            if not (isinstance(node.op, ast.Add) and isinstance(left, str) and isinstance(right, str)):
                raise NotConstantError(f"{ast.unparse(node)} is not supported in a module constant")
        elif isinstance(node.op, (ast.Pow, ast.LShift)) and isinstance(right, int) and right > 64:
            raise UnsupportedFeatureError(f"{ast.unparse(node)} needs more than 64 bits")
        try:
            value = _FOLD_BINARY[type(node.op)](left, right)
        except (ArithmeticError, ValueError) as error:
            raise UnsupportedFeatureError(f"{ast.unparse(node)} raises {type(error).__name__}") from error
    else:
        raise NotConstantError(
            f"Module constant initializer {ast.unparse(node)} is not supported: use int, float, bool or str "
            "literals and operators on them"
        )
    if isinstance(value, int) and not isinstance(value, bool) and not -(2**63) <= value < 2**63:
        raise UnsupportedFeatureError(f"{ast.unparse(node)} needs more than 64 bits")
    if isinstance(value, float) and not math.isfinite(value):
        raise UnsupportedFeatureError(f"{ast.unparse(node)} is not finite")
    if type(value) not in _CONSTANT_TYPES:
        raise UnsupportedFeatureError(f"{ast.unparse(node)} gives a {type(value).__name__}")
    return value


def _c_literal(value: Any) -> str:
    """Spell a folded constant as a C literal."""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        return "(-9223372036854775807LL - 1)" if value == -(2**63) else f"{value}LL"
    if isinstance(value, float):
        return repr(value)
    return f'"{c_text(value)}"'


def _readable_names(message: str) -> str:
    """Return a diagnostic with the names of the source for those that the rewrites gave."""
    message = re.sub(rf"\b(?:(?:{STATICS}|self)\.)?(\w+){GLOBAL_FIELD}\b", r"\1", message)
    message = re.sub(r"\b(\w+)__each\b", r"\1", message.replace(PYTHON_MAIN, "main"))
    return readable_members(readable_streams(message).replace("__mgen_kw_", "").replace("__mgen_", ""))


def _is_main_guard(stmt: ast.stmt) -> bool:
    """Whether `stmt` is `if __name__ == "__main__":`."""
    test = stmt.test if isinstance(stmt, ast.If) else None
    return (
        isinstance(test, ast.Compare)
        and isinstance(test.left, ast.Name)
        and test.left.id == "__name__"
        and len(test.ops) == 1
        and isinstance(test.ops[0], ast.Eq)
        and isinstance(test.comparators[0], ast.Constant)
        and test.comparators[0].value == "__main__"
    )


# sys.stdlib_module_names is 3.10+; on 3.9 the common modules stand in.
_STDLIB_MODULES: frozenset[str] = frozenset(
    getattr(sys, "stdlib_module_names", None)
    or {
        "os",
        "sys",
        "re",
        "json",
        "random",
        "time",
        "datetime",
        "collections",
        "itertools",
        "functools",
        "string",
        "pathlib",
        "subprocess",
        "shutil",
        "io",
        "copy",
        "heapq",
        "bisect",
        "statistics",
        "operator",
    }
)
# Imports with no run-time effect in the translated program.
_TYPE_ONLY_MODULES = frozenset({"typing", "dataclasses", "enum", "__future__", "abc", "collections.abc", "math"})
_OS_PATH_PREDICATES = frozenset({"os.path.exists", "os.path.isfile", "os.path.isdir"})


# Methods of a list, dict or set that may drop an element or key.
_DROPPING_METHODS = frozenset({".pop", ".clear", ".remove", ".discard", *(f".{name}" for name in _SET_UPDATES)})

_CONTAINER_NODES = (ast.List, ast.Dict, ast.Set, ast.ListComp, ast.DictComp, ast.SetComp)


def _is_negative_int_literal(expr: ast.expr) -> bool:
    """Whether `expr` is `-k` for an int literal k > 0."""
    return (
        isinstance(expr, ast.UnaryOp)
        and isinstance(expr.op, ast.USub)
        and isinstance(expr.operand, ast.Constant)
        and type(expr.operand.value) is int
        and expr.operand.value > 0
    )


def _is_container_type(c_type: str) -> bool:
    """Whether a converter type label names a list, dict or set, which C holds by a pointer to its counted value."""
    return c_type.startswith(("vec_", "set_", "map_")) and not c_type.endswith("*")


def _vec_row(vec_type: str) -> str | None:
    """Return the container type that a list such as vec_vec_int or vec_map_str_int holds, else None."""
    return vec_type[4:] if vec_type.startswith("vec_") and _is_container_type(vec_type[4:]) else None


def _row_type(c_type: str) -> str | None:
    """Return the container type that a list or dict of containers holds, else None."""
    value = (_entry_types(c_type) or ("", ""))[1]
    return _vec_row(c_type) or (value if _is_container_type(value) else None)


def _rows(c_type: str) -> list[str]:
    """Return every container type that a container type holds, at any depth, from the outermost."""
    row = _row_type(c_type)
    return [row, *_rows(row)] if row else []


def _is_implemented(c_type: str) -> bool:
    """Report whether the backend implements a container type."""
    return bool(_ELEMENT_OF_CONTAINER.get(c_type) or _entry_types(c_type))


def _branches(expr: ast.IfExp | ast.BoolOp) -> list[ast.expr]:
    """The operands an `and`/`or` or conditional expression may yield."""
    return [expr.body, expr.orelse] if isinstance(expr, ast.IfExp) else list(expr.values)


def _builds_container(expr: ast.expr) -> bool:
    """Whether a container-typed `expr` yields a value rather than a variable: a call, literal, comprehension or slice."""
    return isinstance(expr, (ast.Call, *_LITERALS, ast.ListComp, ast.SetComp, ast.DictComp)) or (
        isinstance(expr, ast.Subscript) and isinstance(expr.slice, ast.Slice)
    )


_UNHANDLED_BUILTINS = frozenset(name for name in dir(builtins) if not name.startswith("_")) - {
    "len",
    "bool",
    "abs",
    "any",
    "all",
    "print",
}

# The values a dict may hold besides instances: the suffix of its label, and the C type.
_MAP_VALUES = {
    "int": "int",
    "double": "double",
    "bool": "bool",
    "str": "char*",
    **{row: row for row in ("vec_int", "vec_double", "vec_cstr", "vec_bool")},
}
_MAP_KEYS = {"int": "int", "double": "double", "str": "char*"}


def _map_value(suffix: str) -> str | None:
    """Return the C type of the values of a dict whose label ends in `suffix`."""
    nested = _is_container_type(suffix) and _is_implemented(suffix)
    return _MAP_VALUES.get(suffix) or (suffix if nested else None)


def _entry_types(map_type: str) -> tuple[str, str] | None:
    """Return the (key, value) C types of a dict type the backend implements, else None."""
    if map_type in _TUPLE_KEYED:
        return _TUPLE_KEYED[map_type]
    key, _, value = map_type.removeprefix("map_").partition("_")
    held = _INSTANCE_MAP_VALUES.get(map_type) or _map_value(value)
    if not map_type.startswith("map_") or key not in _MAP_KEYS or held is None:
        return None
    return _MAP_KEYS[key], held


def _map_of(key: str | None, value: str | None) -> str | None:
    """Return the label of a dict with these C types, or None if the backend does not implement it."""
    suffix = {"char*": "str"}.get(value or "") or str(value).replace("*", "_ptr")
    if suffix.endswith("_ptr") and value and value.endswith("*"):
        _register_instance_containers(value[:-1])
    if key and is_key_class(key):
        held = _map_value(suffix) or (value if suffix.endswith("_ptr") else None)
        if held is None:
            return None
        label = f"map_{key[:-1]}_{suffix}"
        if label in _INSTANCE_MAP_VALUES or _TUPLE_KEYED.get(label, (key, held)) != (key, held):
            raise UnsupportedFeatureError(f"two dict types of this module share the C name {label}: rename a class")
        _TUPLE_KEYED[label] = (key, held)
        return label
    label = f"map_{'str' if key == 'char*' else key}_{suffix}"
    return label if _entry_types(label) else None


def _is_immutable(expr: ast.expr) -> bool:
    """Report whether a default is a constant or a tuple of them, so that each call may build its own."""
    if isinstance(expr, ast.Attribute) and expr.attr.endswith(MEMBER + GLOBAL_FIELD):
        return True  # A member of an Enum.
    if isinstance(expr, ast.Name) and expr.id in STREAM_MODES:
        return True
    return _python_constant(expr) is not None or (isinstance(expr, ast.Tuple) and all(map(_is_immutable, expr.elts)))


def _is_unsupported_map(c_type: str) -> bool:
    """Report whether a label names a dict type the backend does not implement."""
    return c_type.startswith("map_") and _entry_types(c_type) is None


def _refuse_unsupported_map(c_type: str) -> None:
    """Refuse a dict type the backend does not implement."""
    if _is_unsupported_map(c_type):
        raise UnsupportedFeatureError(f"{_python_type(c_type)} is not supported")


# Python int operators the runtime checks for a result outside 64 bits.
_CHECKED_INT_OPS: dict[type[ast.operator], str] = {
    ast.Add: "multigen_add_int",
    ast.Sub: "multigen_sub_int",
    ast.Mult: "multigen_mul_int",
    ast.LShift: "multigen_lshift_int",
    ast.RShift: "multigen_rshift_int",
}

# math functions lowered to multigen_math.c, which follows CPython's error rules, by argument count.
_MATH_FLOAT_FUNCTIONS = {
    **dict.fromkeys(
        ("sqrt", "exp", "exp2", "expm1", "log2", "log10", "log1p", "sin", "cos", "tan", "asin", "acos")
        + ("atan", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh", "fabs", "cbrt", "degrees", "radians"),
        1,
    ),
    **dict.fromkeys(("atan2", "copysign", "fmod", "hypot", "pow"), 2),
}
_MATH_INT_FUNCTIONS = {"gcd": 2, "isqrt": 1, "factorial": 1}
_MATH_ROUNDING = ("floor", "ceil", "trunc")
_MATH_PREDICATES = ("isnan", "isinf", "isfinite")
_MATH_CONSTANTS = {
    "pi": "3.141592653589793",
    "e": "2.718281828459045",
    "tau": "6.283185307179586",
    "inf": "HUGE_VAL",
    "nan": "((double)NAN)",
}
_MATH_NAMES = frozenset(
    [*_MATH_FLOAT_FUNCTIONS, *_MATH_INT_FUNCTIONS, *_MATH_ROUNDING, *_MATH_PREDICATES, *_MATH_CONSTANTS, "log"]
)

# Operators whose repeated application commutes and never raises. An intermediate result outside
# 64 bits stops the program, so a loop's result is right in every order or the program stops.
_ORDER_FREE_OPS = (ast.Add, ast.Sub, ast.Mult, ast.BitOr, ast.BitAnd, ast.BitXor)
# Expression nodes that cannot raise or have side effects; BinOp is further limited to _ORDER_FREE_OPS.
_PURE_NODES = (
    ast.Name,
    ast.Constant,
    ast.BinOp,
    ast.UnaryOp,
    ast.Compare,
    ast.BoolOp,
    ast.IfExp,
    ast.Load,
    ast.operator,
    ast.unaryop,
    ast.cmpop,
    ast.boolop,
)

# 0.0 == -0.0, so both must hash alike; STC hashes a double's bytes.
_DOUBLE_KEY_HASH = {"double": ["#define i_hash(p) c_hash_n(&(double){*(p) == 0.0 ? 0.0 : *(p)}, sizeof(double))"]}
_VEC_OF_ELEMENT = {"int": "vec_int", "double": "vec_double", "char*": "vec_cstr", "bool": "vec_bool"}


@dataclass
class _Loop:
    """A loop being converted: where its unwind steps start, and the gotos its body needs."""

    unwind: int
    capture: int
    label: str = ""
    breaks: bool = False
    continues: bool = False
    has_else: bool = False  # A break must then jump past the else block too.


def _c_comment(text: str) -> str:
    """Wrap text in a C block comment; a */ in the text would end the comment early."""
    return "/* " + text.replace("*/", "* /").replace("\n", "\n * ") + " */"


def _is_range_call(expr: ast.expr) -> bool:
    return isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) and expr.func.id == "range"


_COMPREHENSION_NODES = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)


def _comprehension_targets(comp: ast.AST) -> set[str]:
    """Names a comprehension's `for` clauses bind."""
    generators = getattr(comp, "generators", [])
    return {n.id for g in generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}


def _names_needing_hoist(function: ast.FunctionDef) -> set[str]:
    """Collect locals first bound inside a block and referenced outside it.

    Python scopes them to the function; a C declaration at the binding site
    would end with the block. A for loop declares its own target in C, so
    occurrences inside a loop over that name are not references.
    """
    first_binding: dict[str, tuple[int, ...]] = {}
    occurrences: dict[str, list[tuple[int, ...]]] = {}

    def visit_expressions(node: ast.AST, path: tuple[int, ...], loop_names: frozenset[str]) -> None:
        # A comprehension's targets are local to it, so their occurrences there are not references.
        local = {
            id(n)
            for comp in ast.walk(node)
            if isinstance(comp, _COMPREHENSION_NODES)
            for n in ast.walk(comp)
            if isinstance(n, ast.Name) and n.id in _comprehension_targets(comp)
        }
        for inner in ast.walk(node):
            if isinstance(inner, ast.Name) and inner.id not in loop_names and id(inner) not in local:
                occurrences.setdefault(inner.id, []).append(path)

    def visit_block(stmts: list[ast.stmt], path: tuple[int, ...], loop_names: frozenset[str]) -> None:
        for stmt in stmts:
            targets = (
                stmt.targets
                if isinstance(stmt, ast.Assign)
                else [stmt.target]
                if isinstance(stmt, ast.AnnAssign)
                else []
            )
            for target in targets:
                if isinstance(target, ast.Name) and target.id not in loop_names:
                    first_binding.setdefault(target.id, path)
            if isinstance(stmt, ast.For) and isinstance(stmt.target, ast.Name):
                visit_expressions(stmt.iter, path, loop_names)
                visit_block(stmt.body, (*path, id(stmt.body)), loop_names | {stmt.target.id})
                visit_block(stmt.orelse, (*path, id(stmt.orelse)), loop_names)
                continue
            for value in vars(stmt).values():
                items = value if isinstance(value, list) else [value]
                if items and all(isinstance(item, ast.stmt) for item in items):
                    visit_block(items, (*path, id(value)), loop_names)
                    continue
                for item in items:
                    if isinstance(item, ast.ExceptHandler):
                        if item.type is not None:
                            visit_expressions(item.type, path, loop_names)
                        visit_block(item.body, (*path, id(item.body)), loop_names)
                    elif isinstance(item, ast.AST):
                        visit_expressions(item, path, loop_names)

    visit_block(function.body, (), frozenset())
    return assigned_names([function]) | {
        name
        for name, path in first_binding.items()
        if path and any(use[: len(path)] != path for use in occurrences.get(name, []))
    }


def _outliving_loop_targets(function: ast.FunctionDef) -> set[str]:
    """Collect for-loop targets that a read outside their loop can observe.

    Python leaves a for target bound after the loop; C scopes a for's declaration to the loop.
    A read observes the loop's binding if it follows the loop, before an unconditional rebinding
    in the loop's own block, or if it sits in an enclosing loop. A read inside another loop over
    the same name, unless that loop encloses this one, sees that loop's binding instead.
    """
    blocks: dict[int, list[ast.stmt]] = {}
    ancestors: dict[int, list[ast.AST]] = {}

    def visit(node: ast.AST, loops: list[ast.AST]) -> None:
        for _, value in ast.iter_fields(node):
            for item in value if isinstance(value, list) else [value]:
                if isinstance(item, ast.stmt) and isinstance(value, list):
                    blocks[id(item)] = value
                if isinstance(item, ast.For):
                    ancestors[id(item)] = loops
                if isinstance(item, ast.AST):
                    visit(item, [*loops, item] if isinstance(item, (ast.For, ast.While)) else loops)

    visit(function, [])
    loops = [n for n in ast.walk(function) if isinstance(n, ast.For)]
    comprehensions = [n for n in ast.walk(function) if isinstance(n, _COMPREHENSION_NODES)]

    def targets(loop: ast.For) -> set[str]:
        return {n.id for n in ast.walk(loop.target) if isinstance(n, ast.Name)}

    # Statements added by a rewrite share a line number, so the order of the tree stands for position.
    position: dict[int, int] = {}

    def number(node: ast.AST) -> None:
        position.setdefault(id(node), len(position))
        for child in ast.iter_child_nodes(node):
            number(child)

    number(function)

    def end(node: ast.AST) -> int:
        return max(position[id(n)] for n in ast.walk(node) if not isinstance(n, (ast.expr_context, ast.operator)))

    outliving = set()
    for loop in loops:
        for name in targets(loop):
            covered = {
                id(n)
                for other in loops
                if name in targets(other) and all(other is not outer for outer in ancestors[id(loop)])
                for stmt in (other.target, *other.body)
                for n in ast.walk(stmt)
            }
            # A comprehension's targets are local to it, but its first iterable is read outside it.
            for comp in comprehensions:
                if name in _comprehension_targets(comp):
                    outside = {id(n) for n in ast.walk(comp.generators[0].iter)}
                    covered |= {id(n) for n in ast.walk(comp)} - outside
            enclosing = {id(n) for outer in ancestors[id(loop)] for n in ast.walk(outer)}
            done = end(loop.body[-1])  # The loop's else block runs after it.
            block = blocks[id(loop)]
            rebound = next(
                (
                    end(stmt)
                    for stmt in block[block.index(loop) + 1 :]
                    if (
                        isinstance(stmt, ast.Assign)
                        and any(isinstance(t, ast.Name) and t.id == name for t in stmt.targets)
                    )
                    or (
                        isinstance(stmt, ast.AnnAssign)
                        and stmt.value
                        and isinstance(stmt.target, ast.Name)
                        and stmt.target.id == name
                    )
                ),
                len(position),
            )
            for n in ast.walk(function):
                if not (isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Load)) or id(n) in covered:
                    continue
                if id(n) in enclosing or done < position[id(n)] <= rebound:
                    outliving.add(name)
    return outliving


def _qualify_try_assigned(line: str, names: set[str]) -> str:
    """Declare a scalar local volatile if a try body assigns it."""
    match = _SCALAR_DECLARATION.match(line)
    if not match or match.group(3) not in names:
        return line
    indent, c_type, name = match.groups()
    # The pointer itself is what changes, so the qualifier follows the star.
    declared = f"{c_type} volatile" if c_type.endswith("*") else f"volatile {c_type}"
    return f"{indent}{declared} {name}{line[match.end() :]}"


# The runtime functions whose result is a temporary of the running statement, as multigen_scope.h wraps them.
_ALLOCATORS = re.findall(
    r"^#define (multigen_\w+)\(", (pathlib.Path(__file__).parent / "runtime" / "multigen_scope.h").read_text(), re.M
)
_TEMPORARIES = (
    *("mgen_temp_str", "mgen_str_copy", "mgen_text_slice", "mgen_text_index", "multigen_str_index"),
    *("mgen_temp_own", "mgen_temp_hold", "mgen_box_temp", "mgen_box_hold"),
)
_RELEASE = "mgen_temps_release(__mgen_scope.mark);"


def _annotate_constructors(tree: ast.Module) -> None:
    """Write `-> None` on each `__init__` that leaves it out."""
    for owner in ast.walk(tree):
        for node in owner.body if isinstance(owner, ast.ClassDef) else ():
            if isinstance(node, ast.FunctionDef) and node.name == "__init__" and node.returns is None:
                node.returns = ast.copy_location(ast.Constant(None), node)


def _own_expressions(stmt: ast.stmt) -> list[ast.expr]:
    """Return the expressions a statement evaluates itself, without those of the statements nested in it."""
    return [node for node in ast.iter_child_nodes(stmt) if isinstance(node, ast.expr)]


def _read_by_position(tree: ast.AST) -> tuple[set[str], set[str]]:
    """Name the variables, and the fields, that `x[i]` and len(x) read and `x += y` changes."""
    names: set[str] = set()
    fields: set[str] = set()
    for node in ast.walk(tree):
        read: ast.expr | None = None
        if isinstance(node, ast.Subscript):
            read = node.value
        elif isinstance(node, ast.Call) and called(node) == "len" and node.args:
            read = node.args[0]
        elif isinstance(node, ast.AugAssign) and isinstance(node.op, ast.Add):
            read = node.target
        if isinstance(read, ast.Name):
            names.add(read.id)
        elif isinstance(read, ast.Attribute):
            fields.add(read.attr)
    return names, fields


def _described_names(function: ast.FunctionDef) -> set[str]:
    """Name the variables whose text may have an mgen_text_t: only plain assignments store to them."""
    plain: set[int] = set()
    for node in ast.walk(function):
        targets = node.targets if isinstance(node, ast.Assign) else []
        targets = [node.target] if isinstance(node, (ast.AnnAssign, ast.AugAssign)) else targets
        plain |= {id(target) for target in targets}
    others = {
        n.id
        for n in ast.walk(function)
        if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store) and id(n) not in plain
    }
    others |= {n.name for n in ast.walk(function) if isinstance(n, ast.ExceptHandler) and n.name}
    return _read_by_position(function)[0] - others


def _owned_str_names(function: ast.FunctionDef, outliving: set[str]) -> set[str]:
    """Name the locals that must own their text if they are str.

    Two kinds need not: a name only ever bound to literals, and a loop target over a local container
    the loop body never names, whose elements stay put until the next iteration. A parameter that is
    stored to starts with a copy of the argument, so it always owns.
    """
    params = {a.arg for a in function.args.args}
    literals: set[int] = set()
    borrowed: set[int] = set()
    for node in ast.walk(function):
        if isinstance(node, ast.comprehension):
            borrowed |= {id(n) for n in ast.walk(node.target)}
        elif isinstance(node, (ast.Assign, ast.AnnAssign)):
            if node.value is None or (isinstance(node.value, ast.Constant) and isinstance(node.value.value, str)):
                literals |= {id(t) for t in (node.targets if isinstance(node, ast.Assign) else [node.target])}
        elif isinstance(node, ast.For):
            source = node.iter
            if isinstance(source, ast.Call) and isinstance(source.func, ast.Attribute):
                source = source.func.value
            if isinstance(source, ast.Name) and not any(
                isinstance(n, ast.Name) and n.id == source.id for stmt in node.body for n in ast.walk(stmt)
            ):
                borrowed |= {id(n) for n in ast.walk(node.target)}
    stores: dict[str, set[int]] = {}
    for node in ast.walk(function):
        if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
            stores.setdefault(node.id, set()).add(id(node))
    return {
        name
        for name, ids in stores.items()
        if name in params or not (ids <= literals or (ids <= borrowed and name not in outliving))
    }


def _walk_own_body(func: ast.FunctionDef) -> list[ast.AST]:
    """List the nodes of a function's body, excluding nested function and class bodies."""
    found: list[ast.AST] = []
    pending: list[ast.AST] = list(func.body)
    while pending:
        node = pending.pop()
        found.append(node)
        if not isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda)):
            pending.extend(ast.iter_child_nodes(node))
    return found


_LOCAL_DECLARATION = re.compile(r"^(\s*)([A-Za-z_]\w*\*?) (\w+)(?: = .*)?;$")


def _escape_struct_locals(lines: list[str], function: ast.FunctionDef) -> list[str]:
    """Keep non-scalar locals of a function with try in memory across longjmp.

    Covers every such local, not only those the try body names: `f(xs)` may
    change the object `xs` points to.
    """
    if not any(isinstance(node, ast.Try) for node in ast.walk(function)):
        return lines
    escaped: list[str] = []
    for line in lines:
        escaped.append(line)
        match = _LOCAL_DECLARATION.match(line)
        if match and match.group(2) not in _VOLATILE_SCALARS and match.group(2) not in _C_KEYWORDS:
            escaped.append(f"{match.group(1)}MGEN_ESCAPE(&{match.group(3)});")
    return escaped


SHOWN = "mgen_shown"  # The function that gives the text @dataclass makes, `mgen_shown_P`, starts with this.


class MultiGenPythonToCConverter:
    """Enhanced Python to C converter with MultiGen runtime integration."""

    def __init__(self, preferences: BackendPreferences | None = None) -> None:
        """Initialize converter with MultiGen runtime support.

        Args:
            preferences: Backend preferences for controlling code generation
        """
        # Initialize preferences
        if preferences is None:
            preferences = CPreferences()
        self.preferences = preferences

        # Initialize container code generator for generated mode
        self.container_generator = ContainerCodeGenerator()

        self.type_mapping = {
            "int": "int",
            "float": "double",
            "bool": "bool",
            "str": "char*",
            "None": "void",
            FILE_TYPE: "FILE*",
            "list": "vec_int",  # Default, will be specialized
            "dict": "map_str_int",  # Default, will be specialized
            "set": "set_int",  # Default, will be specialized
        }
        # Exception type mapping for try/except handling
        self._functions: dict[str, tuple[ast.FunctionDef, list[str]]] = {}  # Set with _valued.
        self._function_values: FunctionValues | None = None
        self._collections: Collections | None = None
        self._valued: dict[str, tuple[bool, bool]] = {}  # What rewrite_enums() returned.
        self._exits = False  # The program may raise SystemExit.
        self.exception_map = {
            EXIT: "MGEN_ERROR_EXIT",
            "Exception": "MGEN_ERROR_GENERIC",
            "AssertionError": "MGEN_ERROR_ASSERTION",
            "ValueError": "MGEN_ERROR_VALUE",
            "TypeError": "MGEN_ERROR_TYPE",
            "RuntimeError": "MGEN_ERROR_RUNTIME",
            "NotImplementedError": "MGEN_ERROR_NOT_IMPLEMENTED",
            "RecursionError": "MGEN_ERROR_RECURSION",
            "IndexError": "MGEN_ERROR_INDEX",
            "KeyError": "MGEN_ERROR_KEY",
            "ZeroDivisionError": "MGEN_ERROR_ZERO_DIVISION",
            "NameError": "MGEN_ERROR_NAME",
            "UnboundLocalError": "MGEN_ERROR_UNBOUND_LOCAL",
            "EOFError": "MGEN_ERROR_EOF",
            "OSError": "MGEN_ERROR_IO",
            "FileNotFoundError": "MGEN_ERROR_FILE_NOT_FOUND",
            "PermissionError": "MGEN_ERROR_PERMISSION",
        }
        self.container_system = CContainerSystem()
        self.current_function: str | None = None
        self.current_function_ast: ast.FunctionDef | None = None
        self.container_variables: dict[str, dict[str, Any]] = {}
        # Container types chosen during conversion; declarations are emitted after all bodies.
        self._used_containers: set[str] = set()
        self.variable_context: dict[str, str] = {}  # var_name -> c_type
        self.defined_structs: dict[str, dict[str, Any]] = {}
        self.iterator_variables: dict[str, str] = {}
        # Cleanup a `return` must run, innermost last: MGEN_TRY frame pops and file closes.
        self._unwind: list[str] = []
        self._finally: dict[int, int] = {}  # The length of _unwind at each try that has a finally block.
        # Enclosing loops, innermost last, and the number of enclosing MGEN_TRY blocks.
        self._loops: list[_Loop] = []
        self._capture_depth = 0
        self._caught_names: dict[str, str] = {}  # `as` names of the enclosing except blocks, with their locals
        self._handlers: list[str] = []  # caught-exception locals of the enclosing except blocks, innermost last
        self._open_files = dict(STREAM_MODES)  # The standard streams and with-bound handles -> mode
        self._math_modules: set[str] = set()  # names bound to the math module
        self._stdlib_modules: set[str] = set()  # names bound to other standard-library modules
        self._reads_arguments = False  # The module names sys.argv.
        self._not_implemented = False  # The module names NotImplementedError.
        self._exceptions = ExceptionClasses(ast.Module(body=[], type_ignores=[]))
        self._getters: dict[str, set[str]] = {}  # class -> its properties and class attributes, which are methods here
        self._has_statics = False  # Class attributes that change live in mgen_statics.
        self._module_classes: set[str] = set()
        self._hierarchy = Hierarchy(ast.Module(body=[], type_ignores=[]))
        self._class_operators = ClassOperators(self, self._hierarchy)
        self._functions_of_class: dict[str, str] = {}  # C functions made for sorting and printing instances.
        self._dispatched: set[tuple[str, str]] = set()  # (class, method) called through a dispatcher
        self._texts: dict[str, tuple[str, str]] = {}  # class whose text code takes: its function, and that one's self
        self._class_helpers: set[str] = set()  # the mgen_is_C and mgen_class_name that code calls
        self._signatures: dict[str, list[tuple[str, ast.expr | None]]] = {}  # `f`, `C` or `C.m` -> its parameters
        self._nullable: set[str] = set()  # classes that some annotation joins with None
        self._optional: OptionalValues | None = None  # set if an annotation joins another type with None
        self._tuples = TupleTypes()
        self.gives_none = False
        self._late: list[ast.stmt] = []  # classes and helpers added by define(), still to be converted
        self._late_structs: list[str] = []
        self._late_typedefs: list[str] = []
        self._key_classes: list[str] = []  # classes used as dict keys or set elements
        self._unhashable: dict[str, str] = {}  # class of the module -> why its instances cannot be keys
        self._not_none: set[str] = set()  # temporaries already checked for None
        self.named_tuples: set[str] = set()
        self._shared_classes: set[str] = set()  # classes whose instances are heap-allocated and held as P*
        self._math_names: dict[str, str] = {}  # names bound by `from math import`, to their math name
        self._closed_files: set[str] = set()  # handles whose with block has ended
        self.includes_needed: set[str] = set()
        self.use_runtime = True

        # NEW: Enhanced type inference engine
        self.type_engine = EnhancedTypeInferenceEngine()
        self.inferred_types: dict[str, InferredType] = {}

        # NEW: Nested container support
        self.nested_container_manager = NestedContainerManager()
        self.nested_containers: set[str] = set()  # Track which variables are nested containers

        # Track function return types for better inference
        self.function_return_types = {**RETURNS, POW_MOD: "int"}
        # function -> container params it mutates in place (copied in, written back)
        self._in_constructor = False  # A return in __init__ yields the struct being built.
        self._return_object = "return obj;"
        self._module_constants: dict[str, str] = {}  # name -> type label, seen by every function
        # function -> per-position param name when passed by pointer, else None
        self._param_types: dict[str, list[str]] = {POW_MOD: ["int"] * 3}  # free function -> C type of each parameter

        # String method converter (extracted for maintainability)
        self._string_converter = CStringMethodConverter()

        # Counter-based temp variable naming (replaces timestamp-based naming)
        # Maps prefix -> counter for generating sequential names like i0, i1, result0, etc.
        self._temp_var_counters: dict[str, int] = {}
        # Per-function: locals to declare at function scope, and their declarations.
        self._hoist: set[str] = set()
        self._owned_strs: set[str] = set()  # locals that own their text if they are str
        self._described: set[str] = set()  # locals that may have an mgen_text_t
        self._descriptions: set[str] = set()  # those that have one
        self._described_fields: set[str] = set()
        self._whole_fields: set[str] = set()  # float fields that may hold an int in Python
        self._borrowed_targets: set[str] = set()  # targets of the comprehensions being converted
        self._allocates = re.compile("")
        self._holding = False  # The running statement calls something that may release an instance it reads.
        self._releasing: set[str] = set()  # functions that may drop a reference a field or element holds
        self._borrowed_instances: set[str] = set()  # for targets that need no reference of their own
        self._bound_once: set[str] = set()  # locals whose C declaration is their only store
        self.commented: set[int] = set()  # The lines of statements to mark for `readable`, which adds their comments.
        self._effects = EffectAnalysis(ast.Module(body=[], type_ignores=[]))
        self._changes = self._effects  # The same without output: what may change an object.
        self._catches = False  # The module has a try, so which exception comes first can show.
        self._hoisted_decls: list[str] = []
        # Hoisted names declared so far, with their C type; for targets that are read after their loop.
        self._hoist_declared: dict[str, str] = {}
        self._outliving_targets: set[str] = set()

    def convert_code(self, source_code: str) -> str:
        """Convert Python source code to C code."""
        for table in (_KEY_CLASSES, _TUPLE_KEYED, _INSTANCE_MAP_VALUES):
            table.clear()
        try:
            tree = ast.parse(source_code)
            _annotate_constructors(tree)
            rewrite_type_aliases(tree)
            InferredTypes(tree).write()
            self._whole_fields = WholeFloats(tree).fields
            rewrite_heaps(tree)
            self.named_tuples = rewrite_named_tuples(tree)
            rewrite_formats(tree)
            rewrite_short_forms(tree)
            UnboundNames(tree)
            self._function_values = FunctionValues(tree)
            if _imports_collections(tree):
                _unquote_annotations(tree)
                self._collections = Collections(tree)
            self._reads_arguments = rewrite_streams(tree)
            if any(isinstance(n, ast.Name) and n.id == LINES for n in ast.walk(tree)):
                self._used_containers.add(RETURNS[LINES])
            rewritten = rewrite_matches(tree) | rewrite_arguments(tree)
            check_named(tree)
            _refuse_unbound_targets(tree)
            rewrite_chains(tree)
            self._exits = rewrite_exits(tree)
            if uses_exceptions(tree):
                _unquote_annotations(tree)
                self._exceptions = ExceptionClasses(tree)
                self.exception_map.update({name: str(code) for name, code in self._exceptions.codes.items()})
            if any(isinstance(n, (ast.Import, ast.ImportFrom)) and "enum" in ast.unparse(n) for n in tree.body):
                _unquote_annotations(tree)
                self._valued = rewrite_enums(tree)
            prepare(tree)
            self._getters, self._has_statics = rewrite_members(tree)
            rewrite_finally(tree)
            rewrite_sequences(tree)
            _refuse_kept_views(tree)
            reads_backwards = Reversed(tree)
            unpacking = Unpacking(tree)
            unpacking.pairs(tree)
            tree = _BuiltByComprehension(tree).visit(tree)
            _refuse_generator_contexts(tree)
            _unquote_annotations(tree)
            self._drop_none(tree)
            tree = _SetDefaults(tree).visit(_DeleteItems().visit(tree))
            tree = normalize_ast(tree)
            unpacking.rewrite(tree)
            reads_backwards.rewrite(tree)
            if self._optional is None and (
                rewritten or unpacking.changed or self._has_tuples(tree) or self._nests_containers(tree)
            ):
                self._optional = OptionalValues(self, {}, self._tuples)
            _rename_c_keywords(tree)
            self._hierarchy = Hierarchy(tree)
            self._hierarchy.rewrite(tree)
            self._class_operators = ClassOperators(self, self._hierarchy)
            if self._optional is None and (
                self._hierarchy.base or self._getters or self._valued or self._class_operators.active
            ):
                self._optional = OptionalValues(self, {}, self._tuples)  # It converts a value to its slot's class.
            _hoist_loop_calls(tree)
            if self._optional is not None:
                mark_module(tree)
            if self._valued:
                self._functions = parameters_by_c_name(tree)
            return self._convert_module(tree)
        except (UnsupportedFeatureError, TypeMappingError) as e:
            # The names the rewrites above introduce read as `item`, `key` and so on.
            e.args = tuple(self._readable(a) if isinstance(a, str) else a for a in e.args)
            raise
        except Exception as e:
            raise UnsupportedFeatureError(f"Failed to convert Python code: {e}") from e

    def is_row(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to a tuple, plain or named."""
        return c_type.endswith("*") and (c_type[:-1] in self._tuples.elements or c_type[:-1] in self.named_tuples)

    def _readable(self, message: str) -> str:
        if self._function_values is not None:
            message = self._function_values.readable(message)
        message = readable(self._class_operators.readable(message), self._tuples)
        return _readable_names(self._collections.readable(message) if self._collections else message)

    def _drop_none(self, tree: ast.Module) -> None:
        """Read `C | None` as C in every annotation, and `T | None` as the class that holds a T; both may be None."""
        classes = {n.name for n in tree.body if isinstance(n, ast.ClassDef)}
        without = _WithoutNone(classes)
        for node in ast.walk(tree):
            if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
                node.annotation = without.visit(node.annotation)
            elif isinstance(node, ast.FunctionDef) and node.returns is not None:
                node.returns = without.visit(node.returns)
        for held in dict_values(tree):  # d.get(k) makes a V | None.
            if (name := class_for(held)) is not None:
                without.types.setdefault(name, held)
        self._nullable = without.nullable | set(without.types)
        self._tuples = without.tuples
        self.gives_none = any(
            isinstance(n, ast.Call)
            and isinstance(n.func, ast.Attribute)
            and n.func.attr == "get"
            and (len(n.args) == 1 or any(isinstance(m, ast.Constant) and m.value is None for m in ast.walk(n)))
            for n in ast.walk(tree)
        )
        if self.gives_none:  # d.get(k) of a dict of tuples.
            self._nullable |= set(self._tuples.elements)
        if without.types or self._tuples.elements:
            declare(tree, without.types)
            for name in self._tuples.elements:
                made = self._tuples.source(name, name in self._nullable)
                tree.body[:0] = made[:1]
                tree.body.extend(made[1:])
            self._optional = OptionalValues(self, without.types, self._tuples)

    @staticmethod
    def _nests_containers(tree: ast.Module) -> bool:
        """Report whether a dict or set is an element of another container, so its literals need the slot's type."""

        def makes(node: ast.AST, names: tuple[str, ...], nodes: tuple[type[ast.AST], ...]) -> bool:
            named = isinstance(node, ast.Subscript) and isinstance(node.value, ast.Name) and node.value.id in names
            return named or isinstance(node, nodes)

        outer = [
            n for n in ast.walk(tree) if makes(n, ("list", "dict"), (ast.List, ast.Dict, ast.ListComp, ast.DictComp))
        ]
        inner = (ast.Dict, ast.Set, ast.DictComp, ast.SetComp)
        if any(isinstance(n, (ast.IfExp, ast.BoolOp)) and any(map(_is_empty, _branches(n))) for n in ast.walk(tree)):
            return True
        compared = [side for n in ast.walk(tree) if isinstance(n, ast.Compare) for side in (n.left, *n.comparators)]
        if any(
            _is_empty(n)
            for side in compared
            if isinstance(side, (ast.List, ast.Dict))
            for n in ast.walk(side)
            if n is not side and isinstance(n, ast.expr)
        ):
            return True
        return any(n is not top and makes(n, ("dict", "set"), inner) for top in outer for n in ast.walk(top))

    @staticmethod
    def _has_tuples(tree: ast.Module) -> bool:
        """Report whether a module builds a tuple, or takes one apart in a comprehension."""
        written: set[int] = set()  # annotations, and the forms that translate without a tuple
        for node in ast.walk(tree):
            for annotation in (getattr(node, "annotation", None), getattr(node, "returns", None)):
                if isinstance(annotation, ast.AST):
                    written |= {id(n) for n in ast.walk(annotation)}
            if isinstance(node, (ast.For, ast.comprehension)) and isinstance(node.target, ast.Tuple):
                if is_items(node.iter) and [type(e) for e in node.target.elts] == [ast.Name, ast.Name]:
                    written |= {id(node.iter), id(node.target)}
        return any(
            id(node) not in written
            and (
                isinstance(node, ast.Tuple)
                or (isinstance(node, ast.Call) and (is_items(node) or called(node) in ("enumerate", "zip")))
            )
            for node in ast.walk(tree)
        )

    def define(self, name: str) -> None:
        """Add the class of a tuple type to the module while its functions are being converted."""
        if self.gives_none:
            self._nullable.add(name)
        stmts = self._tuples.source(name, self.gives_none)
        module = ast.Module(body=stmts, type_ignores=[])
        saved = self.current_function, self.current_function_ast
        for stmt in stmts:
            if isinstance(stmt, ast.ClassDef):
                self._module_classes.add(stmt.name)
                self._shared_classes.add(stmt.name)
                self.type_mapping[stmt.name] = f"{stmt.name}*"
        self._map_instance_containers(module)
        self._record_signatures(module)
        for stmt in stmts:
            if isinstance(stmt, ast.ClassDef):
                self._register_class(stmt)
                fields = self.defined_structs[stmt.name]["instance_vars"]
                self._late_structs.append(self._generate_struct_definition(stmt.name, fields))
                self._late_structs += [f"{p}" for p in self._class_prototypes(stmt)]
                self._late_typedefs.append(f"typedef struct {stmt.name} {stmt.name};")
            elif isinstance(stmt, ast.FunctionDef):
                self._declare_late(stmt)
        self._late.extend(stmts)
        self.current_function, self.current_function_ast = saved

    def _declare_late(self, stmt: ast.FunctionDef) -> None:
        """Declare a function that is added to the module while its functions are being converted."""
        signature, return_type, params = self._function_signature(stmt)
        self.function_return_types[stmt.name] = return_type
        self._param_types[stmt.name] = [c_type for c_type, _ in params]
        self._late_structs.append(f"{signature};")

    def _record_signatures(self, module: ast.Module) -> None:
        """Record each function's, constructor's and method's parameters, and their defaults, for its calls."""
        for stmt in module.body:
            if isinstance(stmt, ast.FunctionDef):
                self._signatures[stmt.name] = Parameters(stmt.args)
            elif isinstance(stmt, ast.ClassDef):
                base = self._hierarchy.base.get(stmt.name)
                if base:  # What it does not define itself.
                    for method_name in {m for c in self._hierarchy.line(base) for m in self._hierarchy.methods(c)}:
                        self._signatures[f"{stmt.name}.{method_name}"] = self._signatures[f"{base}.{method_name}"]
                    if base in self._signatures:
                        self._signatures[stmt.name] = self._signatures[base]
                if self._is_dataclass(stmt):
                    fields = dict(self._signatures[base]) if base and base in self._signatures else {}
                    fields |= {
                        s.target.id: self._field_default(s.value)
                        for s in stmt.body
                        if isinstance(s, ast.AnnAssign)
                        and isinstance(s.target, ast.Name)
                        and field_option(s.value, "init")
                    }
                    self._signatures[stmt.name] = list(fields.items())
                for method in self._extract_methods(stmt):
                    self._signatures[f"{stmt.name}.{method.name}"] = Parameters(method.args, skip=1)
                    if method.name == "__init__":
                        self._signatures[stmt.name] = Parameters(method.args, skip=1)

    def _field_default(self, value: ast.expr | None) -> ast.expr | None:
        """Return a dataclass field's default; `field(default_factory=C)` gives the call `C()`."""
        if not (isinstance(value, ast.Call) and ast.unparse(value.func) in ("field", "dataclasses.field")):
            return value
        given = {(k.arg or "").removeprefix("__mgen_kw_"): k.value for k in value.keywords}
        given = {name: v for name, v in given.items() if name not in ("init", "repr", "compare")}
        if not given and value.keywords:
            return None
        if len(given) == 1 and "default" in given:
            return given["default"]
        factory = given.get("default_factory")
        made: ast.expr | None = None
        if len(given) == 1 and isinstance(factory, ast.Name):
            made = ast.Call(factory, [], [])
            if factory.id in ("list", "dict"):
                made = ast.List([], ast.Load()) if factory.id == "list" else ast.Dict([], [])
        if made is None or self._has_effects(made):
            with _located(value):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(value)} is not supported: use default=, or default_factory= with list, dict, set or a "
                    "class whose __init__ has no effects"
                )
        setattr(made, "fresh", True)  # noqa: B010  # Evaluated for each instance, unlike other defaults.
        return ast.fix_missing_locations(ast.copy_location(made, value))

    def _with_every_argument(self, call: ast.Call) -> ast.Call:
        """Return a call of the module's own function with each argument in its position, defaults included."""
        if isinstance(call.func, ast.Name):
            signature = self._signatures.get(call.func.id)
        elif isinstance(call.func, ast.Attribute):
            signature = self._signatures.get(f"{self._struct_of(call.func.value)}.{call.func.attr}")
        else:
            signature = None
        if getattr(call, "complete", False):
            return call
        limited, shown = isinstance(signature, Parameters), call
        spreads = any(isinstance(a, ast.Starred) for a in call.args) or any(k.arg is None for k in call.keywords)
        if spreads or getattr(signature, "collects", False) or getattr(signature, "gathers", False):
            if signature is None:
                raise UnsupportedFeatureError(
                    f"{shown_call(shown)}: `*` or `**` is only supported in calls of the module's functions, classes and methods"
                )
            call = self._without_stars(call, signature)
        if signature is None or (not call.keywords and len(call.args) == len(signature) and not limited):
            return call
        if isinstance(signature, Parameters):
            by_name = next((n for n, _ in signature[: signature.unnamed] if n in {k.arg for k in call.keywords}), None)
            if by_name is not None:
                raise UnsupportedFeatureError(f"{shown_call(shown)}: '{by_name}' is positional-only")
            if len(call.args) > signature.positional:
                raise UnsupportedFeatureError(
                    f"{shown_call(shown)} gives {len(call.args)} positional arguments; "
                    f"{ast.unparse(call.func)} takes {signature.positional}"
                )
        named = {k.arg: k.value for k in call.keywords}
        args = list(call.args)
        for name, default in signature[len(args) :]:
            value = named.pop(name, None)
            if value is None:
                if default is None:
                    raise UnsupportedFeatureError(f"{shown_call(shown)} gives no value for '{name}'")
                if not _is_immutable(default) and not getattr(default, "fresh", False):
                    raise UnsupportedFeatureError(
                        f"The default {ast.unparse(default)} of '{name}' is not supported: use a number, str, bool or None"
                    )
                value = default
            args.append(value)
        if named or len(args) > len(signature):
            raise UnsupportedFeatureError(f"{shown_call(shown)} gives an argument that {ast.unparse(call.func)} lacks")
        given = [k.value for k in call.keywords if not isinstance(k.value, ast.Name)]
        given = [v for v in given if any(isinstance(n, (ast.Name, ast.Call)) for n in ast.walk(v))]
        if [a for a in args if any(a is g for g in given)] != given and any(map(self._has_effects, given)):
            raise UnsupportedFeatureError(
                f"{shown_call(shown)}: give arguments that have effects in the order of the parameters"
            )
        made = ast.copy_location(ast.Call(call.func, args, []), call)
        setattr(made, "complete", True)  # noqa: B010
        return made

    def _without_stars(self, call: ast.Call, signature: list[tuple[str, ast.expr | None]]) -> ast.Call:
        """Replace each `*xs` of a call by the arguments it gives, and collect those of `*args` in a list."""
        assert self._optional is not None
        for arg in call.args:
            if isinstance(arg, ast.Starred) and isinstance(arg.value, ast.NamedExpr):
                self._declare_named(arg.value)
        for keyword in call.keywords:
            if keyword.arg is None and isinstance(keyword.value, ast.NamedExpr):
                self._declare_named(keyword.value)
        if not isinstance(signature, Parameters):
            names = [ast.arg(name) for name, _ in signature]
            defaults = [d if d is not None else ast.Name(REQUIRED, ast.Load()) for _, d in signature]
            signature = Parameters(ast.arguments([], names, None, [], [], None, defaults))
        return arranged(
            call,
            signature,
            lambda expr: self._known_type(expr) or "",
            self._optional.elements_of,
            lambda: self._generate_temp_var_name("__mgen_each"),
        )

    def _may_be_none(self, expr: ast.expr) -> bool:
        """Report whether an expression whose field or method is used may be None instead of an instance."""
        if isinstance(expr, ast.Name) and (expr.id in ("self", STATICS) or expr.id in self._not_none):
            return False
        if isinstance(expr, ast.Call) and cast_to(expr):
            return isinstance(expr.func, ast.Name) and expr.func.id.startswith(UP) and self._may_be_none(expr.args[0])
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) and expr.func.id in self.defined_structs:
            return False
        return self._struct_of(expr) in self._nullable

    def _some(self, expr: ast.expr, code: str, attribute: str) -> str:
        """Return an instance about to have `attribute` used, checked if it may be None."""
        return f'MGEN_SOME({code}, "{attribute}")' if self._may_be_none(expr) else code

    def _convert_module(self, node: ast.Module) -> str:
        """Convert a Python module to C code."""
        parts = []

        # NEW: Phase 0 - Enhanced type inference (multi-pass analysis)
        self.inferred_types = self.type_engine.analyze_module(node)
        self._effects = EffectAnalysis(node)
        self._changes = EffectAnalysis(node, output=False)
        self._described_fields = _read_by_position(node)[1]
        self._catches = any(isinstance(n, ast.Try) for n in ast.walk(node))
        self._not_implemented = any(isinstance(n, ast.Name) and n.id == "NotImplementedError" for n in ast.walk(node))

        # Get inference statistics for debugging
        self.type_engine.get_inference_statistics()
        # Debug: Could log stats here if needed

        # Check for comprehensions to enable STC support
        self.uses_comprehensions = self._uses_comprehensions(node)

        # First pass: check for string methods to populate includes_needed
        self._detect_string_methods(node)

        # First pass: process imports for include generation
        self._detect_imports(node)

        # First pass: detect type casts for include generation
        self._detect_type_casts(node)

        # First pass: detect container variables to generate STC declarations
        self._detect_container_variables(node)

        # Add includes
        parts.extend(self._generate_includes())
        parts.append("")

        # Check container mode preference
        container_mode = self.preferences.get("container_mode", "runtime")
        if container_mode != "runtime":
            # The generated templates fell behind the converter: programs with containers did not build.
            raise UnsupportedFeatureError(
                f"container_mode={container_mode} is not supported by the C backend; use the default, runtime"
            )

        # Container declarations go here, but are generated after the bodies that choose the types.
        declarations_at = len(parts)

        # Declarations come before any code, so definition order in the source does not matter:
        # forward typedefs, structs in field-dependency order, then every function's prototype.
        classes = [stmt for stmt in node.body if isinstance(stmt, ast.ClassDef)]
        self._module_classes = {cls.name for cls in classes}
        self._shared_classes = set(self._module_classes)
        self.type_mapping.update({name: f"{name}*" for name in self._shared_classes})
        self._hold_shared_classes()
        self._find_key_classes()
        self._map_instance_containers(node)
        constants = self._module_constant_declarations(node)
        for cls in classes:
            with _located(cls):
                self._register_class(cls)
        self._cyclic_classes = self._classes_in_cycles()
        struct_defs = {
            cls.name: self._generate_struct_definition(cls.name, self.defined_structs[cls.name]["instance_vars"])
            for cls in classes
        }
        # Forward typedefs go in the header block, before containers of instance pointers.
        typedefs = [f"typedef struct {cls.name} {cls.name};" for cls in classes]
        self._releasing = self._releasing_functions(node)
        self._record_signatures(node)
        parts.extend(self._ordered_structs(struct_defs))
        drops_at = len(parts)
        prototypes = []
        for stmt in node.body:
            with _located(stmt):
                if isinstance(stmt, ast.FunctionDef):
                    signature, return_type, params = self._function_signature(stmt)
                    self.function_return_types[stmt.name] = return_type
                    self._param_types[stmt.name] = [c_type for c_type, _ in params]
                    prototypes.append(f"{signature};")
                elif isinstance(stmt, ast.ClassDef):
                    prototypes.extend(self._class_prototypes(stmt))
        for cls in classes:
            with _located(cls):
                self._inherit(cls.name)
        if prototypes:
            parts.extend([*prototypes, ""])
        if self._exceptions.instances:
            for name in sorted(self._exceptions.instances):
                self.function_return_types[f"{CAUGHT}{name}"] = f"{name}*"
                self._param_types[f"{CAUGHT}{name}"] = []
                parts.append(f"#define {CAUGHT}{name}() (({name}*)mgen_caught_object())")
            parts.append("")
        if self._exceptions.codes:
            names = ", ".join(f'"__main__.{name}"' for name in self._exceptions.codes)
            parts.extend([f"static const char* const mgen_exception_names[] = {{{names}}};", ""])
        if self._has_statics:
            parts.extend([f"static {STATICS_CLASS}* {STATICS} = NULL;", ""])
        str_functions = [name for name, c_type in self.function_return_types.items() if c_type == "char*"]
        allocators = "|".join([*_ALLOCATORS, *_TEMPORARIES, *str_functions])
        self._allocates = re.compile(rf"\b(?:{allocators})\(")
        if constants:
            parts.extend([*constants, ""])

        # Convert functions and classes
        main_given = any(isinstance(stmt, ast.FunctionDef) and stmt.name == "main" for stmt in node.body)
        bodies_at = len(parts)
        helpers: dict[str, ast.FunctionDef] = {}
        for stmt in node.body:
            if self._optional is not None and isinstance(stmt, ast.FunctionDef) and is_helper(stmt.name):
                helpers[stmt.name] = stmt
                continue
            with _located(stmt):
                if isinstance(stmt, ast.Import):
                    # Process import statements (may add includes)
                    self._process_import(stmt)
                elif isinstance(stmt, ast.ImportFrom):
                    # Process from...import statements (may add includes)
                    self._process_from_import(stmt)
                elif isinstance(stmt, ast.FunctionDef):
                    parts.append(self._convert_function(stmt))
                    parts.append("")
                elif isinstance(stmt, ast.ClassDef):
                    code = self._convert_class(stmt)
                    if code:
                        parts.extend([code, ""])

        if not main_given:
            parts.append(self._generate_main_function())
        self._convert_generated(parts, bodies_at, helpers)
        unused = {name for name in helpers if name in self.function_return_types}
        parts = [part for part in parts if not any(f" {name}(" in part for name in unused)]
        late = [line for line in self._late_structs if not any(f" {name}(" in line for name in unused)]
        typedefs += self._late_typedefs

        self._record_used_containers()
        containers: list[str] = []
        if self._uses_containers(node) or self.uses_comprehensions or self.container_variables or self._used_containers:
            if container_mode == "generated":
                containers = [*self._generate_inline_containers(), ""]
            else:
                containers = [*self._generate_container_declarations(), ""]
        dispatch, dispatchers = self._dispatch_definitions()
        parts.extend(dispatchers)
        parts[drops_at:drops_at] = [*late, *self._destroy_definitions(), *dispatch, *self._key_definitions()]
        parts[declarations_at:declarations_at] = typedefs + containers
        parts.extend(self._own_key_definitions())

        if any(NUL in part for part in parts):
            parts.append("__attribute__((constructor)) static void mgen_note_nul(void) { mgen_nul_seen = true; }\n")
        return count_calls(
            _widen_python_int("\n".join(parts)), PYTHON_MAIN not in self.function_return_types and main_given
        )

    def _convert_generated(self, parts: list[str], bodies_at: int, helpers: dict[str, ast.FunctionDef]) -> None:
        """Convert the classes added late, and each helper that converted code calls; leave the others in `helpers`."""
        while True:
            for stmt in self._late:
                if isinstance(stmt, ast.ClassDef):
                    parts.extend([self._convert_class(stmt), ""])
                elif isinstance(stmt, ast.FunctionDef):
                    helpers[stmt.name] = stmt
            self._late = []
            code = [*parts[bodies_at:], *self._functions_of_class.values()]
            used = next((n for n in helpers if any(f"{n}(" in part for part in code)), None)
            if used is None:
                return
            parts.extend([self._convert_function(helpers.pop(used)), ""])

    def _module_constant_declarations(self, node: ast.Module) -> list[str]:
        """Declare module-level scalar constants, and refuse any other module-level statement.

        Statements other than definitions, imports and constants used to be dropped without a word.
        """
        values: dict[str, Any] = {}
        declarations = []
        for stmt in node.body:
            with _located(stmt):
                if isinstance(stmt, (ast.FunctionDef, ast.ClassDef, ast.Import, ast.ImportFrom, ast.Pass)):
                    continue
                if isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Constant):
                    continue  # A docstring or other bare literal does nothing.
                if _is_main_guard(stmt):
                    assert isinstance(stmt, ast.If)
                    call = stmt.body[0].value if len(stmt.body) == 1 and isinstance(stmt.body[0], ast.Expr) else None
                    is_main_call = (
                        isinstance(call, ast.Call)
                        and isinstance(call.func, ast.Name)
                        and call.func.id == "main"
                        and not call.args
                        and not call.keywords
                    )
                    if not is_main_call or stmt.orelse:
                        raise UnsupportedFeatureError('The `if __name__ == "__main__":` block may only call main()')
                    continue
                target: ast.expr | None = None
                if isinstance(stmt, ast.AnnAssign) and stmt.value is not None:
                    target = stmt.target
                elif isinstance(stmt, ast.Assign) and len(stmt.targets) == 1:
                    target = stmt.targets[0]
                if not isinstance(target, ast.Name) or target.id in values:
                    raise UnsupportedFeatureError(
                        f"Module-level {type(stmt).__name__} statements are not supported; "
                        "only assignments to a name, definitions and imports are"
                    )
                assert isinstance(stmt, (ast.AnnAssign, ast.Assign)) and stmt.value is not None
                if is_typevar_call(stmt.value):
                    raise UnsupportedFeatureError(f"TypeVar '{target.id}' is not supported: use concrete types")
                value = _fold_constant(stmt.value, values)
                annotated = ast.unparse(stmt.annotation) if isinstance(stmt, ast.AnnAssign) else None
                if annotated is not None and annotated != type(value).__name__:
                    raise UnsupportedFeatureError(
                        f"Module constant '{target.id}' is annotated {annotated} but holds the {type(value).__name__} "
                        f"{value!r}"
                    )
                values[target.id] = value
                label, declaration = _CONSTANT_TYPES[type(value)]
                self._module_constants[target.id] = label
                declarations.append(f"{declaration} {target.id} = {_c_literal(value)};")
        return declarations

    def _detect_string_methods(self, node: ast.AST) -> None:
        """Pre-scan AST to detect string usage for include generation.

        Includes are emitted from this pre-scan, so anything discovered later
        during expression conversion never reaches the generated file. F-strings
        lower to multigen_sprintf_string and multigen_int_to_string, and were
        relying on implicit declarations, which -std=c11 rejects.
        """
        for child in ast.walk(node):
            if isinstance(child, ast.Call) and isinstance(child.func, ast.Attribute):
                method_name = child.func.attr

                # Check if this looks like a string method call
                if method_name in RESULTS:
                    # For pre-scan, we're more liberal - assume any call to these methods is a string method
                    self.includes_needed.add('#include "multigen_string_ops.h"')
                    break  # Only need to add it once

        for child in ast.walk(node):
            if isinstance(child, ast.JoinedStr):
                self.includes_needed.add('#include "multigen_string_ops.h"')
                self.includes_needed.add("#include <string.h>")
                break

    def _detect_imports(self, node: ast.Module) -> None:
        """Pre-scan module to detect imports and add necessary includes.

        Args:
            node: Module node to scan
        """
        for stmt in node.body:
            with _located(stmt):
                if isinstance(stmt, ast.Import):
                    self._process_import(stmt)
                elif isinstance(stmt, ast.ImportFrom):
                    self._process_from_import(stmt)

    def _detect_type_casts(self, node: ast.Module) -> None:
        """Pre-scan module to detect type casts and add necessary includes.

        Args:
            node: Module node to scan
        """
        for child in ast.walk(node):
            if isinstance(child, ast.Call) and isinstance(child.func, ast.Name):
                func_name = child.func.id
                # Check for str() calls which need multigen_string_ops.h
                if func_name == "str":
                    self.includes_needed.add('#include "multigen_string_ops.h"')
                    # No need to continue scanning once we found it
                    break

    def _process_import(self, node: ast.Import) -> None:
        """Process import statement and add necessary C includes.

        Args:
            node: Import statement node

        Example:
            import math  →  adds #include <math.h> to includes_needed
            import typing  →  ignored (type-only import)
        """
        for alias in node.names:
            module_name = alias.name

            # Handle standard library modules that need C includes
            if module_name == "math":
                self.includes_needed.add('#include "multigen_math.h"')
                self._math_modules.add(alias.asname or "math")
            elif module_name.split(".")[0] in _STDLIB_MODULES and module_name not in _TYPE_ONLY_MODULES:
                # `import os.path` binds `os`.
                self._stdlib_modules.add(alias.asname or module_name.split(".")[0])
            # typing, dataclasses, etc. are type-only imports - no C equivalent needed
            # Local module imports would need generated headers, but not implemented yet

    def _process_from_import(self, node: ast.ImportFrom) -> None:
        """Process from...import statement and add necessary C includes.

        Args:
            node: ImportFrom statement node

        Example:
            from math import sqrt  →  adds #include <math.h>
            from typing import NamedTuple  →  ignored (type-only)
            from dataclasses import dataclass  →  ignored (type-only)
        """
        if not node.module:
            return  # from __future__ import ... or relative imports

        module_name = node.module

        # Handle standard library modules that need C includes
        if module_name == "math":
            self.includes_needed.add('#include "multigen_math.h"')
            for alias in node.names:
                if alias.name not in _MATH_NAMES:
                    raise UnsupportedFeatureError(f"math.{alias.name} is not supported")
                self._math_names[alias.asname or alias.name] = alias.name
        elif module_name.split(".")[0] in _STDLIB_MODULES and module_name not in _TYPE_ONLY_MODULES:
            # Emitted as a bare C call, such a name linked to nothing or to an unrelated libc function.
            names = ", ".join(alias.name for alias in node.names)
            raise UnsupportedFeatureError(f"from {module_name} import {names} is not supported")
        # typing, dataclasses, etc. are type-only imports - no C equivalent needed
        # Local module imports would need generated headers, but not implemented yet

    def _detect_container_variables(self, node: ast.AST) -> None:
        """Pre-scan AST to detect container variable declarations for STC generation."""
        # First pass: detect nested container patterns
        self._detect_nested_containers(node)

        for child in ast.walk(node):
            # Look for annotated assignments: var: list = ...
            if isinstance(child, ast.AnnAssign) and isinstance(child.target, ast.Name):
                var_name = child.target.id
                type_annotation = self._get_type_annotation(child.annotation)

                # Track list, dict, and set declarations
                if type_annotation in ["list", "dict", "set"]:
                    if var_name not in self.container_variables:
                        self.container_variables[var_name] = {
                            "type": type_annotation,
                            "element_type": "int",  # Default to int
                            "c_type": self.type_mapping.get(type_annotation, type_annotation),
                        }

    def _detect_nested_containers(self, node: ast.AST) -> None:
        """Detect patterns like matrix.append(row) or result[i][j] = value to identify 2D containers."""
        # First, collect all annotated list variables AND function parameters with list type
        list_vars = set()
        for child in ast.walk(node):
            if isinstance(child, ast.AnnAssign) and isinstance(child.target, ast.Name):
                type_annotation = self._get_type_annotation(child.annotation)
                if type_annotation == "list":
                    list_vars.add(child.target.id)
            # Also collect function parameters with list type
            elif isinstance(child, ast.FunctionDef):
                for arg in child.args.args:
                    if arg.annotation:
                        param_type = self._get_type_annotation(arg.annotation)
                        if param_type == "list":
                            list_vars.add(arg.arg)

        # Pattern 1: Look for list.append(other_list)
        for child in ast.walk(node):
            if isinstance(child, ast.Call):
                if isinstance(child.func, ast.Attribute) and child.func.attr == "append":
                    if isinstance(child.func.value, ast.Name) and len(child.args) == 1:
                        outer_var = child.func.value.id
                        arg_expr = child.args[0]

                        # Check if argument is a list variable
                        if isinstance(arg_expr, ast.Name):
                            inner_var = arg_expr.id
                            # Only mark as nested if BOTH are list variables
                            if outer_var in list_vars and inner_var in list_vars:
                                self.nested_containers.add(outer_var)

        # Pattern 2: Look for 2D subscript assignments like result[i][j] = value
        for child in ast.walk(node):
            if isinstance(child, ast.Assign):
                if isinstance(child.targets[0], ast.Subscript):
                    target = child.targets[0]
                    # Check if target is a nested subscript (e.g., result[i][j])
                    if isinstance(target.value, ast.Subscript):
                        if isinstance(target.value.value, ast.Name):
                            var_name = target.value.value.id
                            if var_name in list_vars:
                                self.nested_containers.add(var_name)

        # Pattern 3: Look for 2D subscript reads like a[i][j]
        for child in ast.walk(node):
            if isinstance(child, ast.Subscript):
                if isinstance(child.value, ast.Subscript):
                    if isinstance(child.value.value, ast.Name):
                        var_name = child.value.value.id
                        if var_name in list_vars:
                            self.nested_containers.add(var_name)

    def _generate_includes(self) -> list[str]:
        """Generate C includes with MultiGen runtime support."""
        includes = [
            "#include <stdio.h>",
            "#include <stdlib.h>",
            "#include <stdbool.h>",
            "#include <stdint.h>",
        ]

        if self.use_runtime:
            includes.extend(
                [
                    '#include "multigen_error_handling.h"',
                    '#include "multigen_python_ops.h"',
                    '#include "multigen_memory_ops.h"',
                    # Always linked; string helpers are chosen during conversion, after includes are emitted.
                    '#include "multigen_string_ops.h"',
                    '#include "multigen_file_ops.h"',
                    '#include "multigen_scope.h"',
                ]
            )

            if self.container_variables or self._needs_containers():
                includes.append('#include "multigen_stc_bridge.h"')

        # Note: STC includes are handled in _generate_container_declarations()
        # with proper defines, so we don't include them here

        # Add dynamically needed includes
        includes.extend(sorted(self.includes_needed))

        return includes

    def _container_types_used(self) -> set[str]:
        """Return the STC container types the module needs declared."""
        c_types_used = {
            c_type
            for c_type in [
                *(t.c_type for t in self.inferred_types.values() if not _is_unsupported_map(t.c_type)),
                *self.variable_context.values(),
            ]
            if c_type.startswith(("vec_", "map_", "set_"))
        } | self._used_containers
        for c_type in c_types_used:
            _refuse_unsupported_map(c_type)
        c_types_used |= {row for c_type in c_types_used for row in _rows(c_type)}
        element_types = {info["element_type"] for info in self.container_variables.values() if "element_type" in info}
        if getattr(self, "uses_comprehensions", False):
            element_types.add("int")
        if self.nested_containers:
            c_types_used.update({"vec_int", "vec_vec_int"})
        for element_type in element_types:
            sanitized = self._sanitize_type_name(element_type)
            c_types_used.update({f"vec_{sanitized}", f"map_{sanitized}_{sanitized}", f"set_{sanitized}"})
        return c_types_used

    def _generate_container_declarations(self) -> list[str]:
        """Generate STC container template declarations."""
        declarations = []
        declarations.append("// STC container declarations")
        declarations.append("#define STC_ENABLED")
        declarations.append("")

        c_types_used = self._container_types_used()
        if c_types_used & _CSTR_CONTAINERS:
            # cstr's implementation, once for every container of strings.
            declarations += [
                "#define i_implement",
                '#include "stc/cstr.h"',
                "#undef i_implement",
                "MGEN_DEFINE_COMPARE_CSTR",
                "",
            ]

        # Now generate STC declarations for all unique types
        # Sort to ensure vec_int comes before vec_vec_int
        generated_types = set()
        for c_type in sorted(c_types_used, key=lambda x: (x.count("_"), x)):
            if c_type in generated_types:
                continue
            generated_types.add(c_type)

            if c_type.startswith("vec_"):
                # Extract element type; a vec of instances holds pointers.
                element_type = _ELEMENT_OF_CONTAINER[c_type] if c_type.endswith("_ptr") else c_type[4:]
                counted = self._is_counted(element_type)
                name = "mgen_box" if _is_container_type(element_type) else "mgen"
                declarations.extend(
                    [
                        f"#define i_type {c_type}",
                        # keypro: the list owns its strings, so clone copies them and drop frees them.
                        "#define i_keypro cstr"
                        if c_type == "vec_cstr"
                        else f"#define i_key {_slot_type(element_type)}",
                        *(
                            [f"#define i_keydrop {name}_release_slot", f"#define i_keyclone {name}_retain"]
                            if counted
                            else []
                        ),
                        '#include "stc/vec.h"',
                        "#undef i_type",
                        "#undef i_key",
                        *(
                            [f"#define {c_type}_push(list, item) {c_type}_push(list, {name}_retain(item))"]
                            if counted
                            else []
                        ),
                        f"MGEN_BOX({c_type})",
                        *(["MGEN_DEFINE_SPLIT"] if c_type == "vec_cstr" else []),
                        "",
                    ]
                )
            elif c_type.startswith("map_"):
                if types := _entry_types(c_type):
                    key_type, val_type = types
                    if key_type == "char*":
                        declarations += [
                            f"#define MGEN_STR_MAP_T {c_type}",
                            f"#define MGEN_STR_MAP_V {_slot_type(val_type)}",
                            *self._owned_values("MGEN_STR_MAP", val_type),
                            '#include "multigen_str_map.h"',
                            f"MGEN_BOX({c_type})",
                            "",
                        ]
                    else:
                        # Insertion-ordered, as Python dicts are; the hmap maps each key to its entry.
                        declarations.extend(
                            [
                                *self._key_functions(key_type),
                                f"#define i_type {c_type}_index",
                                f"#define i_key {key_type}",
                                "#define i_val intptr_t",
                                *_DOUBLE_KEY_HASH.get(key_type, []),
                                *self._key_defines(key_type),
                                '#include "stc/hmap.h"',
                                f"#define MGEN_ODICT_T {c_type}",
                                f"#define MGEN_ODICT_K {key_type}",
                                f"#define MGEN_ODICT_V {_slot_type(val_type)}",
                                *self._owned_values("MGEN_ODICT", val_type),
                                *self._owned_values("MGEN_ODICT_KEY", key_type),
                                '#include "multigen_odict.h"',
                                f"MGEN_BOX({c_type})",
                                "",
                            ]
                        )
            elif c_type == "set_str":
                # keypro: the set owns cstr keys and looks them up by const char*.
                declarations += [
                    "#define i_type set_str",
                    "#define i_keypro cstr",
                    '#include "stc/hset.h"',
                    "MGEN_BOX(set_str)",
                    "",
                ]
            elif c_type.startswith("set_"):
                # Extract element type
                element_type = _ELEMENT_OF_CONTAINER[c_type] if c_type.endswith("_ptr") else c_type[4:]
                owned = self._is_counted(element_type)
                declarations.extend(
                    [
                        *self._key_functions(element_type),
                        f"#define i_type {c_type}",
                        f"#define i_key {element_type}",
                        *_DOUBLE_KEY_HASH.get(element_type, []),
                        *self._key_defines(element_type),
                        *(["#define i_keydrop mgen_release_slot", "#define i_keyclone mgen_retain"] if owned else []),
                        '#include "stc/hset.h"',
                        "#undef i_type",
                        "#undef i_key",
                        # An element the set already holds is dropped again by the insertion.
                        *(
                            [f"#define {c_type}_insert(set, item) {c_type}_insert(set, mgen_retain(item))"]
                            if owned
                            else []
                        ),
                        f"MGEN_BOX({c_type})",
                        "",
                    ]
                )

        return declarations

    def _key_functions(self, key_type: str) -> list[str]:
        """Declare the hash and equality of a class used as a key; _key_definitions defines them after the structs."""
        name = key_type[:-1]
        if not is_key_class(name) or name in self._key_classes:
            return []
        lines = []
        if name in _KEY_CLASSES:
            self._key_classes.append(name)
            for field in (*self._hash_types(name).values(), *self._equal_types(name).values()):
                lines += self._key_functions(field)
            return [
                *lines,
                f"static size_t mgen_hash_{name}({name}* const* key);",
                f"static bool mgen_same_{name}({name}* const* x, {name}* const* y);",
            ]
        for field in self.defined_structs[name]["instance_vars"].values() if name in self._tuples.elements else ():
            if is_key_class(field):
                lines += self._key_functions(field)
            elif field not in _SCALAR_TYPES:
                raise UnsupportedFeatureError(
                    f"{name} as a dict key or set element: only a tuple of int, float, bool, str and such tuples is supported",
                    self._tuples.location[name],
                )
        self._key_classes.append(name)
        return [
            *lines,
            f"static size_t mgen_hash_{name}({name}* const* key);",
            f"static bool mgen_same_{name}({name}* const* x, {name}* const* y);",
        ]

    def _key_defines(self, key_type: str) -> list[str]:
        if not is_key_class(key_type):
            return []
        return [f"#define i_hash mgen_hash_{key_type[:-1]}", f"#define i_eq mgen_same_{key_type[:-1]}"]

    def _key_definitions(self) -> list[str]:
        """Define the hash and equality of each tuple and Enum used as a key; None is NULL."""
        lines = []
        for name in self._key_classes:
            if name in _KEY_CLASSES:
                continue
            if is_enum_class(name):
                lines += [
                    f"static size_t mgen_hash_{name}({name}* const* key) {{\n    return c_hash_n(key, sizeof *key);\n}}",
                    f"static bool mgen_same_{name}({name}* const* x, {name}* const* y) {{\n    return *x == *y;\n}}",
                ]
                continue
            fields = self.defined_structs[name]["instance_vars"]
            lines += [
                f"static size_t mgen_hash_{name}({name}* const* key) {{\n"
                f"    return *key ? {self._hash_of_fields(fields)} : 0;\n}}",
                f"static bool mgen_same_{name}({name}* const* x, {name}* const* y) {{\n"
                f"    return *x == *y || (*x && *y && {self._fields_equal(fields)});\n}}",
            ]
        return lines

    @staticmethod
    def _hash_of_fields(fields: dict[str, str]) -> str:
        """Return the hash of these fields of `*key`; a field is named by its path."""
        mixed = "0"
        for field, c_type in fields.items():
            key = f"(*key)->{field}"
            if c_type == "char*":
                code = f"c_hash_str({key})"
            elif c_type == "double":
                code = f"c_hash_n(&(double){{{key} == 0.0 ? 0.0 : {key}}}, sizeof(double))"
            elif c_type in _SCALAR_TYPES:
                code = f"(size_t){key}"
            else:
                code = f"mgen_hash_{c_type[:-1]}(&{key})"
            mixed = f"multigen_hash_mix({mixed}, {code})"
        return mixed

    @staticmethod
    def _fields_equal(fields: dict[str, str]) -> str:
        """Return the test that these fields of `*x` and `*y` are equal."""
        tests = []
        for field, c_type in fields.items():
            x, y = f"(*x)->{field}", f"(*y)->{field}"
            if c_type == "char*":
                tests.append(f"strcmp({x}, {y}) == 0")
            elif c_type in _SCALAR_TYPES:
                tests.append(f"{x} == {y}")
            else:
                tests.append(f"mgen_same_{c_type[:-1]}(&{x}, &{y})")
        return " && ".join(tests) or "true"

    def _find_key_classes(self) -> None:
        """Find the classes of the module whose instances may be keys, and why the others may not."""
        for name in self._hierarchy.classes:
            if name not in self._shared_classes or is_key_class(name) or name == STATICS_CLASS:
                continue
            try:
                self._class_operators.key_fields(name)
                _KEY_CLASSES.add(name)
            except UnsupportedFeatureError as e:
                self._unhashable[name] = str(e.args[0])

    def _key_types(self, name: str, fields: list[str]) -> dict[str, str]:
        """Return the path and C type of fields that decide the hash or equality of a key."""
        types = {}
        for field in fields:
            c_type = self.defined_structs[name]["instance_vars"].get(field, "")
            if c_type not in _SCALAR_TYPES and not is_key_class(c_type):
                shown = f"a {_python_type(c_type)}, which is not supported there" if c_type else "not a field"
                raise refusal(
                    self._hierarchy.classes[name], f"'{name}' as a dict key or set element: its {field} is {shown}"
                )
            types[self._field_path(name, field)] = c_type
        return types

    def _hash_types(self, name: str) -> dict[str, str]:
        return self._key_types(name, self._class_operators.key_fields(name) or [])

    def _equal_types(self, name: str) -> dict[str, str]:
        """Return the fields that the generated __eq__ of a key compares."""
        fields = self._class_operators.compared_fields(name) if self._generated(name, "__eq__") else []
        return self._key_types(name, fields)

    def _own_key_definitions(self) -> list[str]:
        """Define the hash and equality of each class of the module used as a key; they call its __eq__."""
        lines = []
        for name in self._key_classes:
            if name not in _KEY_CLASSES:
                continue
            fields = self._class_operators.key_fields(name)
            by_address = fields is None
            related = {name, *self._hierarchy.line(name), *self._hierarchy.subclasses(name)}
            for owner, field, stmt in self._class_operators.stores:
                if owner in related and field in (fields or ()):
                    raise refusal(stmt, f"{ast.unparse(stmt)}: '{owner}' is a key, and its hash reads {field}")
            code = "c_hash_n(key, sizeof *key)" if by_address else self._hash_of_fields(self._hash_types(name))
            if self._generated(name, "__eq__"):
                equal = f"*x == *y || (*x && *y && {self._fields_equal(self._equal_types(name))})"
            else:
                equal = self._instances_equal(name, "*x", "*y")
                if equal != "*x == *y":
                    # Python calls __eq__ only for equal hashes.
                    equal = f"mgen_hash_{name}(x) == mgen_hash_{name}(y) && {equal}"
            lines += [
                f"static size_t mgen_hash_{name}({name}* const* key) {{\n    return *key ? {code} : 0;\n}}",
                f"static bool mgen_same_{name}({name}* const* x, {name}* const* y) {{\n    return {equal};\n}}",
            ]
        return lines

    def _missing_key(self, key: str, key_type: str) -> str:
        """Return the call that raises KeyError for a key."""
        if key_type[:-1] in _KEY_CLASSES and not self._text_method(key_type[:-1], as_repr=True):
            return 'mgen_throw(MGEN_KEY_ERROR, "an object that Python shows by address")'
        if is_key_class(key_type):
            return f"multigen_missing_text({self._container_repr(ast.Constant(key), key_type, key)})"
        return f"multigen_missing_key({key})"

    def _owned_values(self, template: str, value: str) -> list[str]:
        """Return the defines that make a map template own its values, which it does if they are str, lists or instances."""
        if self._is_counted(value):
            name = "mgen_box" if _is_container_type(value) else "mgen"
            return [f"#define {template}_COPY(v) {name}_retain(v)", f"#define {template}_DROP(v) {name}_release(v)"]
        if value != "char*":
            return []
        return [f"#define {template}_COPY(v) multigen_strdup(v)", f"#define {template}_DROP(v) free(v)"]

    def _generate_inline_containers(self) -> list[str]:
        """Generate inline container implementations instead of STC includes.

        This is the prototype implementation that generates complete container
        code inline, eliminating external dependencies.

        Returns:
            List of code lines with generated container implementations
        """
        code_lines = []

        c_types_used = self._container_types_used()

        # Generate inline implementations for containers
        generated_containers = set()

        # Generate vec_int first if needed (vec_vec_int depends on it)
        if "vec_vec_int" in c_types_used and "vec_int" not in c_types_used:
            c_types_used.add("vec_int")

        for c_type in sorted(c_types_used):
            if c_type in generated_containers:
                continue

            # Generate supported container types
            # Note: vec_int must be generated before vec_vec_int (dependency)
            if c_type in [
                "map_str_int",
                "vec_int",
                "set_int",
                "map_int_int",
                "vec_vec_int",
                "vec_cstr",
                "vec_float",
                "vec_double",
                "map_str_str",
                "set_str",
            ]:
                generated_code = self.container_generator.generate_container(c_type)
                if generated_code:
                    code_lines.append(generated_code)
                    generated_containers.add(c_type)
            # For other containers, fall back to STC (for now)
            # Future: Generate parameterized containers for arbitrary types

        return code_lines

    def _convert_function(self, node: ast.FunctionDef) -> str:
        """Convert Python function to C function."""
        self.current_function = node.name
        self.current_function_ast = node
        self._enter_function_scope(node)

        # Detect generator functions (contain yield)
        is_generator = any(isinstance(n, (ast.Yield, ast.YieldFrom)) for n in ast.walk(node))

        signature, return_type, params = self._function_signature(node)
        self.function_return_types[node.name] = return_type
        try_assigned = _names_assigned_in_try(node)
        for c_type, name in params:
            self.variable_context[name] = c_type
        gen_vec_type = return_type
        if is_generator:
            self._current_gen_vec_type = gen_vec_type

        # Convert function body
        body_lines: list[str] = []

        # For generators, inject accumulator at start
        if is_generator:
            body_lines += [
                f"{gen_vec_type}* __mgen_result = {gen_vec_type}_new();",
                "MGEN_OWN(__mgen_result, mgen_box_release_slot);",
            ]

        declarations_at = len(body_lines)
        for stmt in node.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines[declarations_at:declarations_at] = self._scope_lines(params, body_lines)

        body_lines = [_qualify_try_assigned(line, try_assigned) for line in body_lines]
        body_lines = _escape_struct_locals(body_lines, node)

        if return_type[:-1] in self._nullable:
            body_lines.append("return NULL;")  # Python returns None at the end of a function.

        # For generators, add return at end
        if is_generator:
            body_lines.append("return mgen_box_retain(__mgen_result);")

        # Format function
        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)

        self.current_function = None
        self.current_function_ast = None
        if is_generator:
            self._current_gen_vec_type = ""
        return f"{signature} {{\n{body}\n}}"

    def _rebinds_owned_param(self, node: ast.FunctionDef, c_type: str, name: str) -> bool:
        """Report whether a function rebinds a str or counted parameter, which then becomes a local that owns it."""
        return (c_type == "char*" or self._is_counted(c_type)) and any(
            isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Store) for n in ast.walk(node)
        )

    def _scope_lines(self, params: list[tuple[str, str]], body: list[str]) -> list[str]:
        """Return a function's first lines: its scope if it makes temporaries, owned parameters, hoisted locals."""
        lines = []
        for c_type, name in params:
            if not self.current_function_ast or not self._rebinds_owned_param(self.current_function_ast, c_type, name):
                continue
            if self._is_counted(c_type):
                lines += self._declare_counted(
                    c_type, name, f"(*{name}__arg)" if _is_container_type(c_type) else f"{name}__arg"
                )
            else:
                lines += [f"char* {name} = multigen_strdup({name}__arg);", f"MGEN_OWN({name}, mgen_str_drop);"]
        guards = self.current_function_ast is not None and any(
            isinstance(n, ast.Try) for n in ast.walk(self.current_function_ast)
        )
        for name in sorted(self._descriptions):
            # After a throw, the description must be in memory and not in a register.
            escape = f" MGEN_ESCAPE(&__mgen_text_{name});" if guards else ""
            lines.append(f"mgen_text_t __mgen_text_{name} = {{0}};{escape}")
        lines += self._hoisted_decls
        if any("__mgen_scope" in line for line in body):
            lines.insert(0, "MGEN_SCOPE;")
        if self.current_function == "main":
            if self._has_statics:
                made = ["multigen_set_arguments(__mgen_argc, __mgen_argv);"] if self._reads_arguments else []
                made += [f"{STATICS} = {STATICS_CLASS}_new();", f"MGEN_OWN({STATICS}, mgen_release_slot);"]
                lines = ["MGEN_SCOPE;", *made, *(line for line in lines if line != "MGEN_SCOPE;")]
            if self._exceptions.codes:
                lines.append("mgen_user_exceptions = mgen_exception_names;")
        return lines

    def _set_str(self, slot: str, value: str) -> str:
        """Return a statement storing a str in a slot that owns its text."""
        return f"mgen_str_set(&{slot}, {value}, __mgen_scope.mark);{self._forget_text(slot)}"

    def _forget_text(self, slot: str) -> str:
        """Return the statement that clears what is known of a slot's text, if it has a description."""
        name = re.split(r"->|\.", slot)[-1]
        if name == slot:
            if name not in self._described:
                return ""
            self._descriptions.add(name)
            return f" __mgen_text_{name}.text = NULL;"
        return f" {slot[: -len(name)]}mgen_text_{name}.text = NULL;" if name in self._described_fields else ""

    def _text_description(self, expr: ast.expr, code: str) -> str | None:
        """Return the address of the mgen_text_t of a str variable or field, or None if it has none."""
        if isinstance(expr, ast.Name):
            function = self.current_function_ast
            if function is None or expr.id not in self._described or code != expr.id:
                return None
            if self.variable_context.get(expr.id) not in ("char*", "const char*"):
                return None
            self._descriptions.add(expr.id)
            return f"&__mgen_text_{expr.id}"
        path = expr
        while isinstance(path, ast.Attribute):
            path = path.value
        if not isinstance(expr, ast.Attribute) or not isinstance(path, ast.Name):
            return None
        if expr.attr not in self._described_fields or not code.endswith(f"->{expr.attr}"):
            return None
        return f"&{code[: -len(expr.attr)]}mgen_text_{expr.attr}"

    def _str_length(self, expr: ast.expr, code: str) -> str:
        """Return the C for len() of a str: Python counts code points, not UTF-8 bytes."""
        known = self._text_description(expr, code)
        return f"mgen_text_len({known}, {code})" if known else f"multigen_str_len({code})"

    def _declare_str(self, name: str, value: str | None) -> str:
        """Return the declaration of a str local that owns its text."""
        first = f"mgen_str_own({value}, __mgen_scope.mark)" if value is not None else "NULL"
        return f"char* {name} = {first};{self._forget_text(name)}\nMGEN_OWN({name}, mgen_str_drop);"

    def _destroy_definitions(self) -> list[str]:
        """Define the functions that free dead instances; each may name another, so prototypes come first."""
        names = sorted(self._shared_classes)
        if not names:
            return []
        prototypes = [f"static void mgen_destroy_{name}(void* object);" for name in names]
        cyclic = sorted(self._cyclic_classes)
        traversals = [code for name in cyclic for code in self._traverse_instance(name)]
        prototypes += [code.split(" {", 1)[0] + ";" for code in traversals]
        prototypes += [
            f"static mgen_cyclic_class_t mgen_cyclic_{name} = {{.traverse = mgen_traverse_{name}}};" for name in cyclic
        ]
        return [*prototypes, *traversals, *(self._destroy_instance(name) for name in names), ""]

    def _held_classes(self, c_type: str) -> set[str]:
        """Return the classes whose instances a field of this type holds, directly or in a container."""
        if _is_container_type(c_type):
            held = _entry_types(c_type) or (_ELEMENT_OF_CONTAINER.get(c_type, ""),)
            return {name for element in held for name in self._held_classes(element)}
        return {c_type[:-1]} if self._is_instance(c_type) else set()

    def _classes_in_cycles(self) -> set[str]:
        """Name the classes whose fields can lead back to an instance of the same class."""
        held = {
            name: {
                c
                for t in self.defined_structs[name]["instance_vars"].values()
                for cls in self._held_classes(t)
                for c in (cls, *self._hierarchy.subclasses(cls))
            }
            for name in self._shared_classes
        }
        reached = {name: set(classes) for name, classes in held.items()}
        for middle in held:
            for classes in reached.values():
                if middle in classes:
                    classes |= reached[middle]
        cyclic = {name for name, classes in reached.items() if name in classes}
        # A class and its base share one header.
        roots = {self._hierarchy.line(name)[-1] for name in cyclic}
        return {name for name in reached if self._hierarchy.line(name)[-1] in roots}

    def _field_path(self, class_name: str, field: str) -> str:
        """Return how a struct reaches a field: a base's fields are in the struct it starts with."""
        base = self._hierarchy.base.get(class_name)
        if base and field in self.defined_structs[base]["attributes"]:
            return f"mgen_base.{self._field_path(base, field)}"
        return field

    def _new_instance(self, class_name: str) -> str:
        """Return the call that allocates an instance with one reference and zeroed fields."""
        if class_name in self._cyclic_classes:
            return f"mgen_new_cyclic(sizeof({class_name}), mgen_destroy_{class_name}, &mgen_cyclic_{class_name})"
        return f"multigen_new_instance(sizeof({class_name}), mgen_destroy_{class_name})"

    def _traverse_instance(self, class_name: str) -> list[str]:
        """Define the functions that visit what an instance, and each kind of container of them, holds."""
        lines = []
        for field, c_type in self.defined_structs[class_name]["instance_vars"].items():
            if not self._held_classes(c_type) & self._cyclic_classes:
                continue
            field = self._field_path(class_name, field)
            if _is_container_type(c_type):
                lines.append(f"mgen_visit_box(obj->{field}, mgen_traverse_{c_type});")
            else:
                lines.append(f"mgen_visit(obj->{field}, mgen_traverse_{c_type[:-1]});")
        body = "".join(f"    {line}\n" for line in [f"{class_name}* obj = object;", *lines])
        containers = {
            t
            for name in self._cyclic_classes
            for field in self.defined_structs[name]["instance_vars"].values()
            for t in (field, *_rows(field))
            if _is_container_type(t) and max(self._held_classes(t) & self._cyclic_classes, default="") == class_name
        }

        def visit(t: str) -> str:
            if types := _entry_types(t):
                held = {"it.ref->first": types[0], "it.ref->second": types[1]}
            else:
                held = {"*it.ref": _ELEMENT_OF_CONTAINER[t]}
            calls = [
                f"mgen_visit{'_box' if _is_container_type(c) else ''}({ref}, mgen_traverse_{c.removesuffix('*')});"
                for ref, c in held.items()
                if self._held_classes(c) & self._cyclic_classes
            ]
            return calls[0] if len(calls) == 1 else f"{{ {' '.join(calls)} }}"

        return [
            *(
                f"static void mgen_traverse_{t}(void* object) {{\n"
                f"    const {t}* value = ({t}*)((mgen_instance_t*)object + 1);\n"
                f"    for ({t}_iter it = {t}_begin(value); it.ref; {t}_next(&it))\n"
                f"        {visit(t)}\n}}"
                for t in sorted(containers, key=lambda t: (len(_rows(t)), t))
            ),
            f"static void mgen_traverse_{class_name}(void* object) {{\n{body}}}",
        ]

    def _destroy_instance(self, class_name: str) -> str:
        """Define the function that frees what a dead instance's fields own."""
        lines = ["mgen_forget_cyclic(obj);"] if class_name in self._cyclic_classes else []
        for field, c_type in self.defined_structs[class_name]["instance_vars"].items():
            field = self._field_path(class_name, field)
            if c_type == "char*":
                lines.append(f"free(obj->{field});")
            elif self._is_counted(c_type):
                lines.append(f"{'mgen_box_release' if _is_container_type(c_type) else 'mgen_release'}(obj->{field});")
        if lines:
            lines.insert(0, f"{class_name}* obj = object;")
        lines.append(f"mgen_destroyed(object, sizeof({class_name}));")
        body = "".join(f"    {line}\n" for line in lines)
        return f"static void mgen_destroy_{class_name}(void* object) {{\n{body}}}"

    def _is_instance(self, c_type: str) -> bool:
        """Report whether a C type is a pointer to a class instance, which counts its references."""
        return c_type.endswith("*") and c_type[:-1] in self._shared_classes

    def _is_counted(self, c_type: str) -> bool:
        """Report whether a value of this type counts its references: a container or a class instance."""
        return _is_container_type(c_type) or self._is_instance(c_type)

    def _declare_counted(self, c_type: str, name: str, code: str) -> list[str]:
        """Return the lines that declare a name with its own reference to a list or instance."""
        slot = "mgen_box_release_slot" if _is_container_type(c_type) else "mgen_release_slot"
        # __mgen_kw_ marks a name of the program that C reserves; the other generated names are bound once.
        once = name in self._bound_once or (name.startswith("__mgen_") and not name.startswith("__mgen_kw_"))
        owner = "MGEN_KEEP" if once else "MGEN_OWN"
        return [f"{_slot_type(c_type)} {name} = {self._reference(code, c_type)};", f"{owner}({name}, {slot});"]

    def _local_drop(self, name: str) -> str | None:
        """Return the function that frees what a local owns, or None if something else may hold it."""
        c_type = self.variable_context.get(name, "")
        if not self._is_counted(c_type):
            return None
        func = self.current_function_ast
        borrowed = name in self._borrowed_instances
        if func is not None and name in {a.arg for a in func.args.args}:
            borrowed = not self._rebinds_owned_param(func, c_type, name)
        if borrowed:
            return None
        return "mgen_box_release_slot" if _is_container_type(c_type) else "mgen_release_slot"

    def _own(self, name: str) -> str | None:
        """Return the statement that frees a local's container or instance with its scope, if the local owns it."""
        drop = self._local_drop(name)
        keeps = name in self._bound_once and self._is_counted(self.variable_context.get(name, ""))
        return f"{'MGEN_KEEP' if keeps else 'MGEN_OWN'}({name}, {drop});" if drop else None

    def _with_owner(self, name: str, declaration: list[str]) -> str:
        """Join a container's declaration and the statements that fill it, registering its owner between them."""
        owner = self._own(name)
        return "\n".join([declaration[0], owner, *declaration[1:]] if owner else declaration)

    def _replace_container(self, name: str, value: str) -> str:
        """Return a statement rebinding a local; one that holds a container or instance releases the old one."""
        c_type = self.variable_context[name]
        if self._is_counted(c_type):
            return self._store_reference(name, c_type, self._reference(value, c_type))
        return f"{name} = {value};"

    @staticmethod
    def _made_instance(code: str) -> str | None:
        """Return the call that makes an instance if `code` is one handed to the statement, else None."""
        match = _MADE_INSTANCE.match(code)
        return _inside(code, match.group(), "))") if match else None

    @staticmethod
    def _store_reference(slot: str, c_type: str, reference: str) -> str:
        """Return a statement that gives a slot a list or instance with its reference, and releases the old one."""
        return f"{'MGEN_BOX_SET' if _is_container_type(c_type) else 'MGEN_SET'}({slot}, {reference});"

    def _push(self, vec_type: str, target: str, code: str) -> str:
        """Return the call that appends a converted element to the list at `target`."""
        element = _ELEMENT_OF_CONTAINER.get(vec_type, "")
        code = _typed(code, element)
        made = _made_box(code) if _is_container_type(element) else self._made_instance(code)
        if made and self._is_counted(element):
            return f"({vec_type}_push)({target}, {made})"  # The macro of this name would add a reference.
        return f"{vec_type}_push({target}, {_stored(code, element)})"

    def _reference(self, code: str, c_type: str = "") -> str:
        """Return a list or instance with a reference for the slot that stores it; a new one brings its own."""
        if _is_container_type(c_type):
            code = _typed(code, c_type)
            return _made_box(code) or f"mgen_box_retain({_address(code)})"
        return self._made_instance(code) or f"mgen_retain({code})"

    def _owns_str(self, name: str) -> bool:
        """Report whether a local is a str that owns its text."""
        return name in self._owned_strs and self.variable_context.get(name) == "char*"

    def _annotation_c_type(self, annotation: ast.expr | None) -> str:
        """Return the C type of a parameter or return annotation; a missing one is int."""
        if annotation is None:
            return self.type_mapping["int"]
        with _located(annotation):
            py_type = self._get_type_annotation(annotation)
            if py_type == "object":
                raise UnsupportedFeatureError("the type 'object' is only supported for the operand of __eq__()")
            c_type = self.type_mapping.get(py_type) or self.type_engine._map_python_to_c_type(py_type)
            _refuse_unsupported_map(c_type)
        if _is_container_type(c_type):
            self._used_containers.add(c_type)
        return c_type

    def _function_signature(self, node: ast.FunctionDef) -> tuple[str, str, list[tuple[str, str]]]:
        """Return a free function's C signature, return type, and (c_type, name) params."""
        # Build parameter list
        params: list[tuple[str, str]] = []
        declared: list[str] = []
        try_assigned = _names_assigned_in_try(node)
        for arg in node.args.args:
            c_type = self._annotation_c_type(arg.annotation)
            # Check if this parameter is detected as a nested container
            if arg.arg in self.nested_containers and c_type == "vec_int":
                c_type = "vec_vec_int"

            params.append((c_type, arg.arg))
            qualifier = "volatile " if arg.arg in try_assigned and c_type in _VOLATILE_SCALARS else ""
            if self._rebinds_owned_param(node, c_type, arg.arg):
                declared.append(f"{_slot_type(c_type)} {arg.arg}__arg")
            else:
                declared.append(f"{qualifier}{_slot_type(c_type)} {arg.arg}")

        # Get return type
        return_type = "void"
        if node.returns:
            return_type = self._annotation_c_type(node.returns)

            # Check if any returned variable is a nested container
            if return_type == "vec_int":
                for stmt in ast.walk(node):
                    if isinstance(stmt, ast.Return) and stmt.value:
                        # Get the returned variable name
                        if isinstance(stmt.value, ast.Name):
                            returned_var = stmt.value.id
                            if returned_var in self.nested_containers:
                                return_type = "vec_vec_int"
                                break

        # For generators, determine vec type and rewrite return type
        if any(isinstance(n, (ast.Yield, ast.YieldFrom)) for n in ast.walk(node)):
            return_type = self._get_generator_vec_type(node, return_type)

        # C requires `int main`; falling off its end returns 0.
        if node.name == "main":
            return_type = "int"

            if self._reads_arguments:
                declared = ["int __mgen_argc", "char** __mgen_argv"]

        params_str = ", ".join(declared) if declared else "void"
        return f"{_slot_type(return_type)} {node.name}({params_str})", return_type, params

    def _record_used_containers(self) -> None:
        """Add the container types of the current function's locals to the module's declarations."""
        self._used_containers.update(
            c_type for c_type in self.variable_context.values() if c_type.startswith(("vec_", "map_", "set_"))
        )

    def _enter_function_scope(self, node: ast.FunctionDef) -> None:
        """Reset name state: a local of one function must not type or declare a name in another."""
        self._record_used_containers()
        # A name the function binds is local throughout it, so the module constant is hidden.
        bound = bound_names(node)
        self.variable_context = {k: v for k, v in self._module_constants.items() if k not in bound}
        if self._has_statics:
            self.variable_context[STATICS] = f"{STATICS_CLASS}*"
        self._open_files = STREAM_MODES | {a.arg: file_mode(a) for a in node.args.args if file_mode(a)}
        self._closed_files = set()
        self._temp_var_counters = {}
        self.inferred_types = EnhancedTypeInferenceEngine().analyze_module(ast.Module(body=[node], type_ignores=[]))
        self._hold_shared_classes()
        self._outliving_targets = _outliving_loop_targets(node)
        self._hoist = _names_needing_hoist(node) | self._outliving_targets
        self._hoisted_decls = []
        self._hoist_declared = {}
        self._owned_strs = _owned_str_names(node, self._outliving_targets)
        self._described = _described_names(node)
        self._descriptions = set()
        self._borrowed_instances = set()
        stores = [n.id for n in ast.walk(node) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)]
        self._bound_once = {
            name for name in stores if stores.count(name) == 1 and name not in {a.arg for a in node.args.args}
        } - self._hoist
        # A C local has one type; the type engine would silently merge conflicting annotations.
        annotations: dict[str, set[str]] = {}
        for stmt in ast.walk(node):
            if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name):
                annotations.setdefault(stmt.target.id, set()).add(ast.unparse(stmt.annotation))
        for name, kinds in annotations.items():
            if len(kinds) > 1:
                raise UnsupportedFeatureError(f"'{name}' is annotated as both {' and '.join(sorted(kinds))}")

    def _declare_hoisted(self, name: str, c_type: str, value_expr: str) -> str:
        """Declare a block-bound local at function scope and assign it at the binding site."""
        self.variable_context[name] = c_type
        self._hoist_declared[name] = c_type
        if self._owns_str(name):
            self._hoisted_decls += self._declare_str(name, None).split("\n")
            return self._set_str(name, value_expr)
        if c_type in _VOLATILE_SCALARS:
            self._hoisted_decls.append(f"{c_type} {name} = {'NULL' if c_type.endswith('*') else '0'};")
        else:
            decl_type = _slot_type(c_type)
            empty = "NULL" if decl_type.endswith("*") else "{0}"
            self._hoisted_decls.append(f"{decl_type} {name} = {empty};")
            if owner := self._own(name):
                self._hoisted_decls.append(owner)
            if self._is_counted(c_type) and value_expr:
                return self._replace_container(name, value_expr)
        return f"{name} = {value_expr};"

    def _hoisted_container_annotation(self, stmt: ast.AnnAssign, name: str) -> str:
        """Convert `xs: list[int] = ...` as a declaration, then make it assign the hoisted local."""
        declared = self._hoist_declared.get(name)
        self._hoist.discard(name)
        self.variable_context.pop(name, None)
        try:
            declaration = self._convert_annotated_assignment(stmt)
        finally:
            self._hoist.add(name)
        c_type = self.variable_context[name]
        if declared is not None and declared != c_type:
            raise UnsupportedFeatureError(f"'{name}' is re-annotated as {c_type}, was {declared}")
        if _is_container_type(c_type) and stmt.value is not None:
            if declared is None:
                self._declare_hoisted(name, c_type, "")
            return self._store_container(name, c_type, stmt.value)
        return self._assign_hoisted_container(name, c_type, declaration)

    def _assign_hoisted_container(self, name: str, c_type: str, declaration: str) -> str:
        """Turn the first line of a container's declaration into an assignment to its hoisted local."""
        if name not in self._hoist_declared:
            self._declare_hoisted(name, c_type, "")
        decl_type = _slot_type(c_type)
        first, _, rest = declaration.partition("\n")
        prefix = f"{decl_type} {name} = "
        if not first.startswith(prefix):
            raise UnsupportedFeatureError(f"'{name}' is first assigned inside a block and used outside it")
        if self._is_counted(c_type):
            # The declaration's value brings its reference.
            value = declaration.removesuffix(f"\n{self._own(name)}")
            return self._store_reference(name, c_type, value[len(prefix) : -1])
        rest = rest.removeprefix(f"{self._own(name)}").removesuffix(f"\n{self._own(name)}").lstrip("\n")
        if first.endswith(";"):
            first = self._replace_container(name, first[len(prefix) : -1])
            return f"{first}\n{rest}" if rest else first
        # The value itself spans lines.
        return self._replace_container(name, f"{first[len(prefix) :]}\n{rest}".rstrip().removesuffix(";"))

    def _get_generator_vec_type(self, node: ast.FunctionDef, return_type: str) -> str:
        """Determine the C vec type for a generator function."""
        if node.returns:
            py_type = self._get_type_annotation(node.returns)
            if py_type == "str":
                return "vec_str"
            elif py_type == "float":
                return "vec_int"  # C backend uses vec_int for doubles too
        return "vec_int"

    def _convert_statement(self, stmt: ast.stmt) -> str:
        """Convert Python statement to C code; a refusal carries the innermost statement's line."""
        with _located(stmt):
            stmt = self._rewritten(stmt)
        outer, self._holding = self._holding, self._may_release(_own_expressions(stmt))
        try:
            with _located(stmt):
                self._declare_all_named(_own_expressions(stmt))
                code = self._convert_statement_at(stmt)
        finally:
            self._holding = outer
        if code and getattr(stmt, "lineno", None) in self.commented:
            code = f"/*@{stmt.lineno}*/\n{code}"
        leaves = isinstance(stmt, (ast.Return, ast.Raise, ast.Break, ast.Continue))
        yields = isinstance(stmt, ast.Expr) and isinstance(stmt.value, (ast.Yield, ast.YieldFrom))
        if leaves or yields or not self._allocates.search(code):
            return code
        return f"{code}\n{_RELEASE}"

    def _rewritten(self, stmt: ast.stmt) -> ast.stmt:
        """Return the statement with its `T | None` values wrapped and read, if the module has any."""
        name = self.current_function or ""
        if self._optional is None or (is_helper(name) and not is_tuple_helper(name)):
            return stmt
        return self._optional.statement(self._set_property(stmt))

    def _set_property(self, stmt: ast.stmt) -> ast.stmt:
        """Return the call of a setter that an assignment makes, where the type of the object shows it."""
        if not self._getters or not isinstance(stmt, (ast.Assign, ast.AugAssign)):
            return stmt
        target = stmt.target if isinstance(stmt, ast.AugAssign) else stmt.targets[0]
        if not isinstance(target, ast.Attribute) or not (name := self._struct_of(target.value)):
            return stmt
        if not self._is_getter(name, target.attr) or self._hierarchy.owner(name, target.attr + SETTER) is None:
            return stmt
        if self._has_effects(target.value) or (isinstance(stmt, ast.Assign) and len(stmt.targets) > 1):
            raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: bind the object to a variable, and assign to it alone")
        value = stmt.value
        if isinstance(stmt, ast.AugAssign):
            read = ast.Attribute(target.value, target.attr, ast.Load())
            value = ast.BinOp(read, stmt.op, value)
        call = ast.Call(ast.Attribute(target.value, target.attr + SETTER, ast.Load()), [value], [])
        return ast.fix_missing_locations(ast.copy_location(ast.Expr(call), stmt))

    def _releasing_functions(self, module: ast.Module) -> set[str]:
        """Name the functions, and the methods as `.name`, that may drop a reference their caller did not give them."""
        bodies: dict[str, list[ast.stmt]] = {}
        for stmt in module.body:
            if isinstance(stmt, ast.FunctionDef):
                bodies.setdefault(stmt.name, []).extend(stmt.body)
            elif isinstance(stmt, ast.ClassDef):
                for method in self._extract_methods(stmt):
                    if method.name not in ("__init__", "__post_init__"):
                        bodies.setdefault(f".{method.name}", []).extend(method.body)
                        continue
                    # A constructor's stores fill its own empty fields; its calls and its other stores count.
                    own = method.args.args[0].arg
                    if (base := self._hierarchy.base.get(stmt.name)) is not None:
                        bodies.setdefault(stmt.name, []).append(ast.Expr(ast.Call(ast.Name(base), [], [])))
                    bodies.setdefault(stmt.name, []).extend(
                        ast.Expr(n)
                        for n in ast.walk(method)
                        if isinstance(n, (ast.Call, ast.Subscript))
                        or (isinstance(n, ast.Attribute) and ast.unparse(n.value) != own)
                    )
        found: set[str] = set()
        while new := {name for name, body in bodies.items() if name not in found and self._drops(body, found)}:
            found |= new
        return found

    def _drops(self, body: Iterable[ast.AST], releasing: set[str]) -> bool:
        """Report whether running `body` may drop a reference that a field or an element holds."""
        for node in (n for top in body for n in ast.walk(top)):
            if any(f".{name}" in releasing for name in implicit_methods(node)):
                if not all(map(self._effects.plain.holds, operands(node))):
                    return True
            if isinstance(node, ast.Call):
                if ".__call__" in releasing:
                    return True
                key = node.func.id if isinstance(node.func, ast.Name) else f".{getattr(node.func, 'attr', '')}"
                if key in releasing or key in _DROPPING_METHODS or hasattr(node, "splice"):
                    return True
            elif isinstance(node, (ast.Attribute, ast.Subscript)) and isinstance(node.ctx, ast.Store):
                field = node.value if isinstance(node, ast.Subscript) else node
                if not isinstance(field, ast.Attribute):
                    return True  # An element of a local, whose type is not known yet.
                types = {info["attributes"].get(field.attr, "char*") for info in self.defined_structs.values()}
                if isinstance(node, ast.Subscript):
                    types = {_subscript_type(c_type) or c_type for c_type in types}
                if any(c_type not in _SCALAR_TYPES for c_type in types):
                    return True
        return False

    def _may_release(self, exprs: Iterable[ast.expr]) -> bool:
        """Report whether evaluating the expressions calls a function that may drop a reference to an instance."""
        exprs = list(exprs)
        calls = (n for expr in exprs for n in ast.walk(expr) if isinstance(n, ast.Call))
        return bool(assigned_names(exprs)) or any(
            (call.func.id if isinstance(call.func, ast.Name) else f".{getattr(call.func, 'attr', '')}")
            in self._releasing
            for call in calls
        )

    def _convert_statement_at(self, stmt: ast.stmt) -> str:
        if isinstance(stmt, ast.Return):
            return self._convert_return(stmt)
        elif isinstance(stmt, ast.Assign):
            return self._convert_assignment(stmt)
        elif isinstance(stmt, ast.AnnAssign):
            return self._convert_annotated_assignment(stmt)
        elif isinstance(stmt, ast.AugAssign):
            return self._convert_augmented_assignment(stmt)
        elif isinstance(stmt, ast.If):
            return self._convert_if(stmt)
        elif isinstance(stmt, (ast.While, ast.For)):
            return self._convert_loop(stmt)
        elif isinstance(stmt, (ast.Break, ast.Continue)):
            return self._convert_loop_exit(stmt)
        elif isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.YieldFrom):
            return self._convert_yield_from(stmt.value)
        elif isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Yield):
            return self._convert_yield(stmt.value)
        elif isinstance(stmt, ast.Expr):
            return self._convert_expression_statement(stmt)
        elif isinstance(stmt, ast.ClassDef):
            raise UnsupportedFeatureError(f"Class '{stmt.name}' must be defined at module level")
        elif isinstance(stmt, ast.Assert):
            return self._convert_assert(stmt)
        elif isinstance(stmt, ast.Pass):
            return "/* pass */"
        elif isinstance(stmt, ast.Try):
            # The body and handlers sit inside MGEN_TRY's do-while.
            self._capture_depth += 1
            try:
                return self._convert_try(stmt)
            finally:
                self._capture_depth -= 1
        elif isinstance(stmt, Leave):
            pops = " ".join(reversed(self._unwind[self._finally[stmt.number] :]))
            return f"{pops} goto mgen_finally_{stmt.number};"
        elif isinstance(stmt, RaiseAgain):
            return f"mgen_raise_again(&mgen_pending_{stmt.number});"
        elif isinstance(stmt, ast.Raise):
            return self._convert_raise(stmt)
        elif isinstance(stmt, ast.With):
            return self._convert_with(stmt)
        else:
            raise UnsupportedFeatureError(f"Unsupported statement type: {type(stmt).__name__}")

    def _convert_yield(self, node: ast.Yield) -> str:
        """Convert yield to vec push on accumulator."""
        gen_vec_type = getattr(self, "_current_gen_vec_type", "vec_int")
        if node.value is not None:
            value = self._convert_expression(node.value)
        else:
            value = "0"
        return f"{self._push(gen_vec_type, '__mgen_result', value)};"

    def _convert_yield_from(self, node: ast.YieldFrom) -> str:
        """Convert yield from to extend accumulator with iterable."""
        gen_vec_type = getattr(self, "_current_gen_vec_type", "vec_int")
        # Handle range() specially - generate a counting loop
        if isinstance(node.value, ast.Call) and isinstance(node.value.func, ast.Name):
            if node.value.func.id == "range":
                prelude, header = self._range_loop("__mgen_yf", node.value, set())
                push = f"{gen_vec_type}_push(__mgen_result, __mgen_yf);"
                return f"{{ {' '.join(prelude)} {header} {{ {push} }} }}"
        # For function calls and variables, loop over and push each element
        expr = self._convert_expression(node.value)
        return (
            f"{{ {_declare(gen_vec_type, '__mgen_tmp', expr)}; "
            f"for (int __mgen_yf = 0; __mgen_yf < {gen_vec_type}_size(__mgen_tmp); __mgen_yf++) {{ "
            f"{gen_vec_type}_push(__mgen_result, *{gen_vec_type}_at(__mgen_tmp, __mgen_yf)); }} }}"
        )

    def _convert_return(self, stmt: ast.Return) -> str:
        """Convert return statement.

        Special handling for main(): In C, main() should return 0 for success.
        Python programs may return meaningful values, but Unix convention is
        0 = success, non-zero = failure.
        """
        # A leaked frame would send a later throw to this function's dead stack; an open file loses its buffer.
        pops = " ".join(reversed(self._unwind))
        # Special case: main() should always return 0 for Unix compatibility
        if self.current_function == "main":
            # The value is dropped, but evaluating it may print or raise.
            if stmt.value is not None and any(
                isinstance(n, (ast.Call, ast.BinOp, ast.Subscript)) for n in ast.walk(stmt.value)
            ):
                pops = f"(void)({self._convert_expression(stmt.value)}); {pops}".rstrip()
            return f"{{ {pops} return 0; }}" if pops else "return 0;"

        leaving = pops
        if self._in_constructor:
            if stmt.value is not None and ast.unparse(stmt.value) != "None":
                raise UnsupportedFeatureError(f"__init__ returns {ast.unparse(stmt.value)}: it may only return None")
            return f"{{ {leaving} {self._return_object} }}" if leaving else self._return_object
        ret_type = self.function_return_types.get(self.current_function or "", "int")
        none = stmt.value is None or (isinstance(stmt.value, ast.Constant) and stmt.value.value is None)
        if none and ret_type[:-1] in self._nullable:
            return f"{{ {leaving} return NULL; }}" if leaving else "return NULL;"
        if stmt.value is None or (none and ret_type == "void"):
            return f"{{ {leaving} return; }}" if leaving else "return;"
        value_expr = self._convert_expression(stmt.value)
        if isinstance(stmt.value, (ast.ListComp, ast.SetComp, ast.DictComp)):
            # A bare `-> list` declares vec_int, whatever the comprehension builds.
            built = self._infer_expression_type(stmt.value)
            if built != ret_type:
                raise UnsupportedFeatureError(
                    f"{self.current_function}() returns a {built} but its annotation declares {ret_type}; "
                    "annotate the element type"
                )
        value_expr = self._coerce(stmt.value, value_expr, ret_type)
        if ret_type == "char*":
            if isinstance(stmt.value, ast.Name) and self._owns_str(stmt.value.id):
                value_expr = f"mgen_str_move(&__mgen_scope, &{value_expr})"
            else:
                value_expr = f"mgen_str_return(&__mgen_scope, {value_expr})"
        elif (
            self._is_counted(ret_type)
            and isinstance(stmt.value, ast.Name)
            and self._local_drop(slot := stmt.value.id)
            and value_expr in (slot, f"(*{slot})")
        ):
            if slot in self._bound_once:
                value_expr = f"({{ __mgen_kept_{slot} = NULL; {slot}; }})"
            else:
                value_expr = f"({{ __auto_type __mgen_moved = {slot}; {slot} = NULL; __mgen_moved; }})"
        elif self._is_counted(ret_type):
            value_expr = self._reference(value_expr, ret_type)
            if self._allocates.search(value_expr):
                value_expr = f"({{ (void)__mgen_scope; {value_expr}; }})"
        elif self._allocates.search(value_expr):
            value_expr = f"({{ (void)__mgen_scope; {value_expr}; }})"
        if leaving:
            # Evaluate the result first: it may raise, and it may read the parameters.
            return f"{{ {_slot_type(ret_type)} __mgen_ret = {value_expr}; {leaving} return __mgen_ret; }}"
        return f"return {value_expr};"

    def _map_instance_containers(self, module: ast.Module) -> None:
        """Type each annotation holding class instances: list[P], dict[int, P] and dict[str, P] hold P*.

        Any other container of instances is refused: the type mapping would substitute int for the class.
        """
        for node in ast.walk(module):
            annotation = getattr(node, "annotation", None) if isinstance(node, (ast.arg, ast.AnnAssign)) else None
            if isinstance(node, ast.FunctionDef):
                annotation = node.returns
            if not isinstance(annotation, ast.Subscript):
                continue
            named = [
                n.id for n in ast.walk(annotation.slice) if isinstance(n, ast.Name) and n.id in self._module_classes
            ]
            if not named:
                continue
            c_type = self._instance_container(annotation)
            if c_type is None:
                with _located(node if isinstance(node, ast.stmt) else annotation):
                    if named[0] in self._unhashable and ast.unparse(annotation).startswith(
                        (f"set[{named[0]}", f"dict[{named[0]}")
                    ):
                        raise UnsupportedFeatureError(
                            f"{ast.unparse(annotation)}: '{named[0]}' cannot be a key: {self._unhashable[named[0]]}"
                        )
                    raise UnsupportedFeatureError(
                        f"{ast.unparse(annotation)} holds instances of the class '{named[0]}'; only list[{named[0]}], "
                        f"dict[int, {named[0]}] and dict[str, {named[0]}] of a class or dataclass are supported"
                    )
            self.type_mapping[ast.unparse(annotation)] = c_type

    def _instance_container(self, annotation: ast.Subscript) -> str | None:
        """Return vec_P_ptr, map_int_P_ptr or map_str_P_ptr for list[P], dict[int, P] or dict[str, P], else None."""
        kind = annotation.value.id if isinstance(annotation.value, ast.Name) else ""
        args = annotation.slice.elts if isinstance(annotation.slice, ast.Tuple) else [annotation.slice]
        names = [arg.id if isinstance(arg, ast.Name) else "" for arg in args]
        element = names[-1]
        if kind == "set" and len(names) == 1 and is_key_class(element):
            _register_instance_containers(element)
            return f"set_{element}_ptr"
        held = args[-1]
        if kind in ("list", "dict") and isinstance(held, ast.Subscript) and _names_container(held.value):
            row = self._instance_container(held)
            if row and kind == "list":
                return f"vec_{row}"
            if row and names[0] in ("int", "str"):
                return f"map_{names[0]}_{row}"
        if kind == "dict" and len(names) == 2 and is_key_class(names[0]):
            _register_instance_containers(names[0])
            value = self._instance_container(held) if isinstance(held, ast.Subscript) else None
            return _map_of(f"{names[0]}*", value or self._annotation_c_type(held))
        if element not in self._shared_classes:
            return None
        _register_instance_containers(element)
        if kind == "list" and len(names) == 1:
            return f"vec_{element}_ptr"
        if kind == "dict" and len(names) == 2 and names[0] in ("int", "str"):
            return f"map_{names[0]}_{element}_ptr"
        return None

    def _callee_c_name(self, call: ast.Call) -> str | None:
        """Return the C name of a user function, method or constructor a call reaches."""
        if isinstance(call.func, ast.Name):
            if call.func.id in self.defined_structs:
                return f"{call.func.id}_new"
            return call.func.id
        if isinstance(call.func, ast.Attribute):
            class_name = self._struct_of(call.func.value)
            if class_name is not None:
                return f"{class_name}_{call.func.attr}"
        return None

    def _convert_subscript_store(self, stmt: ast.Assign, target: ast.Subscript) -> str:
        """Convert `d[k] = v`, `xs[i] = v` or `m[i][j] = v`."""
        index = self._convert_expression(target.slice)
        value_expr = self._convert_expression(stmt.value)

        # Check if this is a nested subscript (e.g., result[i][j] = value)
        if isinstance(target.value, (ast.Subscript, ast.Call)):
            row = self._held_type(target.value)
            if not row.startswith(("vec_", "map_")):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(target)} = ... requires {ast.unparse(target.value)} to be a list or dict, "
                    f"got: {_python_type(row) or 'unknown'}"
                )
            key, held = _entry_types(row) or ("int", _ELEMENT_OF_CONTAINER[row])
            self._refuse_mistyped(stmt.value, held)
            self._refuse_mistyped(target.slice, key)
            if row.startswith("map_"):
                store = f"{row}_insert_or_assign(__mgen_row, {index}, {_stored(value_expr, held)});"
            else:
                store = self._store_element(row, "(*__mgen_row)", index, value_expr)
            return f"{{ {row}* __mgen_row = {_address(self._convert_expression(target.value))}; {store} }}"

        # Single subscript assignment
        obj = self._convert_expression(target.value)

        # Determine container type
        if isinstance(target.value, (ast.Name, ast.Attribute)):
            c_type = self._held_type(target.value)

            if c_type:
                held = self._subscript_c_type(target) or ""
                value_expr = self._coerce(stmt.value, value_expr, held)
                if types := _entry_types(c_type):
                    self._refuse_mistyped(target.slice, types[0])
                if c_type.startswith("map_"):
                    # d[k] = v replaces the value of an existing key.
                    return f"{c_type}_insert_or_assign({_address(obj)}, {index}, {_stored(value_expr, held)});"
                elif c_type.startswith("vec_"):
                    return self._store_element(c_type, obj, index, value_expr)

        raise UnsupportedFeatureError("Subscript assignment not supported for this container type")

    def _store_element(self, vec_type: str, obj: str, index: str, value: str) -> str:
        """Store to a list lvalue; the index is checked and may be negative, as in Python."""
        slot = f"{obj}.data[multigen_store_index({index}, {vec_type}_size(&{obj}))]"
        if self._is_counted(element := _ELEMENT_OF_CONTAINER.get(vec_type, "")):
            return self._store_reference(slot, element, self._reference(value, element))
        return f"cstr_assign(&{slot}, {value});" if vec_type in _CSTR_CONTAINERS else f"{slot} = {value};"

    def _convert_assignment(self, stmt: ast.Assign) -> str:
        """Convert assignment statement."""
        if len(stmt.targets) != 1:
            raise UnsupportedFeatureError("Multiple assignment targets not supported")

        target = stmt.targets[0]

        if (
            isinstance(target, (ast.Attribute, ast.Subscript))
            and (stored := self._store_in_order(stmt, target)) is not None
        ):
            return stored

        # Handle attribute assignment (e.g., self.attr = value or obj.attr = value)
        if isinstance(target, ast.Attribute):
            return self._assign_field(target, stmt.value, self._attribute_type(target) or "")

        elif isinstance(target, ast.Subscript):
            return self._convert_subscript_store(stmt, target)

        # Handle simple variable assignment
        elif isinstance(target, ast.Name):
            var_name = target.id
            value_expr = self._convert_expression(stmt.value)

            # Check if variable already declared (prevent shadowing)
            if var_name in self.variable_context:
                # Variable already declared - just reassign
                self._refuse_mistyped(stmt.value, self.variable_context[var_name])
                if self._owns_str(var_name):
                    return self._set_str(var_name, value_expr)
                if self._is_counted(self.variable_context[var_name]):
                    value_expr = self._coerce(stmt.value, value_expr, self.variable_context[var_name])
                    return self._replace_container(var_name, value_expr)
                return f"{var_name} = {value_expr};"
            else:
                # New variable - infer type. A constructor call or a typed field names its type outright.
                value_type = self._known_type(stmt.value) or ""
                if value_type.rstrip("*") in self.defined_structs or (
                    isinstance(stmt.value, ast.Attribute) and self._attribute_type(stmt.value)
                ):
                    inferred_type = value_type
                elif _is_container_type(value_type):
                    # The type engine reads only literals, and takes any other element for an int.
                    inferred_type = value_type
                elif var_name in self.inferred_types:
                    inferred = self.inferred_types[var_name]
                    if inferred.confidence >= TypeConfidence.MEDIUM.value:
                        inferred_type = inferred.c_type
                    else:
                        # Fallback to basic inference
                        inferred_type = value_type
                else:
                    inferred_type = value_type

                if isinstance(stmt.value, ast.Dict) and not stmt.value.keys:
                    inferred_type = self._infer_dict_type_from_usage(var_name) or inferred_type
                if not inferred_type:
                    inferred_type = self._infer_expression_type(stmt.value)
                if var_name in self._hoist and inferred_type in _VOLATILE_SCALARS:
                    return self._declare_hoisted(var_name, inferred_type, value_expr)
                _refuse_unsupported_map(inferred_type)
                self.variable_context[var_name] = inferred_type
                if self._owns_str(var_name):
                    return self._declare_str(var_name, value_expr)
                if self._is_counted(inferred_type):
                    value_expr = self._reference(value_expr, inferred_type)
                declaration = f"{_slot_type(inferred_type)} {var_name} = {value_expr};"
                if var_name in self._hoist:
                    return self._assign_hoisted_container(var_name, inferred_type, declaration)
                owner = self._own(var_name)
                return f"{declaration}\n{owner}" if owner else declaration

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute assignment supported")

    def _convert_annotated_assignment(self, stmt: ast.AnnAssign) -> str:
        """Convert annotated assignment (e.g., x: int = 5 or self.x: int = 5)."""
        # Handle attribute annotation (e.g., self.attr: type = value)
        if isinstance(stmt.target, ast.Attribute):
            c_type = self._annotation_c_type(stmt.annotation)
            if stmt.value:
                return self._assign_field(stmt.target, stmt.value, c_type)
            return f"/* {stmt.target.attr}: {c_type} */"

        # Handle simple variable annotation
        elif isinstance(stmt.target, ast.Name):
            var_name = stmt.target.id
            if (
                var_name in self._hoist
                and stmt.value is not None
                and self._annotation_c_type(stmt.annotation) not in _VOLATILE_SCALARS
            ):
                return self._hoisted_container_annotation(stmt, var_name)
            type_annotation = self._get_type_annotation(stmt.annotation)
            self._type_empty_rows(stmt.value, self._annotation_c_type(stmt.annotation))

            # Check if the value expression has a more specific type than the annotation
            # (e.g., words: list = text.split() should be vec_cstr, not vec_int)
            c_type = None
            if type_annotation in self.type_mapping and self.type_mapping[type_annotation].endswith("_ptr"):
                c_type = self.type_mapping[type_annotation]

            # For empty dict/list/set literals, prefer enhanced type inference over defaults
            is_empty_literal = False
            if stmt.value:
                if isinstance(stmt.value, ast.Dict) and len(stmt.value.keys) == 0:
                    is_empty_literal = True
                elif isinstance(stmt.value, ast.List) and len(stmt.value.elts) == 0:
                    is_empty_literal = True
                elif isinstance(stmt.value, ast.Set) and len(stmt.value.elts) == 0:
                    is_empty_literal = True
                elif (
                    isinstance(stmt.value, ast.Call)
                    and isinstance(stmt.value.func, ast.Name)
                    and stmt.value.func.id == "set"
                    and len(stmt.value.args) == 0
                ):
                    # set() constructor call is also an empty literal
                    is_empty_literal = True

            # For empty dict literals, scan forward to find first subscript assignment to infer type
            # Do this BEFORE enhanced type inference because it's more accurate for this case
            if isinstance(stmt.value, ast.Dict) and len(stmt.value.keys) == 0:
                # A parameterized annotation states the type; usage inference guessed map_int_int for dict[str, int].
                if isinstance(stmt.annotation, ast.Subscript):
                    c_type = self.type_mapping.get(type_annotation) or self.type_engine._map_python_to_c_type(
                        type_annotation
                    )
                inferred_dict_type = None if c_type else self._infer_dict_type_from_usage(var_name)
                if inferred_dict_type:
                    c_type = inferred_dict_type

            # Try enhanced type inference for empty literals if usage-based didn't work
            if not c_type and is_empty_literal and var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                # Use inferred type if confidence is at least MEDIUM
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    c_type = inferred.c_type

            # Otherwise, check value expression type; a literal takes a parameterized annotation's type.
            bare = isinstance(stmt.annotation, ast.Name)
            if not c_type and stmt.value and (bare or not isinstance(stmt.value, _LITERALS)):
                value_type = self._known_type(stmt.value) or ""
                # If the value type is more specific than a generic container, use it
                if value_type == "char*" and type_annotation == "list":
                    c_type = value_type
                elif _is_container_type(value_type) and value_type != "vec_int":
                    c_type = value_type

            # If we didn't get a specific type from value, try enhanced type inference
            if not c_type:
                if var_name in self.inferred_types:
                    inferred = self.inferred_types[var_name]
                    # Use inferred type if confidence is high
                    if inferred.confidence >= TypeConfidence.HIGH.value:
                        c_type = inferred.c_type
                    else:
                        # Fallback to basic mapping
                        c_type = self.type_mapping.get(type_annotation, type_annotation)
                else:
                    c_type = self.type_mapping.get(type_annotation, type_annotation)

            # Check if this is a nested container (e.g., matrix: list that appends other lists)
            if var_name in self.nested_containers and type_annotation == "list" and not c_type.startswith("vec_vec_"):
                c_type = "vec_vec_int"
            if isinstance(stmt.value, _LITERALS):
                # Checked first: the literal branches below convert element by element.
                self._refuse_mistyped(stmt.value, c_type)

            # Python allows re-annotation; C allows one declaration per scope.
            declared = self.variable_context.get(var_name)
            if declared is not None or var_name in self._hoist:
                if declared is not None and declared != c_type:
                    raise UnsupportedFeatureError(f"'{var_name}' is re-annotated as {c_type}, was {declared}")
                if declared is not None and c_type not in _VOLATILE_SCALARS:
                    raise UnsupportedFeatureError(f"Re-annotating container '{var_name}' is not supported")
                if stmt.value is None:
                    if declared is None:
                        self._declare_hoisted(var_name, c_type, "")
                    return ""
                value_expr = self._convert_expression(stmt.value)
                self._refuse_mistyped(stmt.value, c_type)
                if declared is None:
                    return self._declare_hoisted(var_name, c_type, value_expr)
                if self._owns_str(var_name):
                    return self._set_str(var_name, value_expr)
                if self._is_counted(c_type):
                    return self._replace_container(var_name, value_expr)
                return f"{var_name} = {value_expr};"

            self.variable_context[var_name] = c_type

            # Track container variables for STC declaration generation
            if type_annotation in ["list", "dict", "set"]:
                # Default to int element type for containers
                if var_name not in self.container_variables:
                    self.container_variables[var_name] = {
                        "type": type_annotation,
                        "element_type": "int",
                        "c_type": c_type,
                    }

            if stmt.value:
                if (built := self._literal_init(c_type, var_name, stmt.value)) is not None:
                    return self._with_owner(var_name, built)
                else:
                    value_expr = self._coerce(stmt.value, self._convert_expression(stmt.value), c_type)
                    owner = f"\n{self._own(var_name)}" if self._own(var_name) else ""
                    if self._owns_str(var_name):
                        return self._declare_str(var_name, value_expr)
                    if self._is_counted(c_type):
                        value_expr = self._reference(value_expr, c_type)
                    return f"{_slot_type(c_type)} {var_name} = {value_expr};{owner}"
            else:
                # Declaration without initialization
                if self._owns_str(var_name):
                    return self._declare_str(var_name, None)
                if self._is_counted(c_type):
                    return f"{_slot_type(c_type)} {var_name} = NULL;\n{self._own(var_name)}"
                return f"{c_type} {var_name};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute annotation supported")

    def _assign_field(self, target: ast.Attribute, value: ast.expr, c_type: str) -> str:
        if is_enum_class(self._struct_of(target.value) or "") and not str(self.current_function).endswith("_new"):
            raise UnsupportedFeatureError(f"{ast.unparse(target)}: Python does not let a program set this attribute")
        """Assign `obj.field = value`; a container literal is built in a temporary first."""
        if isinstance(value, _LITERALS):
            self._refuse_mistyped(value, c_type)
        self._type_empty_rows(value, c_type)
        field = self._member(target.value, self._convert_expression(target.value), target.attr)
        if _is_container_type(c_type):
            return self._store_container(field, c_type, value)
        value_expr = self._convert_expression(value)
        if not isinstance(value, _LITERALS):
            self._refuse_mistyped(value, c_type)
        if c_type == "char*":
            return self._set_str(field, value_expr)
        if self._is_instance(c_type):
            return f"MGEN_SET({field}, {self._reference(value_expr)});"
        return f"{field} = {value_expr};"

    def _store_container(self, slot: str, c_type: str, value: ast.expr) -> str:
        """Store a container in a name or field; a literal is built first, since its elements may read the old one."""
        self._type_empty_rows(value, c_type)
        empty = not isinstance(value, _LITERALS) or not any(
            isinstance(n, ast.expr) for n in ast.iter_child_nodes(value)
        )
        temp = self._generate_temp_var_name("built")
        if empty or (built := self._literal_init(c_type, temp, value)) is None:
            code = self._convert_expression(value)
            return self._store_reference(slot, c_type, self._reference(self._coerce(value, code, c_type), c_type))
        lines = [built[0], f"MGEN_OWN({temp}, mgen_box_release_slot);", *built[1:]]
        lines.append(self._store_reference(slot, c_type, f"mgen_box_retain({temp})"))
        return "\n".join(["{", *(f"    {line}" for line in lines), "}"])

    def _stored_value(self, value: ast.expr, c_type: str) -> str:
        """Convert a value for a slot of type c_type."""
        return _stored(self._coerce(value, self._convert_expression(value), c_type), c_type)

    @staticmethod
    def _type_empty_rows(value: ast.expr | None, c_type: str) -> None:
        """Type the `[]` that a comprehension makes for each entry by the slot the comprehension fills."""
        made = (
            value.value if isinstance(value, ast.DictComp) else value.elt if isinstance(value, ast.ListComp) else None
        )
        if isinstance(made, ast.List) and not made.elts and (row := _row_type(c_type)):
            made.c_type = row  # type: ignore[attr-defined]

    def _literal_init(self, c_type: str, var_name: str, value: ast.expr) -> list[str] | None:
        """Return statements declaring `var_name` from a list, dict or set literal, else None."""
        entries = self._literal_entries(c_type, var_name, value)
        return None if entries is None else [f"{c_type}* {var_name} = {c_type}_new();", *entries]

    def _literal_entries(self, c_type: str, target: str, value: ast.expr) -> list[str] | None:
        """Return statements storing a literal's elements in the container `target` points to, else None."""
        statements = []
        if isinstance(value, ast.List) and c_type.startswith("vec_"):
            for element in value.elts:
                element_code = self._convert_expression(element)
                # vec_cstr holds STC cstr: a literal is wrapped, any other str is copied.
                if c_type == "vec_cstr":
                    literal = isinstance(element, ast.Constant)
                    element_code = f"cstr_lit({element_code})" if literal else f"cstr_from({element_code})"
                statements.append(f"{self._push(c_type, target, element_code)};")
            return statements
        if isinstance(value, ast.Dict) and (types := _entry_types(c_type)):
            for key, item in zip(value.keys, value.values):
                if key is not None:
                    binds, (key, item) = self._bind_in_order([key, item])
                    key_code, value_code = self._convert_expression(key), self._stored_value(item, types[1])
                    insert = f"{c_type}_insert_or_assign({target}, {key_code}, {value_code});"
                    statements.append(f"{{ {' '.join(binds)} {insert} }}" if binds else insert)
            return statements
        if isinstance(value, ast.Set) and c_type.startswith("set_"):
            for element in value.elts:
                code = self._convert_expression(element)
                statements.append(f"{self._set_add(c_type, f'(*{target})', code)};")
            return statements
        return None

    def _convert_augmented_assignment(self, stmt: ast.AugAssign) -> str:
        """Convert augmented assignment (+=, -=, etc.) to C syntax."""
        if isinstance(stmt.target, ast.Name) and stmt.target.id not in self.variable_context:
            raise TypeMappingError(f"Variable '{stmt.target.id}' must be declared before augmented assignment")
        if isinstance(stmt.target, ast.Subscript):
            return self._augment_subscript(stmt, stmt.target)
        if isinstance(stmt.target, (ast.Name, ast.Attribute)):
            loaded = ast.Name(stmt.target.id, ast.Load()) if isinstance(stmt.target, ast.Name) else stmt.target
            target_type = self._value_type(loaded)
            if (
                isinstance(stmt.target, ast.Attribute)
                and (self._has_effects(stmt.value) or self._has_effects(stmt.target))
                and not _is_container_type(target_type)
            ):
                return self._augment_field(stmt, stmt.target, target_type)
            if target_type in ("int", "bool") and self._is_float_expr(stmt.value):
                # Python rebinds the name to a float; the C variable would truncate it.
                raise UnsupportedFeatureError(f"{ast.unparse(stmt)} makes the int '{ast.unparse(loaded)}' a float")
            if isinstance(stmt.op, ast.Pow) and target_type in ("int", "double"):
                power = self._convert_binary_op(ast.BinOp(loaded, ast.Pow(), stmt.value))
                return f"{self._convert_expression(loaded)} = {power};"
            if target_type == "char*" and isinstance(stmt.op, ast.Mult):
                product = ast.copy_location(ast.BinOp(loaded, stmt.op, stmt.value), stmt)
                return self._convert_assignment(ast.copy_location(ast.Assign([stmt.target], product), stmt))
            if target_type == "char*" or _is_container_type(target_type):
                if not isinstance(stmt.op, _in_place_ops(target_type)):
                    raise UnsupportedFeatureError(f"{ast.unparse(stmt)} is not supported on a {target_type}")
                if isinstance(loaded, ast.Attribute) and self._changes.in_expression(
                    stmt.value, self._is_string_type, self._is_plain
                ):
                    return self._augment_field(stmt, loaded, target_type)
                lvalue = self._convert_expression(loaded)
                owned = not isinstance(loaded, ast.Name) or self._owns_str(loaded.id)
                if target_type == "char*" and owned and (known := self._text_description(loaded, lvalue)):
                    return f"mgen_text_append(&{lvalue}, {known}, {self._convert_expression(stmt.value)});"
                if target_type == "char*":
                    return self._set_str(
                        lvalue, f"multigen_str_concat({lvalue}, {self._convert_expression(stmt.value)})"
                    )
                return f"{self._extend(stmt.op, lvalue, target_type, stmt.value)};"
        # Handle C-specific operators
        op_str: str
        if (
            isinstance(stmt.op, (ast.FloorDiv, ast.Mod))
            and isinstance(stmt.target, ast.Name)
            and self._is_int_operation(stmt.target, stmt.value)
        ):
            call = self._int_floor_op_call(stmt.op, stmt.target.id, self._convert_expression(stmt.value))
            return f"{stmt.target.id} = {call};"
        elif (
            isinstance(stmt.op, (ast.FloorDiv, ast.Mod))
            and isinstance(stmt.target, ast.Name)
            and self._is_float_operation(stmt.target, stmt.value)
        ):
            call = self._float_floor_op_call(stmt.op, stmt.target.id, self._convert_expression(stmt.value))
            return f"{stmt.target.id} = {call};"
        elif isinstance(stmt.op, ast.FloorDiv):
            op_str = "/="
        else:
            # Use standard augmented assignment operator mapping from converter_utils
            op_result = get_augmented_assignment_operator(stmt.op)
            if op_result is None:
                raise UnsupportedFeatureError(f"Unsupported augmented assignment operator: {type(stmt.op).__name__}")
            op_str = op_result

        # A result outside 64 bits stops the program instead of wrapping; / raises on a zero divisor.
        checked = None
        if isinstance(stmt.target, (ast.Name, ast.Attribute)):
            target = ast.Name(stmt.target.id, ast.Load()) if isinstance(stmt.target, ast.Name) else stmt.target
            if isinstance(stmt.op, ast.Div) and self._is_int_expr(target):
                # Python's / makes the int a float; C's /= on a long long truncates.
                name = ast.unparse(stmt.target)
                raise UnsupportedFeatureError(f"'/=' makes the int '{name}' a float, which is not supported")
            if isinstance(stmt.op, ast.Div):
                checked = "multigen_truediv_float"
            elif type(stmt.op) in _CHECKED_INT_OPS and self._is_int_operation(target, stmt.value):
                checked = _CHECKED_INT_OPS[type(stmt.op)]

        # Check if target is a simple variable
        if isinstance(stmt.target, ast.Name):
            var_name = stmt.target.id
            value_expr = self._convert_expression(stmt.value)
            if checked:
                return f"{var_name} = {checked}({var_name}, {value_expr});"
            return f"{var_name} {op_str} {value_expr};"

        # Check if target is an attribute (e.g., self.attr += value or obj.attr += value)
        elif isinstance(stmt.target, ast.Attribute):
            obj = self._convert_expression(stmt.target.value)
            attr_name = stmt.target.attr
            value_expr = self._convert_expression(stmt.value)
            member = self._member(stmt.target.value, obj, attr_name)
            if checked:
                return f"{member} = {checked}({member}, {value_expr});"
            return f"{member} {op_str} {value_expr};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute augmented assignments supported")

    def _augment_field(self, stmt: ast.AugAssign, target: ast.Attribute, c_type: str) -> str:
        """Convert `obj.x op= v` to a store of `old op v`, with `old = obj.x` read before `v`, as Python does."""
        if not c_type:
            raise UnsupportedFeatureError(f"{ast.unparse(stmt)} is not supported: the field's type is unknown")
        steps: list[str] = []
        place = target
        if not isinstance(target.value, ast.Name):
            place = ast.copy_location(ast.Attribute(self._hold(target.value, steps), target.attr, ast.Load()), target)
        old = self._hold(place, steps)
        if _is_container_type(c_type):
            # Python changes the list or set it read, then stores it back.
            assert isinstance(old, ast.Name)
            extend = self._extend(stmt.op, self._convert_expression(old), c_type, stmt.value)
            return f"{{ {' '.join(steps)} {extend}; {self._assign_field(place, old, c_type)} }}"
        value = ast.copy_location(ast.BinOp(old, stmt.op, stmt.value), stmt)
        with self._naming_operands([target], [old]):
            store = self._convert_assignment(ast.copy_location(ast.Assign([place], value), stmt))
        return f"{{ {' '.join(steps)} {store} }}"

    def _augment_subscript(self, stmt: ast.AugAssign, target: ast.Subscript) -> str:
        """Convert `t[k] op= v` to a store of `old op v`, with `old = t[k]` read before `v`, as Python does."""
        shown = ast.unparse(stmt)

        plain = isinstance(target.value, ast.Name) and isinstance(target.slice, (ast.Name, ast.Constant))
        if not plain and (_may_have_effects(target) or _may_have_effects(stmt.value) or self._must_pin(target)):
            # C evaluates the container and key twice: to read, and to store after the value.
            steps: list[str] = []
            value = target.value if isinstance(target.value, ast.Name) else self._hold(target.value, steps)
            key = (
                target.slice if isinstance(target.slice, (ast.Name, ast.Constant)) else self._hold(target.slice, steps)
            )
            held = copy.copy(stmt)
            held.target = ast.copy_location(ast.Subscript(value, key, target.ctx), target)
            with self._naming_operands([target.value, target.slice], [value, key]):
                return f"{{ {' '.join(steps)} {self._augment_subscript(held, held.target)} }}"
        load = ast.copy_location(ast.Subscript(target.value, target.slice, ast.Load()), target)
        c_type = self._subscript_c_type(load) or ""
        if _is_container_type(c_type) and isinstance(stmt.op, _in_place_ops(c_type)):
            # As for a field: the container changes in place, and is stored back.
            steps = []
            value, key = self._hold(target.value, steps), self._hold(target.slice, steps)
            place = ast.copy_location(ast.Subscript(value, key, ast.Load()), target)
            row = self._hold(place, steps)
            assert isinstance(row, ast.Name)
            extend = self._extend(stmt.op, self._convert_expression(row), c_type, stmt.value)
            store = ast.copy_location(ast.Assign([place], row), stmt)
            return f"{{ {' '.join(steps)} {extend}; {self._convert_subscript_store(store, place)} }}"
        if not c_type or _is_container_type(c_type):
            raise UnsupportedFeatureError(f"{shown} is not supported on a {_python_type(c_type) or 'value'} element")
        old = self._generate_temp_var_name("old")
        result = ast.copy_location(ast.BinOp(ast.Name(old, ast.Load()), stmt.op, stmt.value), stmt)
        store = ast.copy_location(ast.Assign([target], result), stmt)
        read = self._convert_expression(load)
        self.variable_context[old] = c_type
        try:
            return f"{{ {c_type} {old} = {read}; {self._convert_assignment(store)} }}"
        except UnsupportedFeatureError as error:
            # Name the user's subscript in the diagnostic, not the temporary.
            raise UnsupportedFeatureError(str(error).replace(old, ast.unparse(load))) from error
        finally:
            del self.variable_context[old]

    def _convert_expression(self, expr: ast.expr) -> str:
        """Convert Python expression to C expression."""
        if isinstance(expr, ast.Call):
            expr = self._with_every_argument(expr)
        if isinstance(expr, ast.Subscript) and hasattr(expr, LAST_KEY):
            return self._last_key(expr)
        if isinstance(expr, ast.BinOp) and hasattr(expr, IN_TURN) and (merged := self._merged_dicts(expr)) is not None:
            return merged
        if (ordered := self._convert_in_order(expr)) is not None:
            return ordered
        if (bound := self._bind_field_owner(expr)) is not None:
            return bound
        if isinstance(expr, ast.Constant):
            return self._convert_constant(expr)
        elif isinstance(expr, ast.Name):
            math_name = self._math_name(expr)
            if expr.id in self._caught_names:
                return f"mgen_caught_text(&{self._caught_names[expr.id]})"
            if math_name:
                return self._math_constant(math_name)
            return f"(*{expr.id})" if _is_container_type(self.variable_context.get(expr.id, "")) else expr.id
        elif isinstance(expr, ast.BinOp):
            return self._convert_binary_op(expr)
        elif isinstance(expr, ast.UnaryOp):
            return self._convert_unary_op(expr)
        elif isinstance(expr, ast.NamedExpr):
            return self._convert_named(expr)
        elif isinstance(expr, ast.Compare):
            return self._convert_compare(expr)
        elif isinstance(expr, Once):
            return self._convert_once(expr)
        elif isinstance(expr, ast.BoolOp):
            return self._convert_boolop(expr)
        elif isinstance(expr, ast.IfExp):
            return self._convert_if_exp(expr)
        elif isinstance(expr, ast.Call):
            code = self._convert_call(expr)
            if (made := self._made_type(expr)) is not None:
                return (
                    f"(*({made}*)mgen_box_temp({code}))"
                    if _is_container_type(made)
                    else f"(({made})mgen_temp_own({code}))"
                )
            return self._held_instance(expr, code)
        elif isinstance(expr, ast.Attribute):
            return self._held_instance(expr, self._convert_attribute(expr))
        elif isinstance(expr, ast.Subscript):
            return self._held_instance(expr, self._convert_subscript(expr))
        elif isinstance(expr, (ast.ListComp, ast.SetComp, ast.DictComp)):
            return self._convert_comprehension(expr)
        elif isinstance(expr, _LITERALS):
            return self._convert_literal(expr)
        elif isinstance(expr, ast.JoinedStr):
            return self._convert_f_string(expr)
        else:
            # A comment where a value belongs produces C that does not compile,
            # and the pipeline reported success for it. Refuse instead.
            raise UnsupportedFeatureError(f"Unsupported expression {type(expr).__name__}")

    def _bind_field_owner(self, expr: ast.expr) -> str | None:
        """Bind `f(x)` in `f(x)[0]` or `f(x).pop()` first: the C for the operation names the container twice."""
        if isinstance(expr, ast.Subscript):
            place: ast.expr = expr.value
        elif isinstance(expr, ast.Call) and isinstance(expr.func, ast.Attribute):
            place = expr.func.value
        elif isinstance(expr, ast.Compare) and len(expr.comparators) == 1:
            place = expr.comparators[0]
        else:
            return None
        made = not isinstance(expr, ast.Compare) and self._makes_container(place)
        if (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and expr.func.attr in ("update", "extend")
        ):
            made |= isinstance(place, ast.Subscript)  # A loop that may run no times would not raise for a missing key.
        if isinstance(place, ast.Name) or not (made or self._has_effects(place)):
            return None
        binds: list[str] = []
        if _is_container_type(self._held_type(place)):
            bound = self._hold(place, binds)
        else:
            return None
        new = copy.copy(expr)
        if isinstance(new, ast.Subscript):
            new.value = bound
        elif isinstance(new, ast.Call):
            assert isinstance(expr, ast.Call) and isinstance(expr.func, ast.Attribute)
            new.func = ast.copy_location(ast.Attribute(bound, expr.func.attr, expr.func.ctx), expr.func)
        elif isinstance(new, ast.Compare):
            new.comparators = [bound]
        with self._naming_operands([place], [bound]):
            return self._after(binds, self._convert_expression(new), new)

    def _after(self, binds: list[str], code: str, expr: ast.expr) -> str:
        """Return an expression that runs `binds` first; a list stays an lvalue."""
        if _is_container_type(self._known_type(expr) or ""):
            return f"(*({{ {' '.join(binds)} {_address(code)}; }}))"
        return f"({{ {' '.join(binds)} {code}; }})"

    def _made_type(self, call: ast.Call) -> str | None:
        """Return the type of the list or instance a call hands its caller a reference to, else None."""
        c_name = self._callee_c_name(call) or ""
        if isinstance(call.func, ast.Name) and call.func.id in self._shared_classes:
            return f"{call.func.id}*"
        if c_name in self.function_return_types:
            made = self.function_return_types[c_name]
        elif isinstance(call.func, ast.Attribute) and call.func.attr == "pop":
            made = self._known_type(call) or ""
        else:
            return None
        return made if self._is_counted(made) else None

    def _held_instance(self, expr: ast.expr, code: str) -> str:
        """Keep a list or instance read from a field or element for the statement, if a call in it may remove it."""
        return self._held_code(self._known_type(expr) or "", code) if self._holding else code

    def _held_code(self, c_type: str, code: str) -> str:
        return self._hold_for_statement(c_type, code) if self._holding else code

    def _hold_for_statement(self, c_type: str, code: str) -> str:
        """Keep a list or instance until the statement ends, whatever the statement removes."""
        if not self._is_counted(c_type):
            return code
        if _is_container_type(c_type):
            return code if _made_box(code) else f"(*({c_type}*)mgen_box_hold({_address(code)}))"
        return f"(({c_type})mgen_temp_hold({code}))"

    def _convert_in_order(self, expr: ast.expr) -> str | None:
        """Convert an expression whose operands must run left to right, or return None if any order will do.

        C leaves the order of operands and call arguments unspecified: gcc runs arguments right to left on
        x86-64, clang left to right. Operands are bound to temporaries, which then stand for them in `expr`.
        """
        if (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and not hasattr(expr.func, "failure")
            and self._may_be_none(expr.func.value)
            and any(map(self._has_effects, expr.args))
        ):
            # None has no such method, which Python finds before it evaluates the arguments.
            checks: list[str] = []
            receiver = self._hold(expr.func.value, checks)
            assert isinstance(receiver, ast.Name)
            checks.append(f'(void)MGEN_SOME({receiver.id}, "{expr.func.attr}");')
            self._not_none.add(receiver.id)
            checked = copy.copy(expr)
            checked.func = ast.copy_location(ast.Attribute(receiver, expr.func.attr, expr.func.ctx), expr.func)
            with self._naming_operands([expr.func.value], [receiver]):
                return self._after(checks, self._convert_expression(checked), checked)
        fields = self._unordered_operands(expr)
        nodes = [node for node, _ in fields]
        if (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and expr.func.attr == "append"
            and len(nodes) == 2
            and _is_container_type(self._held_type(nodes[0]))
            and self._has_effects(nodes[1])
        ):
            # The element is evaluated once, after the list: bound, a new object would need a second reference.
            binds: list[str] = []
            bound = [self._hold(nodes[0], binds), nodes[1]]
        else:
            # The C for these reads a container, which Python reads after every operand has run.
            on_container = (
                any(_is_container_type(self._held_type(node)) for node in nodes)
                if isinstance(expr, (ast.BinOp, ast.Compare, ast.Subscript))
                else isinstance(expr, ast.Call)
                and isinstance(expr.func, ast.Attribute)
                and expr.func.attr != "append"
                and _is_container_type(self._held_type(expr.func.value))
            )
            binds, bound = self._bind_in_order(nodes, always=on_container)
        if not binds:
            return None
        ordered = copy.copy(expr)
        for (_, replace), node in zip(fields, bound):
            replace(ordered, node)
        with self._naming_operands(nodes, bound):
            return self._after(binds, self._convert_expression(ordered), ordered)

    def _unordered_operands(self, expr: ast.expr) -> list[tuple[ast.expr, Callable[[Any, ast.expr], None]]]:
        """Return the operands C may run in any order, in Python's order, each with a setter for a copy of expr."""

        def field(name: str) -> tuple[ast.expr, Callable[[Any, ast.expr], None]]:
            return getattr(expr, name), lambda new, node: setattr(new, name, node)

        def item(name: str, index: int) -> tuple[ast.expr, Callable[[Any, ast.expr], None]]:
            def replace(new: Any, node: ast.expr) -> None:
                items = list(getattr(new, name))
                items[index] = node
                setattr(new, name, items)

            return getattr(expr, name)[index], replace

        if isinstance(expr, ast.BinOp):
            return [field("left"), field("right")]
        if isinstance(expr, ast.Compare):
            return [field("left"), *(item("comparators", i) for i in range(len(expr.comparators)))]
        if isinstance(expr, ast.Subscript) and isinstance(expr.slice, ast.Slice):
            bounds = expr.slice

            def bound(name: str) -> tuple[ast.expr, Callable[[Any, ast.expr], None]]:
                def replace(new: Any, node: ast.expr) -> None:
                    new.slice = copy.copy(new.slice)
                    setattr(new.slice, name, node)

                return getattr(bounds, name), replace

            return [field("value"), *(bound(n) for n in ("lower", "upper", "step") if getattr(bounds, n) is not None)]
        if isinstance(expr, ast.Subscript):
            return [field("value"), field("slice")]
        if isinstance(expr, ast.Call):
            if isinstance(expr.func, ast.Name) and expr.func.id in ("print", "min", "max"):
                return []  # Each binds its own arguments in order.
            operands = [item("args", i) for i in range(len(expr.args))]
            func = expr.func
            if (
                isinstance(func, ast.Attribute)
                and not self._names_library(func)
                and not isinstance(func.value, ast.Name)
            ):

                def replace_receiver(new: Any, node: ast.expr) -> None:
                    new.func = copy.copy(new.func)
                    new.func.value = node

                operands.insert(0, (func.value, replace_receiver))
            if reads := getattr(func, "reads", None):  # An operator reads its operands left to right.
                first = len(operands) - len(expr.args)
                operands = [operands[at + first] for at in reads if at + first >= 0]
            return operands
        return []

    def _names_library(self, func: ast.Attribute) -> bool:
        """Report whether a call's attribute names a math, standard-library or file function."""
        return (
            self._math_name(func) is not None
            or self._stdlib_attribute(func) is not None
            or (isinstance(func.value, ast.Name) and func.value.id in self._open_files)
        )

    def _has_effects(self, expr: ast.expr) -> bool:
        """Report whether evaluating expr may print, change an object or call something that does."""
        return self._effects.in_expression(expr, self._is_string_type, self._is_plain, self._is_builtin)

    def _is_builtin(self, expr: ast.expr) -> bool:
        """Report whether an expression surely is a number, text, tuple or container."""
        try:
            held = _canonical_type(self._known_type(expr) or "")
        except UnsupportedFeatureError:
            return False
        return held in _SCALAR_TYPES or _is_container_type(held) or self._is_generated_class(held)

    def _is_plain(self, expr: ast.expr) -> bool:
        """Report whether an expression surely holds no instance of a class of the module."""
        try:
            held = _canonical_type(self._known_type(expr) or "")
        except UnsupportedFeatureError:
            return False
        return held in _SCALAR_TYPES or (_is_container_type(held) and not self._held_classes(held))

    def _bind_in_order(self, nodes: list[ast.expr], always: bool = False) -> tuple[list[str], list[ast.expr]]:
        """Return declarations that evaluate `nodes` in order, and the nodes to use after them.

        A node that no other's effects reach stays as it is. `always` binds even a lone node with effects.
        """
        effects = [self._has_effects(node) for node in nodes]
        if not any(effects):
            return [], nodes
        last = max(index for index, found in enumerate(effects) if found)
        again = assigned_names(nodes)

        def fixed(node: ast.expr) -> bool:
            # No call can rebind a local, but `:=` can.
            return (
                isinstance(node, ast.Constant)
                or _empty_call(node)
                or (isinstance(node, ast.Name) and node.id not in again)
                or (
                    isinstance(node, _LITERALS) and not any(isinstance(n, ast.expr) for n in ast.iter_child_nodes(node))
                )
            )

        others = [index for index, node in enumerate(nodes) if index != last and not fixed(node)]
        if not others and not always:
            return [], nodes
        binds: list[str] = []
        bound = list(nodes)
        for index, node in enumerate(nodes[: last + 1]):
            if not fixed(node):
                bound[index] = self._hold(node, binds)
        return binds, bound

    def _hold(self, node: ast.expr, binds: list[str], name: str = "") -> ast.expr:
        """Append a declaration holding node's value to `binds`; return the temporary's name node."""
        c_type = self._value_type(node)
        if not c_type or c_type == "void":
            raise UnsupportedFeatureError(
                f"{ast.unparse(node)} must run before the operands after it: bind it to a variable first"
            )
        code = self._convert_expression(node)
        name = name or self._generate_temp_var_name("val")
        code = self._keep_operand(node, code)
        if _is_container_type(c_type):
            binds.append(f"{_declare(c_type, name, code)};")
        else:
            binds.append(f"__auto_type {name} = {code};")
        self.variable_context[name] = c_type
        return ast.copy_location(ast.Name(name, ast.Load()), node)

    def _keep_operand(self, node: ast.expr, code: str) -> str:
        """Return a str operand's value as a temporary, so an operand run after it cannot free it.

        A name, list or instance needs one only where `:=` may rebind the name that holds it.
        """
        if self.current_function_ast is not None and (named := assigned_names([self.current_function_ast])):
            if self._is_counted(c_type := self._value_type(node)):
                return self._hold_for_statement(c_type, code)
            if isinstance(node, ast.Name) and node.id in named and c_type == "char*":
                return f"mgen_str_copy({code})"
        if isinstance(node, (ast.Name, ast.Constant)) or not self._is_string_type(node):
            return code
        return f"mgen_temp_str(mgen_str_own({code}, __mgen_scope.mark))"

    def _copy_borrowed(self, call: ast.Call, args: list[str]) -> list[str]:
        """Copy each str argument read from a field or element, if the callee may change what it was read from."""
        if not self._has_effects(call):
            return args
        return [
            f"mgen_str_copy({code})"
            if self._is_string_type(node)
            and (
                isinstance(node, (ast.Attribute, ast.Subscript, ast.IfExp, ast.BoolOp))
                or (isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute) and node.func.attr == "get")
                or (isinstance(node, ast.Name) and node.id in self._borrowed_targets)
            )
            else code
            for node, code in zip(call.args, args)
        ]

    def _pin(self, place: ast.expr, binds: list[str]) -> ast.expr:
        """Bind the effects in the path to a stored value, in order; return the path without them."""
        if isinstance(place, ast.Name) or not self._must_pin(place):
            return place
        if isinstance(place, ast.Attribute):
            pinned: ast.expr = ast.Attribute(self._pin(place.value, binds), place.attr, place.ctx)
        elif isinstance(place, ast.Subscript) and not isinstance(place.slice, ast.Slice):
            value = (self._hold if self._has_effects(place.slice) else self._pin)(place.value, binds)
            index = self._hold(place.slice, binds) if self._has_effects(place.slice) else place.slice
            pinned = ast.Subscript(value, index, place.ctx)
        else:
            return self._hold(place, binds)
        return ast.copy_location(pinned, place)

    def _must_pin(self, place: ast.expr) -> bool:
        """Report whether the path to a stored value has effects, or starts at a container it makes."""
        while not self._has_effects(place):
            if self._makes_container(place):
                return True
            if not isinstance(place, (ast.Attribute, ast.Subscript)):
                return False
            place = place.value
        return True

    @contextmanager
    def _naming_operands(self, nodes: list[ast.expr], bound: list[ast.expr]) -> Iterator[None]:
        """Make a refusal name the user's operands, not the temporaries that stand for them."""
        try:
            yield
        except UnsupportedFeatureError as error:
            message = str(error)
            for node, name in zip(nodes, bound):
                if node is not name and isinstance(name, ast.Name):
                    text = ast.unparse(getattr(node, "shown", node))
                    message = re.sub(rf"\b{name.id}\b", lambda _, text=text: text, message)  # type: ignore[misc]
            if message == str(error):
                raise
            raise UnsupportedFeatureError(message) from error

    def _store_in_order(self, stmt: ast.Assign, target: ast.Attribute | ast.Subscript) -> str | None:
        """Convert a store whose value, object and index must run in that order; None if any order will do."""
        value, place = stmt.value, target.value
        if not (self._has_effects(value) or self._must_pin(target)):
            return None
        steps: list[str] = []
        if (
            isinstance(place, ast.Name)
            and not (isinstance(target, ast.Subscript) and self._has_effects(target.slice))
            and not self._may_be_none(place)
        ):
            # The address of a field, or of a dict whose key is fixed, does not depend on the value.
            held = self._held_type(place)
            is_map = held.startswith("map_")
            if isinstance(target, ast.Attribute) or (is_map and isinstance(target.slice, (ast.Constant, ast.Name))):
                return None
        empty = isinstance(value, _LITERALS) and not any(isinstance(n, ast.expr) for n in ast.iter_child_nodes(value))
        if not (isinstance(value, (ast.Constant, ast.Name)) or empty or _empty_call(value)):
            value = self._hold(value, steps)
        new_target = self._pin(target, steps)
        assert isinstance(new_target, (ast.Attribute, ast.Subscript))
        store = ast.copy_location(ast.Assign([new_target], value), stmt)
        with self._naming_operands([stmt.value], [value]):
            stored = (
                self._assign_field(new_target, value, self._attribute_type(new_target) or "")
                if isinstance(new_target, ast.Attribute)
                else self._convert_subscript_store(store, new_target)
            )
        return f"{{ {' '.join(steps)} {stored} }}"

    def _convert_constant(self, expr: ast.Constant) -> str:
        """Convert constant values."""
        if isinstance(expr.value, str):
            return f'"{c_text(expr.value)}"'
        elif isinstance(expr.value, bool):
            return "true" if expr.value else "false"
        elif expr.value is None:
            return "NULL"
        elif isinstance(expr.value, int) and not -(2**63) <= expr.value < 2**63:
            raise UnsupportedFeatureError(f"Integer literal {expr.value} needs more than 64 bits")
        else:
            return str(expr.value)

    def _refuse_operand_types(self, expr: ast.BinOp) -> None:
        """Refuse scalar operands Python rejects with TypeError: C would compute something."""
        left, right = (_canonical_type(self._value_type(e)) for e in (expr.left, expr.right))
        if left not in _SCALAR_TYPES or right not in _SCALAR_TYPES:
            return
        numeric = {"int", "bool"}
        if "char*" in (left, right):
            allowed = (isinstance(expr.op, ast.Add) and left == right) or self._is_repeat(expr)
        elif isinstance(expr.op, (*_BITWISE_OPS, ast.LShift, ast.RShift)):
            allowed = left in numeric and right in numeric
        else:
            allowed = True
        if not allowed:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} is not supported for operands {_python_type(left)} and {_python_type(right)}"
            )

    def _convert_binary_op(self, expr: ast.BinOp) -> str:
        """Convert binary operations."""
        if isinstance(expr.op, _SET_OPS) and (made := self._combined_sets(expr)) is not None:
            return made
        if isinstance(expr.op, ast.BitOr) and (merged := self._merged_dicts(expr)) is not None:
            return merged
        self._refuse_operand_types(expr)
        left = self._convert_expression(expr.left)
        right = self._convert_expression(expr.right)
        if self._is_repeat(expr):
            self.includes_needed.add('#include "multigen_string_ops.h"')
            text, count = (left, right) if self._is_string_type(expr.left) else (right, left)
            return f"multigen_str_repeat({text}, {count})"

        # Handle C-specific operators
        if isinstance(expr.op, ast.Pow):
            if self._is_int_operation(expr.left, expr.right) and not _is_negative_int_literal(expr.right):
                # pow() goes through double, which loses precision above 2**53.
                return f"multigen_pow_int({left}, {right})"
            return f"multigen_pow_float({left}, {right})"
        elif isinstance(expr.op, (ast.FloorDiv, ast.Mod)) and self._is_int_operation(expr.left, expr.right):
            # C truncates toward zero; Python floors.
            return self._int_floor_op_call(expr.op, left, right)
        elif isinstance(expr.op, (ast.FloorDiv, ast.Mod)) and self._is_float_operation(expr.left, expr.right):
            return self._float_floor_op_call(expr.op, left, right)
        elif isinstance(expr.op, ast.FloorDiv):
            return f"({left} / {right})"
        elif isinstance(expr.op, ast.Div):
            # Python / is true division even on two ints, and raises on a zero divisor.
            if self._is_int_operation(expr.left, expr.right):
                return f"multigen_truediv_int({left}, {right})"
            return f"multigen_truediv_float({left}, {right})"
        elif _is_container_type(self._value_type(expr.left)) or _is_container_type(self._value_type(expr.right)):
            c_type = self._value_type(expr.left)
            if (repeated := self._repeated_list(expr)) is not None:
                return self._repeat_list(*repeated)
            if not (isinstance(expr.op, ast.Add) and c_type.startswith("vec_")):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)} is not supported: only list + list, dict | dict and | & - ^ of sets, "
                    "of one type, are"
                )
            result = self._generate_temp_var_name("concat")
            # Element by element: vec_cstr_clone copies each cstr's handle, not its buffer.
            extend = f"{self._list_extend(result, c_type, expr.left)}; {self._list_extend(result, c_type, expr.right)}"
            return _box_temp(c_type, f"({{ {c_type} {result} = {{0}}; {extend}; {result}; }})")
        elif isinstance(expr.op, ast.Add) and (self._is_string_type(expr.left) or self._is_string_type(expr.right)):
            # String concatenation using multigen_str_concat
            self.includes_needed.add('#include "multigen_string_ops.h"')
            return f"multigen_str_concat({left}, {right})"
        elif type(expr.op) in _CHECKED_INT_OPS and self._is_int_operation(expr.left, expr.right):
            # A result outside 64 bits stops the program instead of wrapping.
            return f"{_CHECKED_INT_OPS[type(expr.op)]}({left}, {right})"
        else:
            # Use standard operator mapping from converter_utils for common operators
            op = get_standard_binary_operator(expr.op)
            if op is None:
                raise UnsupportedFeatureError(f"Unsupported binary operator: {type(expr.op)}")
            return f"({left} {op} {right})"

    def _repeated_list(self, expr: ast.expr) -> tuple[ast.expr, ast.expr] | None:
        """Return the list and the count of `list * int` or `int * list`, else None."""
        if not isinstance(expr, ast.BinOp) or not isinstance(expr.op, ast.Mult):
            return None
        pairs = permutations((expr.left, expr.right))
        return next(((s, n) for s, n in pairs if self._is_list_type(s) and self._is_int_expr(n)), None)

    def _repeat_list(self, items: ast.expr, count: ast.expr) -> str:
        """Append the elements `count` times. A list of names and constants is not built first."""
        c_type = self._value_type(items)
        steps: list[str] = []
        elements = items.elts if isinstance(items, ast.List) else []
        if not isinstance(items, (ast.List, ast.Name, ast.Attribute)) or any(
            not isinstance(e, (ast.Constant, ast.Name, ast.Attribute, ast.UnaryOp)) for e in elements
        ):
            items = self._hold(items, steps)
        made, times = self._generate_temp_var_name("repeated"), self._generate_temp_var_name("times")
        return _box_temp(
            c_type,
            f"({{ {' '.join(steps)} {c_type} {made} = {{0}}; long long {times} = {self._convert_expression(count)}; "
            f"while ({times}-- > 0) {{ {self._list_extend(made, c_type, items)}; }} {made}; }})",
        )

    def _is_repeat(self, expr: ast.expr) -> bool:
        """Report whether an expression is `str * int` or `int * str`."""
        if not isinstance(expr, ast.BinOp) or not isinstance(expr.op, ast.Mult):
            return False
        return any(self._is_string_type(s) and self._is_int_expr(n) for s, n in permutations((expr.left, expr.right)))

    def _is_int_operation(self, left: ast.expr, right: ast.expr) -> bool:
        """Report whether both operands are C ints (bool promotes to int)."""
        return self._is_int_expr(left) and self._is_int_expr(right)

    @typed_as_target
    def _is_int_expr(self, expr: ast.expr) -> bool:
        """Report whether an expression is an int; an expression of unknown type is not."""
        if isinstance(expr, (ast.IfExp, ast.BoolOp)) and not self._is_bool_expr(expr):
            return self._branch_type(expr, _branches(expr)) == "int"
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Pow) and _is_negative_int_literal(expr.right):
            return False
        if isinstance(expr, ast.BinOp):
            return not isinstance(expr.op, ast.Div) and self._is_int_operation(expr.left, expr.right)
        if isinstance(expr, ast.UnaryOp):
            return self._is_int_expr(expr.operand)
        if isinstance(expr, ast.Subscript):
            return self._subscript_c_type(expr) in ("int", "bool")
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) in ("int", "bool")
        if isinstance(expr, (ast.Constant, ast.Name, ast.Call)):
            return self._known_type(expr) in ("int", "bool")
        return False

    def _subscript_c_type(self, expr: ast.Subscript) -> str | None:
        """Return the C type of an element read by subscript, or None if the container is unknown."""
        if isinstance(expr.slice, ast.Slice):
            return None
        if self.is_row(row := self._known_type(expr.value) or ""):
            fields = list(self.defined_structs[row[:-1]]["attributes"].values())
            at = position(expr, len(fields))
            return None if at is None else fields[at]
        container = self._held_type(expr.value)
        if not container and self._known_type(expr.value) == "char*":
            container = "char*"
        if types := _entry_types(container):
            return types[1]
        if container == "char*":
            return "char*"
        if container and container.startswith("vec_"):
            element = container[4:]
            return _ELEMENT_OF_CONTAINER.get(container) or (element if element.startswith("vec_") else None)
        return None

    def _is_float_operation(self, left: ast.expr, right: ast.expr) -> bool:
        """Report whether a numeric operation is done in double: one double operand suffices."""
        return self._is_float_expr(left) or self._is_float_expr(right)

    @typed_as_target
    def _is_float_expr(self, expr: ast.expr) -> bool:
        """Report whether an expression is a double."""
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Pow) and _is_negative_int_literal(expr.right):
            return True  # int ** -k is a float in Python.
        if isinstance(expr, (ast.IfExp, ast.BoolOp)):
            return not self._is_bool_expr(expr) and self._branch_type(expr, _branches(expr)) == "double"
        if isinstance(expr, ast.BinOp):
            return isinstance(expr.op, ast.Div) or self._is_float_operation(expr.left, expr.right)
        if isinstance(expr, ast.UnaryOp):
            return self._is_float_expr(expr.operand)
        if isinstance(expr, (ast.Attribute, ast.Constant, ast.Name, ast.Call, ast.Subscript)):
            return self._known_type(expr) in ("double", "float")
        return False

    @typed_as_target
    def _is_bool_expr(self, expr: ast.expr) -> bool:
        """Report whether an expression is a bool."""
        if isinstance(expr, ast.Compare) or (isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.Not)):
            return True
        if isinstance(expr, ast.BoolOp):
            return all(self._is_bool_expr(v) for v in expr.values)
        if isinstance(expr, ast.IfExp):
            return self._is_bool_expr(expr.body) and self._is_bool_expr(expr.orelse)
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, _BITWISE_OPS):
            # bool & bool is a bool in Python; a mix with an int is an int.
            return self._is_bool_expr(expr.left) and self._is_bool_expr(expr.right)
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) == "bool"
        if isinstance(expr, ast.Subscript):
            return self._subscript_c_type(expr) == "bool"
        if isinstance(expr, (ast.Constant, ast.Name, ast.Call)):
            return self._known_type(expr) == "bool"
        return False

    def _hold_shared_classes(self) -> None:
        """Make the type engine's inferences hold a shared class by pointer, as the converter declares it."""
        for result in self.inferred_types.values():
            if result.c_type in self._shared_classes:
                result.c_type = f"{result.c_type}*"

    def _local_type(self, name: str) -> str | None:
        """Return a local's declared C type, else the type engine's."""
        if name in self.variable_context:
            return self.variable_context[name]
        return self.inferred_types[name].c_type if name in self.inferred_types else None

    def _math_name(self, expr: ast.expr) -> str | None:
        """Return the math name `math.X`, or a name from `from math import`, refers to, else None."""
        if isinstance(expr, ast.Attribute) and isinstance(expr.value, ast.Name):
            module = expr.value.id
            if module not in self._math_modules or self._local_type(module) is not None:
                return None
            if expr.attr not in _MATH_NAMES:
                raise UnsupportedFeatureError(f"math.{expr.attr} is not supported")
            return expr.attr
        if isinstance(expr, ast.Name) and expr.id in self._math_names:
            local = self._local_type(expr.id) is not None or expr.id in self.function_return_types
            return None if local else self._math_names[expr.id]
        return None

    def _math_constant(self, name: str) -> str:
        """Return the C value of a math constant."""
        if name not in _MATH_CONSTANTS:
            raise UnsupportedFeatureError(f"math.{name} is only supported as a call")
        return _MATH_CONSTANTS[name]

    def _math_call_type(self, name: str) -> str:
        """Return the C type of a math call."""
        if name in _MATH_PREDICATES:
            return "bool"
        if name in _MATH_INT_FUNCTIONS or name in _MATH_ROUNDING:
            return "int"
        return "double"

    def _convert_math_call(self, name: str, expr: ast.Call) -> str:
        """Lower a math call to its runtime helper, refusing argument shapes it does not take."""
        if expr.keywords:
            raise UnsupportedFeatureError(f"math.{name}() with keyword arguments is not supported")
        types = [self._infer_expression_type(arg) for arg in expr.args]
        args = [self._convert_expression(arg) for arg in expr.args]
        numeric = ("int", "bool") if name in _MATH_INT_FUNCTIONS else ("int", "bool", "double")
        if name in _MATH_INT_FUNCTIONS:
            wanted = _MATH_INT_FUNCTIONS[name]
        elif name == "log":
            wanted = len(args) if len(args) in (1, 2) else 1
        elif name in _MATH_FLOAT_FUNCTIONS:
            wanted = _MATH_FLOAT_FUNCTIONS[name]
        elif name in _MATH_ROUNDING or name in _MATH_PREDICATES:
            wanted = 1
        else:
            raise UnsupportedFeatureError(f"math.{name} is a constant, not a function")
        if len(args) != wanted:
            raise UnsupportedFeatureError(f"math.{name}() with {len(args)} arguments is not supported")
        for arg_type in types:
            if arg_type not in numeric:
                raise UnsupportedFeatureError(f"math.{name}() of a {_python_type(arg_type)} is not supported")
        if name in _MATH_ROUNDING and types[0] != "double":
            return f"({args[0]})"  # Python returns an int argument unchanged.
        if name in _MATH_PREDICATES:
            return f"({name}((double)({args[0]})) != 0)"
        helper = "multigen_math_log_base" if name == "log" and len(args) == 2 else f"multigen_math_{name}"
        return f"{helper}({', '.join(args)})"

    def _member(self, value: ast.expr, obj: str, attr: str) -> str:
        """Access a field with -> when the local holds a pointer to a struct (such as self), else with ."""
        # _struct_of admits an element or a call result only when it holds a pointer.
        pointer = self._struct_of(value) is not None and (
            isinstance(value, (ast.Subscript, ast.Call)) or (self._known_type(value) or "").endswith("*")
        )
        if pointer:
            obj = self._some(value, obj, attr)
        if obj.startswith("*"):
            obj = f"({obj})"  # `*vec_at(...)->x` would dereference the field, not the element.
        if (self._hierarchy.base or self._getters) and (name := self._struct_of(value)) is not None:
            if attr not in self.defined_structs[name]["attributes"]:
                raise UnsupportedFeatureError(self._no_attribute(name, attr))
            attr = self._field_path(name, attr)
        return f"{obj}->{attr}" if pointer else f"{obj}.{attr}"

    def _no_attribute(self, name: str, attr: str) -> str:
        """Return why an instance held as `name` has no such field or method to use."""
        for c in self._hierarchy.subclasses(name):
            if attr in self.defined_structs[c]["attributes"] or attr in self._hierarchy.methods(c):
                return f"'{name}' has no '{attr}', but '{c}' does: test isinstance(x, {c}) first, with x a variable"
        kind = "used as a value" if self._hierarchy.owner(name, attr) else "not one of its fields or methods"
        return f"'{attr}' of '{name}' is {kind}, which is not supported"

    @typed_as_target
    def _struct_of(self, expr: ast.expr) -> str | None:
        """Return the class of a local or field holding a struct or a pointer to one (such as self), else None."""
        if isinstance(expr, ast.Attribute):
            c_type = self._attribute_type(expr) or ""
        elif isinstance(expr, ast.Name):
            c_type = self.variable_context.get(expr.id, "")
        elif isinstance(expr, ast.Subscript) and not isinstance(expr.slice, ast.Slice):
            # An element of a list or dict of instances is a pointer to the shared object.
            c_type = self._subscript_c_type(expr) or ""
            if not c_type.endswith("*"):
                return None
        elif isinstance(expr, ast.Call):
            # A call returning a shared instance yields its pointer.
            c_type = self._known_type(expr) or ""
            if not c_type.endswith("*"):
                return None
        elif isinstance(expr, (ast.IfExp, ast.BoolOp)):
            c_type = self._known_type(expr) or ""
            if not c_type.endswith("*"):
                return None
        else:
            return None
        c_type = c_type.rstrip("*")
        return c_type if c_type in self.defined_structs else None

    @typed_as_target
    def _held_type(self, expr: ast.expr) -> str:
        """Return the C type a local, a field or a nested element holds, or of the container expr makes, else ''."""
        if isinstance(expr, ast.Name):
            return self._local_type(expr.id) or ""
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) or ""
        if isinstance(expr, ast.Subscript):
            if not isinstance(expr.slice, ast.Slice):
                return self._subscript_c_type(expr) or ""
        elif self._view_type(expr):
            return ""  # d.keys() and d.values() have no list methods, and no elements to index.
        made = self._known_type(expr) or ""
        return made if _is_container_type(made) else ""

    def _makes_container(self, expr: ast.expr) -> bool:
        """Report whether expr is a list, dict or set that no name, field or element holds."""
        return not isinstance(expr, (ast.Name, ast.Attribute)) and (
            (not isinstance(expr, ast.Subscript) or isinstance(expr.slice, ast.Slice))
            and _is_container_type(self._held_type(expr))
        )

    def _attribute_type(self, expr: ast.Attribute) -> str | None:
        """Return the C type of `obj.field` for a local of known struct type, else None."""
        class_name = self._struct_of(expr.value)
        if class_name and self._is_getter(class_name, expr.attr):
            return self.function_return_types.get(f"{class_name}_{expr.attr}")
        return self.defined_structs[class_name]["attributes"].get(expr.attr) if class_name else None

    def _is_getter(self, name: str, attribute: str) -> bool:
        """Report whether reading an attribute of an instance calls a method."""
        return bool(self._getters) and any(attribute in self._getters.get(c, ()) for c in self._hierarchy.line(name))

    def _float_floor_op_call(self, op: ast.operator, left: str, right: str) -> str:
        """Return the runtime call implementing Python float // or %."""
        func = "multigen_floordiv_float" if isinstance(op, ast.FloorDiv) else "multigen_mod_float"
        return f"{func}({left}, {right})"

    def _int_floor_op_call(self, op: ast.operator, left: str, right: str) -> str:
        """Return the runtime call implementing Python int // or %."""
        func = "multigen_floordiv_int" if isinstance(op, ast.FloorDiv) else "multigen_mod_int"
        return f"{func}({left}, {right})"

    def _convert_unary_op(self, expr: ast.UnaryOp) -> str:
        """Convert unary operations."""
        literal = expr.operand.value if isinstance(expr.operand, ast.Constant) else None
        if isinstance(expr.op, ast.USub) and type(literal) is int:
            # -9223372036854775808 is in range, but its operand is not a C literal.
            return "(-9223372036854775807LL - 1)" if literal == 2**63 else f"(-{literal})"
        if isinstance(expr.op, ast.Not):
            return f"(!{self._truth(expr.operand)})"
        held = _canonical_type(self._value_type(expr.operand))
        allowed = {"int", "bool"} if isinstance(expr.op, ast.Invert) else {"int", "bool", "double"}
        if held in _SCALAR_TYPES and held not in allowed:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported for an operand {_python_type(held)}")
        operand = self._convert_expression(expr.operand)
        if isinstance(expr.op, ast.USub) and self._is_int_expr(expr.operand):
            return f"multigen_neg_int({operand})"

        # Use standard operator mapping from converter_utils
        op = get_standard_unary_operator(expr.op)
        if op is None:
            raise UnsupportedFeatureError(f"Unsupported unary operator: {type(expr.op)}")
        return f"({op}{operand})"

    def _coerce(self, expr: ast.expr, c_expr: str, c_type: str) -> str:
        """Return the C of a value for a slot of type `c_type`, or refuse a value of another type."""
        self._refuse_mistyped(expr, c_type)
        return c_expr

    def _refuse_mistyped(self, expr: ast.expr, c_type: str) -> None:
        """Refuse a value stored in a slot of another type: CPython keeps the value's type, so it prints differently."""
        slot = _canonical_type(c_type)
        if slot == self.type_mapping[FILE_TYPE]:
            if not (isinstance(expr, ast.Name) and expr.id in self._open_files):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is not an open file where one is declared"
                )
            return
        if isinstance(expr, ast.Name) and expr.id in self._open_files:
            raise UnsupportedFeatureError(f"'{expr.id}' is a file where another type is declared")
        if isinstance(expr, ast.Constant) and expr.value is None:
            if slot.rstrip("*") not in self._nullable:
                declared = _article(slot) if slot in _SCALAR_TYPES or _is_container_type(slot) else slot.rstrip("*")
                raise UnsupportedFeatureError(
                    f"None where {declared or 'no type'} is declared; only a class instance annotated `C | None` may be None"
                )
            return
        if self._is_instance(slot):
            held = self._known_type(expr)
            if held is not None and held != slot:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is not {_article_of(slot.rstrip('*'))} where one is declared"
                )
            return
        if slot in _SCALAR_TYPES:
            held = _canonical_type(self._value_type(expr))
            if _is_container_type(held):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is {_article(held)} where {_article(slot)} is declared"
                )
            if self._is_instance(held) and held[:-1] in self._hierarchy.classes:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is a '{held[:-1]}' where {_article(slot)} is needed"
                )
            if held in _SCALAR_TYPES and held != slot:
                advice = self._bare_hint(slot) or f"convert it with {_python_type(slot).split('[')[0]}()"
                if hasattr(expr, SHOWS):
                    advice += f" ({getattr(expr, SHOWS)})"
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is {_article(held)} where {_article(slot)} is declared; {advice}"
                )
            return
        if _is_container_type(slot) and not slot.startswith(_literal_kind(expr)):
            kind = {"vec_": "list", "map_": "dict", "set_": "set"}[_literal_kind(expr)]
            raise UnsupportedFeatureError(
                f"{ast.unparse(getattr(expr, 'shown', expr))} is a {kind} where {_article(slot)} is declared"
            )
        key, element = _literal_slots(slot)
        if isinstance(expr, (ast.List, ast.Set)) and element:
            for item in expr.elts:
                self._refuse_mistyped(item, element)
        elif isinstance(expr, ast.Dict) and element:
            for k, v in zip(expr.keys, expr.values):
                if k is not None and key:
                    self._refuse_mistyped(k, key)
                self._refuse_mistyped(v, element if k is not None else slot)
        elif _is_container_type(slot) and not isinstance(expr, (ast.List, ast.Set, ast.Dict)) and not _empty_call(expr):
            held = _canonical_type(self._value_type(expr))
            if (_is_container_type(held) or held in _SCALAR_TYPES) and held != slot:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(getattr(expr, 'shown', expr))} is {_article(held)} where {_article(slot)} is declared"
                    + (f"; {hint}" if (hint := self._bare_hint(slot)) else "")
                )

    def _bare_hint(self, slot: str) -> str:
        """Explain an int slot that a bare list, dict or set annotation in the current function may have declared."""
        if slot not in ("int", "vec_int", "set_int", "map_str_int") or self.current_function_ast is None:
            return ""
        for node in ast.walk(self.current_function_ast):
            annotation = node.annotation if isinstance(node, (ast.arg, ast.AnnAssign)) else None
            if isinstance(node, ast.FunctionDef):
                annotation = node.returns
            if isinstance(annotation, ast.Name) and annotation.id in ("list", "dict", "set"):
                return f"a bare '{annotation.id}' annotation holds int here, so name the element type"
        return ""

    def _list_contains(self, c_type: str, container: str, needle: str) -> str:
        """Return a linear search of a list lvalue, with the list and the needle evaluated once."""
        element = _ELEMENT_OF_CONTAINER.get(c_type, c_type[4:])
        found, held, xs = (self._generate_temp_var_name(name) for name in ("found", "needle", "list"))
        if c_type in _CSTR_CONTAINERS:
            match, decl = f"strcmp(cstr_str(&{xs}->data[__mgen_k]), {held}) == 0", f"const char* {held}"
        elif element in ("int", "double", "bool"):
            match, decl = f"{xs}->data[__mgen_k] == {held}", f"__auto_type {held}"
        else:
            match = self._element_equals(c_type, f"{xs}->data[__mgen_k]", held)
            decl, needle = f"__auto_type {held}", _stored(needle, element)
        return (
            f"({{ {decl} = {needle}; const {c_type}* {xs} = &{container}; bool {found} = false; "
            f"for (size_t __mgen_k = 0; __mgen_k < {c_type}_size({xs}); __mgen_k++) "
            f"if ({match}) {{ {found} = true; break; }} {found}; }})"
        )

    def _compare_structs(self, expr: ast.Compare, struct: str) -> str:
        """Compare two dataclass values field by field, as their generated __eq__ does."""
        name = struct.rstrip("*")
        info = self.defined_structs.get(name, {})
        op = expr.ops[0]
        other = self._value_type(expr.comparators[0])
        identity = isinstance(op, (ast.Is, ast.IsNot))
        if isinstance(op, (ast.Eq, ast.NotEq)) and (equal := self._own_equality(expr, name)) is not None:
            return equal
        by_fields = self._generated(name, "__eq__")
        related = self._hierarchy.common({name, other.rstrip("*")} & self._hierarchy.classes.keys())
        if related and other != struct and {name, other.rstrip("*")} <= self._hierarchy.classes.keys():
            if identity or not any(self._generated(c, "__eq__") for c in (name, other.rstrip("*"))):
                left, right = self._convert_expression(expr.left), self._convert_expression(expr.comparators[0])
                sign = "==" if isinstance(op, (ast.Eq, ast.Is)) else "!="
                if isinstance(op, (ast.Eq, ast.NotEq, ast.Is, ast.IsNot)):
                    return f"((void*)({left}) {sign} (void*)({right}))"
        if by_fields and not identity and self._hierarchy.subclasses(name):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)}: == of a dataclass that has subclasses")
        if not isinstance(op, (ast.Eq, ast.NotEq, ast.Is, ast.IsNot)) or other != struct:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
        left, right = self._convert_expression(expr.left), self._convert_expression(expr.comparators[0])
        if identity or not by_fields:
            # Python compares plain instances, and `is` compares any, by identity: the shared pointer.
            if not struct.endswith("*"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares '{name}' values by identity")
            return f"(({left}) {'==' if isinstance(op, (ast.Eq, ast.Is)) else '!='} ({right}))"
        a, b = self._generate_temp_var_name("lhs"), self._generate_temp_var_name("rhs")
        dot = "->" if struct.endswith("*") else "."
        tests = []
        compared = {f: t for f, t in info["instance_vars"].items() if self._field_holds(name, f, "compare")}
        if by_fields and any(t not in _SCALAR_TYPES and not is_enum_class(t) for t in compared.values()):
            equals = f"{self._field_comparison(name, 'eq')}({left}, {right})"
            return equals if isinstance(op, ast.Eq) else f"(!{equals})"
        for field, c_type in compared.items():
            field = self._field_path(name, field)
            if c_type in ("char*", "const char*"):
                tests.append(f"strcmp({a}{dot}{field}, {b}{dot}{field}) == 0")
            elif c_type in ("int", "bool", "double") or is_enum_class(c_type):
                tests.append(f"{a}{dot}{field} == {b}{dot}{field}")
            else:
                raise UnsupportedFeatureError(f"Comparing '{name}' values with a {c_type} field is not supported")
        equal = " && ".join(tests) or "1"
        if name in self._nullable:
            equal = f"{a} && {b} ? {equal} : {a} == {b}"
        result = f"({equal})" if isinstance(op, ast.Eq) else f"!({equal})"
        return f"({{ {struct} {a} = {left}; {struct} {b} = {right}; {result}; }})"

    def _special(self, name: str, method: str, exact: bool = False) -> bool:
        """Report whether a class has a special method that Python calls implicitly; refuse one C would miss.

        With `exact`, the instance is of the class itself, so its subclasses do not matter.
        """
        if name not in self._hierarchy.classes:
            return False
        if self._hierarchy.owner(name, method) is None:
            for c in [] if exact else self._hierarchy.subclasses(name):
                if method in self._hierarchy.methods(c):
                    raise UnsupportedFeatureError(f"'{c}' defines {method}(), but its base '{name}' does not")
            return False
        probe = ast.Call(ast.Attribute(ast.Name("self", ast.Load()), method, ast.Load()), [], [])
        if self._effects.of_call(probe, lambda _: False):
            raise UnsupportedFeatureError(f"{method}() of '{name}' has effects, and is called implicitly")
        return True

    def _generated(self, name: str, method: str) -> bool:
        """Report whether an instance uses the `__eq__` or `__repr__` that @dataclass makes from its fields."""
        for c in self._hierarchy.line(name) if name in self._hierarchy.classes else ():
            if method in self._hierarchy.methods(c):
                return False
            if dataclass_option(self._hierarchy.classes[c], method.strip("_")):
                return True
        return False

    def _field_holds(self, name: str, field: str, option: str) -> bool:
        """Report whether a dataclass field is not left out of `==` and order, or of repr()."""
        return all(
            field_option(s.value, option)
            for c in (self._hierarchy.line(name) if name in self._hierarchy.classes else ())
            for s in self._hierarchy.classes[c].body
            if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name) and s.target.id == field
        )

    def _field_comparison(self, name: str, kind: str) -> str:
        """Return the function that compares two dataclass instances field by field; `kind` is eq, lt, le, gt or ge."""
        function = f"mgen_{kind}_{name}"
        if function in self.function_return_types:
            return function
        sign = {"eq": "==", "lt": "<", "le": "<=", "gt": ">", "ge": ">="}[kind]
        fields = [f for f in self.defined_structs[name]["instance_vars"] if self._field_holds(name, f, "compare")]
        lines = [f"def {function}(x: {name}, y: {name}) -> bool:"]
        if name in self._nullable and kind == "eq":
            lines += ["    if x is None or y is None:", "        return x is None and y is None"]
        elif name in self._nullable:
            shown = [f"{side} is None" for side in "xy"]
            text = f"'{sign}' not supported between instances of "
            for test, left, right in (
                (" and ".join(shown), "NoneType", "NoneType"),
                (shown[0], "NoneType", name),
                (shown[1], name, "NoneType"),
            ):
                message = f"{text}'{left}' and '{right}'".replace("__mgen_kw_", "")
                lines += [f"    if {test}:", f"        raise TypeError({message!r})"]
        if kind == "eq":
            lines.append(f"    return {' and '.join(f'x.{f} == y.{f}' for f in fields) or 'True'}")
        else:
            for f in fields[:-1]:
                lines += [f"    if x.{f} != y.{f}:", f"        return x.{f} {sign} y.{f}"]
            lines.append(f"    return x.{fields[-1]} {sign} y.{fields[-1]}" if fields else f"    return {'e' in kind}")
        made = ast.parse("\n".join(lines)).body[0]
        assert isinstance(made, ast.FunctionDef)
        near = self._hierarchy.classes[name]
        for node in ast.walk(made):
            if hasattr(node, "lineno"):
                ast.copy_location(node, near)
            if isinstance(node, ast.Attribute):
                setattr(node, "known", True)  # noqa: B010
        self._record_signatures(ast.Module([made], []))
        self._declare_late(made)
        self._late.append(made)
        return function

    def _instances_equal(self, name: str, left: str, right: str) -> str:
        """Return C that compares two instances as `in` and list == do: the same object, or equal by its class."""
        if self._special(name, "__ne__"):
            raise UnsupportedFeatureError(f"'{name}' defines __ne__(), which is not supported")
        family = [name, *self._hierarchy.subclasses(name)]
        if any(self._generated(c, "__eq__") for c in family):
            if len(family) > 1:
                raise UnsupportedFeatureError(f"== of the dataclass '{name}', which has subclasses")
            equal = f"{self._field_comparison(name, 'eq')}({left}, {right})"
        elif self._special(name, "__eq__"):
            root = self._hierarchy.line(name)[-1]
            if sum("__eq__" in self._hierarchy.methods(c) for c in (root, *self._hierarchy.subclasses(root))) > 1:
                raise UnsupportedFeatureError(f"more than one class of the hierarchy of '{name}' defines __eq__()")
            target, holder = self._method_target(name, "__eq__", False)
            wanted = self._param_types[f"{name}___eq__"][0]
            if not self._is_instance(wanted) or wanted[:-1] not in self._hierarchy.line(name):
                raise UnsupportedFeatureError(f"__eq__() of '{name}' does not take an instance of it")
            equal = f"{target}(({holder}*){left}, ({wanted}){right})"
        else:
            return f"{left} == {right}"
        return f"({left} == {right} || ({left} && {right} && {equal}))"

    def _is_ordered_type(self, c_type: str) -> bool:
        """Report whether a value is an instance of a class that defines an order."""
        if not self._is_instance(c_type) or c_type[:-1] not in self._hierarchy.classes:
            return False
        operators = self._class_operators
        return operators.order(c_type[:-1]) is not None or operators.is_ordered(c_type[:-1])

    def _comes_first(self, name: str, left: str, right: str, greater: bool = False) -> str:
        """Return C for `left < right` of two instances, or for `left > right`, as sort(), min() and max() ask it."""
        found = self._class_operators.order(name, greater)
        if found is None:
            return f"{self._field_comparison(name, 'gt' if greater else 'lt')}({left}, {right})"
        method, swapped = found
        self._special(name, method)  # It may not have effects.
        if self._class_operators.has_several(name, method):
            raise UnsupportedFeatureError(f"The order of '{name}': a subclass redefines it")
        wanted = self._param_types[f"{name}_{method}"]
        if len(wanted) != 1 or wanted[0][:-1] not in self._hierarchy.line(name):
            raise UnsupportedFeatureError(f"{method}() of '{name}' does not take an instance of it")
        if swapped:
            left, right = right, left
        target, holder = self._method_target(name, method, False)
        call = f"{target}(({holder}*){left}, ({wanted[0]}){right})"
        if name not in self._nullable:
            return call
        sign = ">" if greater else "<"
        text = f"'{sign}' not supported between instances of '{name}' and 'NoneType'"
        return f'({left} && {right} ? {call} : (mgen_throw(MGEN_ERROR_TYPE, "{text}"), false))'

    def _own_equality(self, expr: ast.Compare, name: str) -> str | None:
        """Convert == or != of instances whose class defines __eq__, or None."""
        if self._special(name, "__ne__"):
            raise UnsupportedFeatureError(f"'{name}' defines __ne__(), which is not supported")
        if self._generated(name, "__eq__") or not self._special(name, "__eq__"):
            return None
        root = self._hierarchy.line(name)[-1]
        if any(self._generated(c, "__eq__") for c in self._hierarchy.subclasses(name)):
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)}: a dataclass that inherits from '{name}' has its own =="
            )
        if sum("__eq__" in self._hierarchy.methods(c) for c in (root, *self._hierarchy.subclasses(root))) > 1:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)}: more than one class of its hierarchy defines __eq__()")
        given = expr.comparators[0]
        wanted = self._param_types[f"{name}___eq__"][0]
        if self._hierarchy.extends(self._value_type(given)[:-1], wanted[:-1]):
            given = cast(UP, wanted[:-1], given)
        call = ast.Call(ast.Attribute(expr.left, "__eq__", ast.Load()), [given], [])
        code = self._convert_expression(ast.fix_missing_locations(ast.copy_location(call, expr)))
        return code if isinstance(expr.ops[0], ast.Eq) else f"(!{code})"

    def _shown(self, expr: ast.expr, as_repr: bool = False) -> ast.expr:
        """Return the call of __str__ or __repr__ that gives the text of an instance, or any other value as it is."""
        if not self._hierarchy.classes:
            return expr
        held = self._known_type(expr) or ""
        if not self._is_instance(held) or held[:-1] not in self._hierarchy.classes:
            return expr
        method = self._text_method(held[:-1], as_repr)
        if method == "":
            return expr
        if method == SHOWN:
            made = ast.Call(ast.Name(self._shown_function(held[:-1]), ast.Load()), [expr], [])
            return ast.fix_missing_locations(ast.copy_location(made, expr))
        if self._may_be_none(expr):
            if as_repr:
                raise UnsupportedFeatureError(f"repr() of {ast.unparse(expr)}, which may be None, is not supported")
            self._texts[held[:-1]] = self._method_target(held[:-1], method, False)
            return cast(TEXT, held[:-1], expr)
        made = ast.Call(ast.Attribute(expr, method, ast.Load()), [], [])
        return ast.fix_missing_locations(ast.copy_location(made, expr))

    def _text_method(self, name: str, as_repr: bool) -> str:
        """Return the method that gives the text of an instance, SHOWN for that of a dataclass, or '' if none does."""
        for method in ("__repr__",) if as_repr else ("__str__", "__repr__"):
            if method == "__repr__" and self._generated(name, method):
                self._special(name, method, exact=self._hierarchy.owner(name, method) is not None)
                return SHOWN
            if self._special(name, method):
                if any(self._generated(c, "__repr__") for c in self._hierarchy.subclasses(name)):
                    raise UnsupportedFeatureError(f"A dataclass that inherits from '{name}' has its own __repr__()")
                return method
        return ""

    def _shown_function(self, name: str) -> str:
        """Return the C function that gives the repr() of a dataclass instance or None."""
        function = f"{SHOWN}_{name}"
        self.function_return_types[function] = "char*"
        if function in self._functions_of_class:
            return function
        self._functions_of_class[function] = ""
        self._param_types[function] = [f"{name}*"]
        fields = {
            f: t for f, t in self.defined_structs[name]["instance_vars"].items() if self._field_holds(name, f, "repr")
        }
        steps = []
        for at, (field, c_type) in enumerate(fields.items()):
            if c_type == "double" and field in self._whole_fields:
                raise UnsupportedFeatureError(
                    f"The field '{field}' of '{name}' may hold an int, which its repr() would show as a float: "
                    f"store float() of it"
                )
            read = f"x->{self._field_path(name, field)}"
            label = f"{', ' if at else ''}{field.removeprefix('__mgen_kw_')}="
            steps.append(f'multigen_sb_puts(&sb, "{label}");')
            shown = ast.Attribute(ast.Name(name.removeprefix("__mgen_kw_"), ast.Load()), field, ast.Load())
            steps.append(self._append_repr(shown, c_type, f"(*{read})" if _is_container_type(c_type) else read, "sb"))
        own = [
            f"if (((mgen_instance_t*)x)->destroy == mgen_destroy_{c}) return {self._shown_function(c)}(({c}*)x);"
            for c in self._hierarchy.subclasses(name)
        ]
        lines = ['if (!x) return (char*)"None";', *own, "multigen_sb_t sb = {0};"]
        if name in self._cyclic_classes:
            lines.append('if (!multigen_repr_enter(x)) return (char*)"...";')
        lines.append("size_t mark = mgen_temps.count;")
        lines += [
            f'multigen_sb_puts(&sb, "{name.removeprefix("__mgen_kw_")}(");',
            *steps,
            'multigen_sb_puts(&sb, ")");',
            "mgen_temps_release(mark);",
            *(["multigen_repr_leave();"] if name in self._cyclic_classes else []),
            "return multigen_sb_finish(&sb);",
        ]
        body = "\n".join(f"    {line}" for line in lines)
        self._functions_of_class[function] = f"static char* {function}({name}* x) {{\n{body}\n}}\n"
        self.includes_needed.add('#include "multigen_string_ops.h"')
        return function

    def _convert_class_helper(self, name: str, expr: ast.Call) -> str:
        """Convert a conversion between classes, isinstance() or the name of a value's class."""
        held = self._value_type(expr.args[0])
        if not self._is_instance(held):
            raise UnsupportedFeatureError(f"The class of {ast.unparse(expr.args[0])} is only known for an instance")
        code = self._convert_expression(expr.args[0])
        if not (to := cast_to(expr)):
            self._class_helpers.add(name)
            return f"(char*){name}({code})" if name == CLASS_NAME else f"{name}({code})"
        if self._known_type(expr) == held:
            return code
        if made := self._made_instance(code):
            return f"(({to}*)mgen_temp_own(({to}*){made}))"
        return f"(({to}*)({code}))"

    def _method_target(self, name: str, method: str, direct: bool) -> tuple[str, str]:
        """Return the C function a method call reaches, and the class of its self."""
        if name not in self._hierarchy.classes:
            return f"{name}_{method}", name
        owner = self._hierarchy.owner(name, method)
        if owner is None:
            raise UnsupportedFeatureError(self._no_attribute(name, method))
        abstract = self._hierarchy.is_abstract_method(owner, method)
        if not direct and (abstract or self._hierarchy.is_overridden(name, method)):
            self._dispatched.add((name, method))
            return f"{name}_{method}__any", name
        return f"{owner}_{method}", owner

    def _switch(
        self,
        name: str,
        method: str,
        owners: list[str],
        params: list[tuple[str, str]],
        c_type: str,
        keys: dict[str, int],
    ) -> tuple[str, list[str]]:
        """Return a function that runs a function value by its number: a comparison per lambda would be slow."""
        body = [f"switch (self->{KEY}) {{"]
        for owner in sorted((o for o in owners if o in keys), key=keys.__getitem__):
            call = f"{owner}_{method}({', '.join([f'({owner}*)self', *(n for _, n in params)])});"
            cast_code = f"({c_type})" if self._is_instance(c_type) else ""
            run = f"{call} return;" if c_type == "void" else f"return {cast_code}{call}"
            body.append(f"    case {keys[owner]}: {run}")
        arguments = ", ".join([f"{name}* self", *(f"{_slot_type(t)} {n}" for t, n in params)])
        return f"{_slot_type(c_type)} {name}_{method}__any({arguments})", [*body, "}", "abort();"]

    def _dispatch_definitions(self) -> tuple[list[str], list[str]]:
        """Return the prototypes and definitions of the functions that depend on an instance's own class."""
        prototypes, definitions = [], []

        def define(signature: str, body: list[str]) -> None:
            prototypes.append(f"static {signature};")
            definitions.append("\n".join([f"static {signature} {{", *(f"    {line}" for line in body), "}", ""]))

        def one_of(classes: list[str]) -> str:
            return " || ".join(f"__mgen_type == mgen_destroy_{c}" for c in classes)

        for code in self._functions_of_class.values():
            prototypes.append(code.split(" {", 1)[0] + ";")
            definitions.append(code)
        for name, method in sorted(self._dispatched):
            found = self._hierarchy.implementations(name, method)
            node = self._hierarchy.methods(self._hierarchy.owner(name, method) or name)[method]
            params = self._method_params(node)
            c_type = self.function_return_types[f"{name}_{method}"]
            keys = self._function_values.keys if self._function_values is not None else {}
            if len(found) > 2 and found.keys() & keys.keys():
                define(*self._switch(name, method, list(found), params, c_type, keys))
                continue
            body = ["void (*__mgen_type)(void*) = ((mgen_instance_t*)self)->destroy;"] if len(found) > 1 else []
            for at, (owner, classes) in enumerate(found.items()):
                call = f"{owner}_{method}({', '.join([f'({owner}*)self', *(n for _, n in params)])});"
                if c_type != "void":
                    cast_code = f"({c_type})" if self._is_instance(c_type) else ""
                    call = f"return {cast_code}{call}"
                elif at < len(found) - 1:
                    call = f"{{ {call} return; }}"
                body.append(call if at == len(found) - 1 else f"if ({one_of(classes)}) {call}")
            arguments = ", ".join([f"{name}* self", *(f"{_slot_type(t)} {n}" for t, n in params)])
            define(f"{_slot_type(c_type)} {name}_{method}__any({arguments})", body or ["(void)self;", "abort();"])
        for name, (target, owner) in sorted(self._texts.items()):
            text = f'self ? {target}(({owner}*)self) : multigen_str_concat("None", "")'
            define(f"char* {TEXT}{name}({name}* self)", [f"return {text};"])
        for helper in sorted(self._class_helpers):
            read = "void (*__mgen_type)(void*) = ((const mgen_instance_t*)object)->destroy;"
            if helper == CLASS_NAME:
                named = [c for c in self._hierarchy.classes if c in self._shared_classes]
                tests = [
                    f'if (__mgen_type == mgen_destroy_{c}) return "{c.removeprefix("__mgen_kw_").removeprefix(ENUM_PREFIX)}";'
                    for c in sorted(named)
                ]
                body = ['if (!object) return "NoneType";', read, *tests, 'return "";']
                define(f"const char* {CLASS_NAME}(const void* object)", body)
                continue
            classes = self._hierarchy.concrete(helper[len(IS) :])
            body = ["if (!object) return false;", read, f"return {one_of(classes)};"]
            define(f"bool {helper}(const void* object)", body if classes else ["(void)object;", "return false;"])
        return prototypes, definitions

    def _inherit(self, name: str) -> None:
        """Give a class the types of the methods it inherits, and check those it overrides."""
        base = self._hierarchy.base.get(name)
        above = {m for c in self._hierarchy.line(base) for m in self._hierarchy.methods(c)} if base else set()
        for method in sorted(above):
            theirs, own = f"{base}_{method}", f"{name}_{method}"
            node = self._hierarchy.methods(name).get(method)
            if node is None:
                self.function_return_types[own] = self.function_return_types[theirs]
                self._param_types[own] = self._param_types[theirs]
                continue
            if method == "__init__":
                continue
            returned, wanted = self.function_return_types[own], self.function_return_types[theirs]
            narrower = self._hierarchy.extends(returned[:-1], wanted[:-1]) and returned.endswith("*")

            def shown(signature: list[tuple[str, ast.expr | None]]) -> list[tuple[str, str]]:
                return [(n, ast.dump(default) if default else "") for n, default in signature]

            same = shown(self._signatures[f"{name}.{method}"]) == shown(self._signatures[f"{base}.{method}"])
            if not same or self._param_types[own] != self._param_types[theirs] or not (returned == wanted or narrower):
                with _located(node):
                    raise UnsupportedFeatureError(
                        f"{name}.{method}() must take the parameters of {base}.{method}() and return its type"
                    )
        for method in {m for c in self._hierarchy.line(name) for m in self._hierarchy.methods(c)}:
            if self._hierarchy.related(name):
                self.function_return_types[f"{name}_{method}__any"] = self.function_return_types[f"{name}_{method}"]
            if method in ("__str__", "__repr__"):
                self.function_return_types[f"{TEXT}{name}"] = "char*"

    def _lists_equal(self, expr: ast.Compare) -> str | None:
        """Convert == or != of two lists of one scalar type, or None if the operands are something else."""
        sides = [expr.left, expr.comparators[0]]
        empty = [_is_empty(side) for side in sides]
        if all(empty):
            return None
        types = {self._value_type(side) for side, is_empty in zip(sides, empty) if not is_empty}
        c_type = types.pop()
        element = _ELEMENT_OF_CONTAINER.get(c_type, "")
        keys = is_key_class(element) or (
            self._is_instance(element)
            and element[:-1] in self._hierarchy.classes
            and not self._is_generated_class(element)
        )
        if (
            types
            or c_type.startswith("set_")
            or not (keys or c_type in ("vec_int", "vec_double", "vec_cstr", "vec_bool"))
        ):
            return None
        self._used_containers.add(c_type)
        a, b, at, result = (self._generate_temp_var_name(name) for name in ("lhs", "rhs", "at", "equal"))
        binds = "".join(
            f"{c_type} {name} = {'{0}' if is_empty else self._convert_expression(side)}; "
            for name, side, is_empty in zip((a, b), sides, empty)
        )
        other = f"cstr_str(&{b}.data[{at}])" if c_type == "vec_cstr" else f"{b}.data[{at}]"
        equal = self._element_equals(c_type, f"{a}.data[{at}]", other)
        negate = "!" if isinstance(expr.ops[0], ast.NotEq) else ""
        return (
            f"({{ {binds}bool {result} = {c_type}_size(&{a}) == {c_type}_size(&{b}); "
            f"for (long long {at} = 0; {result} && {at} < (long long){c_type}_size(&{a}); {at}++) {result} = {equal}; "
            f"{negate}{result}; }})"
        )

    def _containers_equal(self, expr: ast.Compare) -> str | None:
        """Convert == or != of two dicts, or of two lists of containers; None if the operands are something else."""
        sides = [expr.left, expr.comparators[0]]
        empty = [_is_empty(side) for side in sides]
        types = {self._value_type(side) for side, is_empty in zip(sides, empty) if not is_empty}
        if len(types) != 1 or not (c_type := types.pop()).startswith(("vec_", "map_")):
            return None
        for side in sides:
            self._refuse_mistyped(side, c_type)
        binds = ""
        names = [self._generate_temp_var_name(name) for name in ("lhs", "rhs")]
        for name, side, is_empty in zip(names, sides, empty):
            code = f"&({c_type}){{0}}" if is_empty else _address(self._convert_expression(side))
            binds += f"{c_type}* {name} = {code}; "
        negate = "!" if isinstance(expr.ops[0], ast.NotEq) else ""
        return f"({{ {binds}{negate}{self._same_function(c_type)}({', '.join(names)}); }})"

    def _same_function(self, c_type: str) -> str:
        """Return the C function that compares two containers of a type as Python's == does."""
        function = f"mgen_same_{c_type}"
        if function in self._functions_of_class:
            return function
        self._functions_of_class[function] = ""
        self._used_containers.add(c_type)
        loop = f"for ({c_type}_iter it = {c_type}_begin(a); it.ref; {c_type}_next(&it))"
        if types := _entry_types(c_type):
            found = f"const {c_type}_value* found = {c_type}_get(b, it.ref->first);"
            equal = self._same_values(types[1], "it.ref->second", "found->second")
            steps = f"{loop} {{\n        {found}\n        if (!found || !({equal})) return false;\n    }}"
        elif c_type.startswith("set_"):
            held = "cstr_str(it.ref)" if c_type in _CSTR_CONTAINERS else "*it.ref"
            steps = f"{loop}\n        if (!{c_type}_contains(b, {held})) return false;"
        else:
            items = [f"cstr_str(&{s}->data[i])" if c_type in _CSTR_CONTAINERS else f"{s}->data[i]" for s in "ab"]
            equal = self._same_values(_ELEMENT_OF_CONTAINER[c_type], *items)
            size = f"(size_t){c_type}_size(a)"
            steps = f"for (size_t i = 0; i < {size}; i++)\n        if (!({equal})) return false;"
        self._functions_of_class[function] = (
            f"static bool {function}(const {c_type}* a, const {c_type}* b) {{\n    if (a == b) return true;\n"
            f"    if ({c_type}_size(a) != {c_type}_size(b)) return false;\n    {steps}\n    return true;\n}}\n"
        )
        return function

    def _same_values(self, c_type: str, left: str, right: str) -> str:
        """Return Python's == of two values of a type that a container holds."""
        if _is_container_type(c_type):
            return f"{self._same_function(c_type)}({left}, {right})"
        if c_type == "char*":
            return f"strcmp({left}, {right}) == 0"
        return f"{left} == {right}" if c_type in _SCALAR_TYPES else self._instance_values_equal(c_type, left, right)

    def _convert_compare(self, expr: ast.Compare) -> str:
        """Convert comparison operations."""
        if (compared := self._compared_sets(expr)) is not None:
            return compared
        if isinstance(expr.ops[0], (ast.Eq, ast.NotEq)) and (
            equal := self._lists_equal(expr) or self._containers_equal(expr)
        ):
            return equal
        kinds = {_canonical_type(self._value_type(e)) for e in (expr.left, expr.comparators[0])}
        if not isinstance(expr.ops[0], (ast.In, ast.NotIn)) and any(_is_container_type(k) for k in kinds):
            if isinstance(expr.ops[0], (ast.Is, ast.IsNot)) and len(kinds) == 1:
                ends = [_address(self._convert_expression(e)) for e in (expr.left, expr.comparators[0])]
                return f"({ends[0]} {'==' if isinstance(expr.ops[0], ast.Is) else '!='} {ends[1]})"
            # C compared the structs: invalid for == and meaningless for <.
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares containers, which is not supported")
        if not isinstance(expr.ops[0], (ast.In, ast.NotIn)) and "char*" in kinds and kinds - {"char*"} & _SCALAR_TYPES:
            # == is False and < raises TypeError in Python; C compared a pointer with a number.
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares a str with a number")
        sides = [expr.left, expr.comparators[0]]
        named = [side for side in sides if not (isinstance(side, ast.Constant) and side.value is None)]
        if len(named) < 2:
            held = self._value_type(named[0]) if named else ""
            if not self._is_instance(held) or isinstance(expr.ops[0], (ast.In, ast.NotIn)):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)} is not supported: only a class instance can be compared with None"
                )
            if not isinstance(expr.ops[0], (ast.Is, ast.Eq, ast.IsNot, ast.NotEq)):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} raises TypeError in Python")
            equals = "==" if isinstance(expr.ops[0], (ast.Is, ast.Eq)) else "!="
            return f"(({self._convert_expression(named[0])}) {equals} NULL)"
        struct = self._value_type(expr.left)
        other = self._value_type(expr.comparators[0])
        searched = isinstance(expr.ops[0], (ast.In, ast.NotIn)) and (
            is_key_class(struct) or (self._is_instance(struct) and other.startswith("vec_"))
        )
        looked_for = (_entry_types(other) or (_ELEMENT_OF_CONTAINER.get(other),))[0]
        if searched and looked_for != struct:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} looks for {struct} where there is none")
        if searched:
            pass
        elif struct.rstrip("*") in self.defined_structs or other.rstrip("*") in self.defined_structs:
            return self._compare_structs(expr, struct)

        # Handle 'in' and 'not in' operators for membership testing
        if isinstance(expr.ops[0], (ast.In, ast.NotIn)):
            left = self._convert_expression(expr.left)
            right_expr = expr.comparators[0]
            right = self._convert_expression(right_expr)
            is_not_in = isinstance(expr.ops[0], ast.NotIn)

            c_type = ""
            if isinstance(right_expr, (ast.Name, ast.Attribute)) or (
                isinstance(right_expr, ast.Subscript) and not isinstance(right_expr.slice, ast.Slice)
            ):
                c_type = self._held_type(right_expr)
            else:
                c_type = "char*" if self._is_string_type(right_expr) else self._known_type(right_expr) or ""

            result = None
            if c_type:
                self._refuse_needle(expr.left, c_type)
                if c_type in ["str", "char*", "const char*"] or "char*" in c_type:
                    if not self._is_string_type(expr.left):
                        raise UnsupportedFeatureError(f"{ast.unparse(expr)}: only a str can be in a str")
                    self.includes_needed.add("#include <string.h>")
                    result = f"(strstr({right}, {left}) != NULL)"
                elif c_type.startswith(("map_", "set_")):
                    result = f"{c_type}_contains({_address(right)}, {left})"
                elif c_type.startswith("vec_"):
                    result = self._list_contains(c_type, right, left)
            if result:
                return f"(!{result})" if is_not_in else result

            raise UnsupportedFeatureError("'in' operator not supported for this container type")

        left = self._convert_expression(expr.left)
        right = self._convert_expression(expr.comparators[0])

        # Check if we're comparing strings
        left_is_string = self._is_string_type(expr.left)
        right_is_string = self._is_string_type(expr.comparators[0])

        if left_is_string or right_is_string:
            # String comparison - use strcmp()
            self.includes_needed.add("#include <string.h>")

            tests = {ast.Eq: "==", ast.NotEq: "!=", ast.Lt: "<", ast.LtE: "<=", ast.Gt: ">", ast.GtE: ">="}
            test = tests.get(type(expr.ops[0]))
            if test is None:
                raise UnsupportedFeatureError(f"Unsupported string comparison: {type(expr.ops[0])}")
            if test in ("==", "!="):
                for value, text, node in ((left, right, expr.comparators[0]), (right, left, expr.left)):
                    if isinstance(node, ast.Constant) and isinstance(node.value, str) and len(node.value) < 16:
                        same = f"mgen_str_is({value}, {text}, {c_size(node.value)})"
                        return same if test == "==" else f"(!{same})"
            return f"({'strcmp' if test in ('==', '!=') else 'mgen_str_order'}({left}, {right}) {test} 0)"

        # Use standard operator mapping from converter_utils
        op = get_standard_comparison_operator(expr.ops[0])
        if op is None:
            raise UnsupportedFeatureError(f"Unsupported comparison: {type(expr.ops[0])}")
        return f"({left} {op} {right})"

    def _refuse_needle(self, needle: ast.expr, c_type: str) -> None:
        """Refuse `needle in c` where C would convert the needle to the type it looks for."""
        key, element = _literal_slots(_canonical_type(c_type))
        slot, held = key or element or "", self._value_type(needle)
        if held == slot and is_key_class(held):
            return
        numbers = ("bool", "int", "double")
        if held in numbers and slot in numbers:
            # A list is searched with ==, which converts neither side to a narrower type.
            if c_type.startswith("vec_") or numbers.index(held) <= numbers.index(slot):
                return
        self._refuse_mistyped(needle, slot)

    def _declare_named(self, expr: ast.NamedExpr) -> None:
        """Declare the name that `:=` binds at function scope, unless it is declared."""
        name = expr.target.id if isinstance(expr.target, ast.Name) else STATICS
        if name in self.variable_context or isinstance(expr.target, ast.Attribute):
            return
        c_type = self._value_type(expr.value)
        if not c_type or c_type in ("void", "NoneType"):
            raise UnsupportedFeatureError(f"the type of '{name}' is not known here: give it a value of its type first")
        _refuse_unsupported_map(c_type)
        self._declare_hoisted(name, c_type, "")

    def _declare_all_named(self, exprs: list[ast.expr]) -> None:
        for named in (n for expr in exprs for n in own_named(expr)):
            self._declare_named(named)

    def _convert_named(self, expr: ast.NamedExpr) -> str:
        """Convert `name := value` as the assignment, followed by a read of the name."""
        self._declare_named(expr)
        store = self._convert_assignment(ast.copy_location(ast.Assign([expr.target], expr.value), expr))
        read = copy.copy(expr.target)
        read.ctx = ast.Load()
        return self._after([store], self._convert_expression(read), read)

    def _convert_once(self, expr: Once) -> str:
        binds: list[str] = []
        read = self._hold(expr.bound, binds, expr.name)
        with self._naming_operands([expr.bound], [read]):
            code = " && ".join(f"({self._convert_expression(value)})" for value in expr.values)
        return f"({{ {' '.join(binds)} {code}; }})"

    def _convert_boolop(self, expr: ast.BoolOp) -> str:
        """Convert boolean operations (and/or).

        Args:
            expr: BoolOp node

        Returns:
            C boolean expression

        Example:
            x > 0 and y < 10  →  ((x > 0) && (y < 10))
            a or b  →  ((a) || (b))
        """
        # Determine operator
        if isinstance(expr.op, ast.And):
            op = "&&"
        elif isinstance(expr.op, ast.Or):
            op = "||"
        else:
            raise UnsupportedFeatureError(f"Unsupported boolean operator: {type(expr.op).__name__}")

        if self._is_bool_expr(expr):
            operands = [f"({self._convert_expression(val)})" for val in expr.values]
            return f"({(' ' + op + ' ').join(operands)})"
        # Python returns the deciding operand, not a bool, so each is held once and tested for truth.
        c_type = self._branch_type(expr, expr.values)
        contained = _is_container_type(c_type)
        if c_type not in ("int", "double", "char*") and not self._is_instance(c_type) and not contained:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} is only supported on int, float, bool, str, containers or class instances"
            )
        result = _stored(self._convert_expression(expr.values[-1]), c_type)
        for value in reversed(expr.values[:-1]):
            held = self._generate_temp_var_name("boolop")
            test = f"{c_type}_size({held})" if contained else self._truth_of(held, c_type, value)
            chosen = f"{held} : ({result})" if op == "||" else f"({result}) : {held}"
            result = f"({{ {_declare(c_type, held, self._convert_expression(value))}; {test} ? {chosen}; }})"
        return f"(*{result})" if contained else result

    def _extend(self, op: ast.operator, target: str, c_type: str, source: ast.expr) -> str:
        """Return `target op= source` for a list or set lvalue, which keeps its identity."""
        if c_type.startswith("set_"):
            return self._update_set(op, target, c_type, source)
        if c_type.startswith("map_"):
            return self._merge_dicts(target, c_type, [source])
        if isinstance(op, ast.Mult):
            if not self._is_int_expr(source):
                raise UnsupportedFeatureError(f"A list is repeated an int number of times, not {ast.unparse(source)}")
            times, held = self._generate_temp_var_name("times"), self._generate_temp_var_name("list")
            return (
                f"({{ long long {times} = {self._convert_expression(source)}; {c_type}* {held} = &{target}; "
                f"ptrdiff_t __mgen_n = {c_type}_size({held}); if ({times} < 1) {c_type}_clear({held}); "
                f"while (--{times} > 0) for (ptrdiff_t __mgen_k = 0; __mgen_k < __mgen_n; __mgen_k++) "
                f"{c_type}_push({held}, {self._element_copy(c_type, f'{held}->data[__mgen_k]')}); }})"
            )
        return self._list_extend(target, c_type, source)

    @staticmethod
    def _element_copy(c_type: str, element: str) -> str:
        return f"cstr_clone({element})" if c_type in _CSTR_CONTAINERS else element

    def _merged_dicts(self, expr: ast.BinOp) -> str | None:
        """Convert `a | b | c` of dicts as one new dict, or return None if they are something else."""
        operands: list[ast.expr] = []
        left: ast.expr = expr
        while isinstance(left, ast.BinOp) and isinstance(left.op, ast.BitOr):
            operands.insert(0, left.right)
            left = left.left
        operands.insert(0, left)
        c_type = next((self._value_type(o) for o in operands if not _is_empty(o)), "")
        if not c_type.startswith("map_"):
            return None
        result = self._generate_temp_var_name("merged")
        if hasattr(expr, IN_TURN):  # A later value may raise, so the new dict has an owner first.
            merge = self._merge_dicts(f"(*{result})", c_type, operands)
            made = _address(_typed("{0}", c_type))
            return f"(*({{ {c_type}* {result} = {made}; {merge}; {result}; }}))"
        merge = self._merge_dicts(result, c_type, operands, together=2)
        return _box_temp(c_type, f"({{ {c_type} {result} = {{0}}; {merge}; {result}; }})")

    def _merge_dicts(self, target: str, c_type: str, sources: list[ast.expr], together: int = 1) -> str:
        """Return C that stores the entries of each dict in the dict lvalue `target`, in order.

        The first `together` dicts are evaluated before any is stored, as the operands of `|` are.
        """
        done: list[str] = []
        steps: list[str] = []
        for at, source in enumerate(sources):
            if _is_empty(source):
                continue
            if (given := self._value_type(source)) != c_type:
                raise UnsupportedFeatureError(
                    f"`|` takes dicts of one type: {ast.unparse(source)} is a {_python_type(given) or 'value'} "
                    f"where a {_python_type(c_type)} is needed"
                )
            held = self._convert_expression(self._hold(source, done))
            header, key, value = self._map_iteration(c_type, held)
            stored = _stored(value, (_entry_types(c_type) or ("", ""))[1])
            steps.append(f"{header} {c_type}_insert_or_assign({_address(target)}, {key}, {stored});")
            if at + 1 >= together:
                done += steps
                steps = []
        return f"({{ {' '.join(done + steps)} }})"

    def _set_operands(self, nodes: list[ast.expr], binds: list[str]) -> tuple[str, list[ast.Name]] | None:
        """Bind two sets of one type in order; None if neither is a set, or their types differ."""
        if any(isinstance(node, (ast.List, ast.Dict)) for node in nodes):
            return None
        types = {_canonical_type(self._value_type(node)) for node in nodes if not _empty_call(node)}
        if len(types) != 1 or not (c_type := types.pop()).startswith("set_"):
            return None
        self._used_containers.add(c_type)
        held: list[ast.Name] = []
        for node in nodes:
            if _empty_call(node):
                name = self._generate_temp_var_name("val")
                binds.append(f"{_declare(c_type, name, _typed('{0}', c_type))};")
                self.variable_context[name] = c_type
                held.append(ast.Name(name, ast.Load()))
                continue
            bound = self._hold(node, binds)
            assert isinstance(bound, ast.Name)
            held.append(bound)
        return c_type, held

    def _each_of_set(
        self, source: ast.Name, step: Callable[[str], str], other: ast.Name | None = None, found: bool = True
    ) -> str:
        """Return a loop that runs `step` for each element of a held set, or for those that are (not) in `other`."""
        item = ast.Name(self._generate_temp_var_name("item"), ast.Load())
        tests: list[ast.expr] = [ast.Compare(item, [ast.In() if found else ast.NotIn()], [other])] if other else []
        generator = ast.comprehension(ast.Name(item.id, ast.Store()), source, tests, 0)
        with self._scoped_types(self._comprehension_types(generator)):
            return self._comprehension_loop(generator, [item], step(self._convert_expression(item)))

    def _filled_set(self, op: ast.operator, c_type: str, a: ast.Name, b: ast.Name, result: str) -> str:
        """Return loops that fill the empty set `result` with `a op b`."""

        def add(item: str) -> str:
            return f"{self._set_add(c_type, result, item)};"

        if isinstance(op, ast.BitOr):
            return f"{self._each_of_set(a, add)} {self._each_of_set(b, add)}"
        if isinstance(op, ast.BitAnd):
            # CPython runs over the smaller set, and keeps its elements: 0.0 or -0.0.
            return (
                f"if ({c_type}_size({b.id}) > {c_type}_size({a.id})) {{ {self._each_of_set(a, add, b)} }} "
                f"else {{ {self._each_of_set(b, add, a)} }}"
            )
        only = self._each_of_set(a, add, b, found=False)
        return only if isinstance(op, ast.Sub) else f"{only} {self._each_of_set(b, add, a, found=False)}"

    def _combined_sets(self, expr: ast.BinOp) -> str | None:
        """Convert a | b, a & b, a - b or a ^ b of two sets, or None if the operands are something else."""
        binds: list[str] = []
        if (operands := self._set_operands([expr.left, expr.right], binds)) is None:
            return None
        c_type, (a, b) = operands
        result = self._generate_temp_var_name("combined")
        fill = self._filled_set(expr.op, c_type, a, b, result)
        return _box_temp(c_type, f"({{ {' '.join(binds)} {c_type} {result} = {{0}}; {fill} {result}; }})")

    def _update_set(self, op: ast.operator, target: str, c_type: str, source: ast.expr) -> str:
        """Return C that changes a set lvalue in place. | and - cost only the size of the right side."""
        held = ast.Name(self._generate_temp_var_name("target"), ast.Load())
        binds = [f"{_declare(c_type, held.id, target)};"]
        self.variable_context[held.id] = c_type
        if (operands := self._set_operands([held, source], binds)) is None:
            raise UnsupportedFeatureError(
                f"Combining a {_python_type(c_type)} with {ast.unparse(source)} is not supported: use a set of its type"
            )
        a, b = operands[1]
        if isinstance(op, ast.BitOr):
            # Adding to the set being read could move its elements.
            add = self._each_of_set(b, lambda x: f"{self._set_add(c_type, f'(*{a.id})', x)};")
            change = f"if ({a.id} != {b.id}) {{ {add} }}"
        elif isinstance(op, ast.Sub):
            erase = self._each_of_set(b, lambda x: f"{c_type}_erase({a.id}, {x});")
            change = f"if ({a.id} == {b.id}) {c_type}_clear({a.id}); else {{ {erase} }}"
        else:
            result = self._generate_temp_var_name("combined")
            fill = self._filled_set(op, c_type, a, b, result)
            change = f"{c_type} {result} = {{0}}; {fill} {c_type}_drop({a.id}); *{a.id} = {result};"
        return f"({{ {' '.join(binds)} {change} }})"

    def _compared_sets(self, expr: ast.Compare) -> str | None:
        """Convert == != <= < >= > of two sets, or None if the operands are something else."""
        op = expr.ops[0]
        sizes = {ast.Eq: "==", ast.NotEq: "==", ast.LtE: "<=", ast.GtE: "<=", ast.Lt: "<", ast.Gt: "<"}.get(type(op))
        binds: list[str] = []
        if sizes is None or (operands := self._set_operands([expr.left, expr.comparators[0]], binds)) is None:
            return None
        c_type, (a, b) = operands
        if isinstance(op, (ast.Gt, ast.GtE)):
            a, b = b, a
        start = f"{c_type}_size({a.id}) {sizes} {c_type}_size({b.id})"
        test = self._no_element(a, b, found=False, start=start)
        return f"({{ {' '.join(binds)} {'!' if isinstance(op, ast.NotEq) else ''}{test}; }})"

    def _no_element(self, a: ast.Name, b: ast.Name, found: bool, start: str) -> str:
        """Return C for `start` and no element of the set a being (not) in b."""
        result = self._generate_temp_var_name("holds")
        loop = self._each_of_set(a, lambda _: f"{{ {result} = false; break; }}", b, found)
        return f"({{ bool {result} = {start}; if ({result}) {{ {loop} }} {result}; }})"

    def _list_extend(self, target: str, c_type: str, source: ast.expr) -> str:
        """Append a clone of every element of `source` to the list lvalue `target`.

        The source is copied first (vec_clone, then each cstr cloned on push), so `xs += xs` is safe.
        """
        if isinstance(source, ast.List) and not source.elts:
            return "(void)0"
        given = self._value_type(source)
        if not c_type.startswith("vec_") or given != c_type:
            raise UnsupportedFeatureError(f"Extending a {c_type} with {ast.unparse(source)} is not supported")
        code = self._coerce(source, self._convert_expression(source), c_type)
        held = self._generate_temp_var_name("extend")
        element = self._element_copy(c_type, f"{held}.data[__mgen_k]")
        return (
            f"({{ {c_type} {held} = {c_type}_clone({code}); "
            f"for (long long __mgen_k = 0; __mgen_k < (long long){c_type}_size(&{held}); __mgen_k++) "
            f"{c_type}_push(&{target}, {element}); {c_type}_drop(&{held}); }})"
        )

    @typed_as_target
    def _value_type(self, expr: ast.expr) -> str:
        """Return the converter's type label for an expression's value."""
        if isinstance(expr, ast.BinOp):
            repeated = self._repeated_list(expr)
            named = repeated[0] if repeated else expr.right if _is_empty(expr.left) else expr.left
            if _is_container_type(held := self._value_type(named)):
                return held
        if self._is_bool_expr(expr):
            return "bool"
        if self._is_float_expr(expr):
            return "double"
        if self._is_string_type(expr):
            return "char*"
        if isinstance(expr, ast.Name) and (local := self._local_type(expr.id)):
            return local
        if isinstance(expr, ast.List) and expr.elts:
            elements = {self._value_type(element) for element in expr.elts}
            if len(elements) == 1 and (element := elements.pop()) in _VEC_OF_ELEMENT:
                return self._comprehension_vec_type(element)
        if self._is_int_expr(expr):
            return "int"
        return self._infer_expression_type(expr)

    def _branch_type(self, expr: ast.expr, branches: list[ast.expr]) -> str:
        """Return the one type an `and`/`or` or conditional expression can yield; refuse a mix."""
        types = {self._value_type(branch) for branch in branches}
        if len(types) == 2 and "NoneType" in types and types & {f"{name}*" for name in self._nullable}:
            types.remove("NoneType")
        if len(types) != 1:
            # Which type the result has would depend on the values, as with min(1, 2.5).
            hint = "; assign it to a variable annotated `T | None`" if "NoneType" in types else ""
            raise UnsupportedFeatureError(
                f"{ast.unparse(getattr(expr, 'shown', expr))} may yield {' or '.join(sorted(types))}; "
                f"the operands must share one type{hint}"
            )
        return types.pop()

    def _truth(self, expr: ast.expr) -> str:
        """Return a C condition that is true when Python would treat `expr` as true."""
        if self._is_bool_expr(expr):
            return self._convert_expression(expr)
        if isinstance(expr, ast.BoolOp):
            op = " && " if isinstance(expr.op, ast.And) else " || "
            return f"({op.join(f'({self._truth(value)})' for value in expr.values)})"
        return self._truth_of(self._convert_expression(expr), self._value_type(expr), expr)

    def _truth_of(self, c_expr: str, c_type: str, expr: ast.expr) -> str:
        """Return Python's truth test of a converted value of type `c_type`."""
        if c_type in ("int", "bool"):
            return c_expr
        if c_type == "double":
            return f"(({c_expr}) != 0.0)"
        if c_type in ("char*", "const char*"):
            return f"(({c_expr})[0] != '\\0')"
        if _is_container_type(c_type):
            return f"({c_type}_size({_address(c_expr)}) != 0)"
        if self._is_instance(c_type):
            for method in ("__bool__", "__len__"):
                if not self._special(c_type[:-1], method):
                    continue
                target, holder = self._method_target(c_type[:-1], method, False)
                if self.function_return_types.get(f"{holder}_{method}") != ("bool" if method == "__bool__" else "int"):
                    raise UnsupportedFeatureError(f"{method}() of '{holder}' must be declared to return its type")
                held = self._generate_temp_var_name("tested")
                return f"({{ {c_type} {held} = {c_expr}; {held} && {target}(({holder}*){held}) != 0; }})"
            return f"(({c_expr}) != NULL)"
        raise UnsupportedFeatureError(f"The truth value of {ast.unparse(expr)} is not supported")

    def _convert_if_exp(self, expr: ast.IfExp) -> str:
        """Convert `a if test else b`; both branches must have one type."""
        c_type = self._branch_type(expr, [expr.body, expr.orelse])
        body, orelse = self._convert_expression(expr.body), self._convert_expression(expr.orelse)
        if _is_container_type(c_type):
            return f"(*({self._truth(expr.test)} ? {_stored(body, c_type)} : {_stored(orelse, c_type)}))"
        return f"({self._truth(expr.test)} ? ({body}) : ({orelse}))"

    def _convert_call(self, expr: ast.Call) -> str:
        """Convert function calls."""
        if isinstance(expr.func, ast.Name) and (math_name := self._math_name(expr.func)) is not None:
            return self._convert_math_call(math_name, expr)
        if isinstance(expr.func, ast.Name):
            func_name = expr.func.id
            # A mixed literal is checked before conversion, which would refuse it less specifically.
            for value, slot in zip(expr.args, self._param_types.get(func_name, [])):
                if isinstance(value, _LITERALS):
                    self._refuse_mistyped(value, slot)
            if func_name in ("any", "all") and func_name not in self.function_return_types:
                return self._convert_any_all(func_name, expr)
            if func_name in (UNPACK, REPR) or (func_name == "repr" and len(expr.args) == 1 and not expr.keywords):
                return self._convert_tuple_call(func_name, expr)
            if func_name == SPREAD:
                source, wanted, more, read, shown = expr.args
                size = self._convert_expression(ast.Call(ast.Name("len", ast.Load()), [source], []))
                flags = f"{ast.unparse(wanted)}, {'true' if more.value else 'false'}"  # type: ignore[attr-defined]
                check = f'multigen_check_arguments({size}, {flags}, "{shown.value}");'  # type: ignore[attr-defined]
                return self._after([check], self._convert_expression(read), read)
            if func_name == CHECKED:
                test, value = expr.args
                return self._after(
                    [f"(void)({self._convert_expression(test)});"], self._convert_expression(value), value
                )
            if func_name == KEYWORD:
                return f"multigen_check_keyword({', '.join(map(self._convert_expression, expr.args))})"
            if func_name in (GIVEN, ABSENT):
                source, *texts = expr.args
                given = self._convert_expression(ast.Compare(texts[0], [ast.In()], [source]))
                return f"multigen_check_{func_name.removeprefix('mgen_')}({given}, {', '.join(map(self._convert_expression, texts))})"
            if func_name in (MATCHES, RAN):  # It stores a value.
                return f"({{ (void)({self._convert_expression(expr.args[0])}); true; }})"
            if cast_to(expr) or func_name == CLASS_NAME or func_name.startswith(IS):
                return self._convert_class_helper(func_name, expr)
            if func_name in self._hierarchy.classes and (left := self._hierarchy.abstract_methods(func_name)):
                raise UnsupportedFeatureError(f"{func_name}() raises TypeError: {', '.join(left)} is abstract")
            if func_name in ("print", "str") and func_name not in self.function_return_types:
                texts = [self._shown(arg) for arg in expr.args]
                if len(texts) > 1 and any(text is not arg for text, arg in zip(texts, expr.args)):
                    # Python evaluates every argument before it formats any: a later one may change an instance.
                    binds, nodes = self._bind_in_order(expr.args, always=True)
                    if binds:
                        shown = ast.copy_location(ast.Call(expr.func, nodes, expr.keywords), expr)
                        with self._naming_operands(expr.args, nodes):
                            return self._after(binds, self._convert_expression(shown), shown)
                expr = copy.copy(expr)
                expr.args = texts
            if func_name in (*_LIST_CONSUMERS, "len") and func_name not in self.function_return_types:
                expr = self._over_a_list(expr)
                # Elements with equal keys keep the order they come in, so a key shows a set's order.
                keyed = any(k.arg == "key" for k in expr.keywords) and not self._key_names_element(expr)
                if len(expr.args) == 1 and isinstance(expr.args[0], ast.ListComp) and not keyed:
                    setattr(expr.args[0], "consumer", func_name)  # noqa: B010
            args = [self._convert_expression(arg) for arg in expr.args]
            if func_name in self.function_return_types or func_name in self.defined_structs:
                args = self._copy_borrowed(expr, args)

            # Check if this is a class instantiation
            if func_name in self.defined_structs:
                struct_info = self.defined_structs[func_name]
                fields = struct_info.get("is_dataclass")
                slots = list(struct_info["given"].values()) if fields else self._param_types.get(f"{func_name}_new", [])
                for index, (value, slot) in enumerate(zip(expr.args, slots)):
                    self._refuse_mistyped(value, slot)
                    if _is_container_type(slot):
                        args[index] = _stored(self._coerce(value, args[index], slot), slot)
                # Check if it's a dataclass
                if struct_info.get("is_dataclass"):
                    # Dataclass instantiation: ClassName() -> make_ClassName()
                    args_str = ", ".join(args)
                    return f"make_{func_name}({args_str})"
                else:
                    # Regular class instantiation: ClassName() -> ClassName_new()
                    args_str = ", ".join(args)
                    return f"{func_name}_new({args_str})"

            elif func_name in self.function_return_types:
                return self._call_function(func_name, expr, args)

            elif func_name == "set" and len(args) == 0:
                return _typed("{0}", getattr(expr, "c_type", None) or "")

            # Handle type cast built-ins (but not bool - it uses runtime)
            elif func_name == "float" and hasattr(expr, BITS):
                return self._whole_float(expr.args[0], getattr(expr, BITS))
            elif func_name in ["float", "int", "str"]:
                return self._convert_type_cast(func_name, expr.args)

            # Handle built-in functions with runtime support
            elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                return f"multigen_abs_float({args[0]})"

            elif func_name in ("min", "max", "sum"):
                return self._convert_reduction(func_name, expr, args)

            elif func_name == BOUND:
                return f"mgen_bound({args[0]}, {args[1]}, {args[2]})"

            elif func_name == ADDRESS:
                held = "&" if _is_container_type(self._infer_expression_type(expr.args[0])) else ""
                return f"(long long)(intptr_t){held}({args[0]})"

            elif func_name == "chr":
                arg = expr.args[0] if len(expr.args) == 1 and not expr.keywords else None
                if arg is None or self._is_float_expr(arg) or self._is_string_type(arg):
                    raise UnsupportedFeatureError("chr() takes one int argument")
                return f"multigen_chr({args[0]})"

            elif func_name in ("ord", "round", "sorted"):
                return self._convert_ord_round_sorted(func_name, expr, args)

            elif func_name in ["len", "bool", "abs", "print"] and self.use_runtime:
                # Pass original AST args to print for type detection
                if func_name == "print":
                    return self._convert_print_call(expr.args, args, expr.keywords)
                if func_name == "bool" and len(expr.args) == 1:
                    held = _canonical_type(self._value_type(expr.args[0]))
                    if held not in ("int", "bool"):
                        return self._truth_of(args[0], held, expr.args[0])
                if func_name == "len" and len(expr.args) == 1 and self._is_string_type(expr.args[0]):
                    return self._str_length(expr.args[0], args[0])  # Any str expression, not only a typed local.
                if func_name == "len" and len(expr.args) == 1 and _builds_container(expr.args[0]):
                    return self._len_of_call(expr.args[0], args[0])
                if (
                    func_name == "len"
                    and len(expr.args) == 1
                    and isinstance(expr.args[0], ast.Subscript)
                    and (element := self._subscript_c_type(expr.args[0])) is not None
                    and element.startswith(("vec_", "map_", "set_"))
                ):
                    return f"{element}_size({_address(args[0])})"
                return self._convert_builtin_with_runtime(func_name, args, expr.args)
            else:
                # Emitting an unhandled builtin as a C call linked a different function, or none.
                if func_name in _UNHANDLED_BUILTINS:
                    raise UnsupportedFeatureError(f"Built-in {func_name}() is not supported")
                return self._call_function(func_name, expr, args)

        elif isinstance(expr.func, ast.Attribute):
            # Method call: obj.method() -> ClassName_method(&obj)
            return self._convert_method_call(expr)

        else:
            raise UnsupportedFeatureError("Only simple function calls and method calls supported")

    def _convert_tuple_call(self, name: str, expr: ast.Call) -> str:
        """Convert the length check of an unpacking, or the text of a tuple."""
        held = self._known_type(expr.args[0]) or ""
        if name == "repr" and (shown := self._shown(expr.args[0], as_repr=True)) is not expr.args[0]:
            return self._convert_expression(shown)
        code = self._convert_expression(expr.args[0])
        if name != UNPACK:
            if not held:
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported: the type is unknown")
            item = self._generate_temp_var_name("shown")
            return f"({{ {held} {item} = {code}; {self._container_repr(expr.args[0], held, item)}; }})"
        assert isinstance(expr.args[1], ast.Constant)
        if held.startswith("vec_"):
            size = f"(long long){held}_size({_address(code)})"
            return f"multigen_check_unpack({size}, {ast.unparse(expr.args[1])}, {'true' if len(expr.args) > 2 else 'false'})"
        if held == "char*":
            size = self._convert_expression(ast.Call(ast.Name("len", ast.Load()), [expr.args[0]], []))
            return f"multigen_check_unpack({size}, {ast.unparse(expr.args[1])}, {'true' if len(expr.args) > 2 else 'false'})"
        if not self.is_row(held):
            raise UnsupportedFeatureError(f"unpacking {_article_of(held.rstrip('*'))}: use a tuple or a list")
        if not self._may_be_none(expr.args[0]) or getattr(expr.args[0], "known", False):
            return "(void)0"
        text = "cannot unpack non-iterable NoneType object"
        return f'(void)MGEN_SOME_OR({code}, mgen_raise(MGEN_ERROR_TYPE, "{text}"))'

    def _call_function(self, name: str, call: ast.Call, args: list[str]) -> str:
        """Return a call of a C function, with each argument converted to its parameter's type."""
        for index, c_type in enumerate(self._param_types.get(name, [])[: len(call.args)]):
            args[index] = _stored(self._coerce(call.args[index], args[index], c_type), c_type)
        return f"{name}({', '.join(args)})"

    def _whole_float(self, value: ast.expr, bits: int) -> str:
        """Convert an int for a place declared float, which WholeFloats found not to show the difference."""
        held = self._value_type(value)
        if held == "double":
            return self._convert_expression(value)
        if held not in ("int", "bool"):
            raise UnsupportedFeatureError(f"{ast.unparse(value)} is {_article(held)} where a float is declared")
        return f"multigen_whole_float({self._convert_expression(value)}, {bits})"

    def _convert_type_cast(self, cast_type: str, args: list[ast.expr]) -> str:
        """Convert Python type cast to C cast.

        Args:
            cast_type: Type to cast to ('float', 'int', 'str')
            args: Arguments to the cast (should be exactly 1)

        Returns:
            C cast expression

        Example:
            float(x) → (double)x
            int(x) → (int)x
            str(x) → multigen_int_to_string(x)  [if x is int]

        Note:
            bool(x) is NOT handled here - it uses multigen_bool_int() runtime function
            because Python's bool() has specific truthiness semantics.
        """
        if len(args) != 1:
            raise UnsupportedFeatureError(f"Type cast {cast_type}() expects exactly 1 argument")

        arg = self._convert_expression(args[0])
        if cast_type != "str" and self._is_instance(self._known_type(args[0]) or ""):
            raise UnsupportedFeatureError(
                f"{cast_type}() of {ast.unparse(args[0])}: its class does not define __{cast_type}__()"
            )

        # Map Python types to C types
        if cast_type in ("int", "float") and self._is_string_type(args[0]):
            # A C cast of a char* converts the pointer, not the text.
            return f"multigen_str_to_{cast_type}({arg})"
        if cast_type == "float":
            # Python float is C double
            return f"(double){arg}"
        elif cast_type == "int":
            if self._is_float_expr(args[0]):
                # A C cast of NaN, infinity or a double outside long long is undefined.
                return f"multigen_float_to_int({arg})"
            return f"(int){arg}"
        elif cast_type == "str":
            self.includes_needed.add('#include "multigen_string_ops.h"')
            converted = self._to_c_string_expr(arg, args[0])
            if self._is_float_expr(args[0]) and not self._is_string_type(args[0]):
                # Copy out of the block-scoped repr buffer: the str may outlive it.
                return f'multigen_sprintf_string("%s", {converted})'
            return converted
        else:
            raise UnsupportedFeatureError(f"Type cast {cast_type}() not supported")

    def _over_a_list(self, call: ast.Call) -> ast.Call:
        """Return sorted(), sum(), min() or max() of a dict, set or str as the call on `[x for x in it]`."""
        assert isinstance(call.func, ast.Name)
        if call.func.id not in _LIST_CONSUMERS or len(call.args) != 1:
            return call
        held = _canonical_type(self._known_type(call.args[0]) or "")
        if held != "char*" and not held.startswith("set_") and not _entry_types(held):
            return call
        items = ast.ListComp(ast.Name("__mgen_item", ast.Load()), [_each("__mgen_item", call.args[0])])
        ast.copy_location(items, call)
        setattr(items, "shown", getattr(call, "shown", call))  # noqa: B010
        return ast.copy_location(ast.Call(call.func, [items], call.keywords), call)

    def _convert_ord_round_sorted(self, func_name: str, expr: ast.Call, args: list[str]) -> str:
        """Convert ord(str), round(number) and sorted() of a list[int] or list[float] local.

        Raises:
            UnsupportedFeatureError: For other argument types, keywords, or round's ndigits.
        """
        if func_name == "round" and len(expr.args) == 2 and not expr.keywords:
            if not self._is_int_expr(expr.args[1]):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: the number of digits must be an int")
            kind = "float" if self._is_float_expr(expr.args[0]) else "int"
            return f"multigen_round_{kind}({args[0]}, {args[1]})"
        if (expr.keywords and func_name != "sorted") or len(expr.args) != 1:
            raise UnsupportedFeatureError(f"{func_name}() takes one positional argument here")
        arg = expr.args[0]
        if func_name == "ord":
            if not self._is_string_type(arg):
                raise UnsupportedFeatureError("ord() requires a str argument")
            return f"multigen_ord_str({args[0]})"
        if func_name == "round":
            # libc round() rounds half away from zero; Python rounds half to even.
            return f"multigen_round({args[0]})" if self._is_float_expr(arg) else f"({args[0]})"
        vec_type, source, bind = self._list_arg(arg, args[0])
        result = self._generate_temp_var_name("sorted")
        if (keys := self._sort_keys(expr)) is not None and vec_type.startswith("vec_"):
            reverse, sort = self._keyed_sort(result, vec_type, keys, expr)
            return f"(*({{ {vec_type}* {result} = {_address(args[0])}; {reverse} {sort} {result}; }}))"
        if vec_type not in ("vec_int", "vec_double", "vec_cstr") and not self._is_ordered_type(
            _ELEMENT_OF_CONTAINER.get(vec_type, "")
        ):
            raise UnsupportedFeatureError(
                "sorted() is only supported on a list[int], list[float], list[str], or a list of instances whose "
                "class defines __lt__()"
            )
        sort = self._sort_code(result, vec_type, self._reverse_flag(expr))
        if self._may_tie(arg):
            sort += (
                f" multigen_check_order({result}.data, (size_t){vec_type}_size(&{result}), sizeof *{result}.data, "
                f"{self._comparator(vec_type)});"
            )
        return _box_temp(vec_type, f"({{ {bind}{vec_type} {result} = {vec_type}_clone({source}); {sort} {result}; }})")

    def _len_of_call(self, call: ast.expr, c_call: str) -> str:
        """Return len() of a call's or slice's result."""
        c_type = self._value_type(call)
        if _is_container_type(c_type):
            return f"{c_type}_size({_address(c_call)})"
        raise UnsupportedFeatureError(f"len() of {ast.unparse(call)} is not supported")

    def _convert_builtin_with_runtime(self, func_name: str, args: list[str], nodes: list[ast.expr]) -> str:
        """Convert built-in functions using MultiGen runtime."""
        if func_name == "len":
            # For STC containers, call size function directly
            container_name = args[0]
            container_type = self._held_type(nodes[0]) if nodes else None

            if container_type and _is_container_type(container_type):
                return f"{container_type}_size({_address(container_name)})"
            elif container_type and container_type in ("char*", "const char*", "string"):
                return self._str_length(nodes[0], container_name)
            raise UnsupportedFeatureError(f"len() of {ast.unparse(nodes[0])} is not supported: its type is unknown")
        elif func_name == "bool":
            return f"multigen_bool_int({args[0]})"
        elif func_name == "abs":
            if self._is_instance(self._known_type(nodes[0]) or ""):
                raise UnsupportedFeatureError(f"abs() of {ast.unparse(nodes[0])}: its class does not define __abs__()")
            return f"multigen_abs_int({args[0]})"
        else:
            return f"{func_name}({', '.join(args)})"

    _REDUCTION_ELEMENTS = {"vec_int": "int", "vec_double": "double", "vec_bool": "bool", "vec_cstr": "char*"}

    def _reduction_type(self, func_name: str, expr: ast.Call) -> str | None:
        """Return the C type min/max/sum yields for this call, or None if it is not translated."""
        args = expr.args
        if func_name != "sum" and self._sort_keys(expr) is not None and len(expr.keywords) == 1:
            return _subscript_type(self._list_arg(args[0], "")[0]) if len(args) == 1 else None
        if expr.keywords or not args or (func_name == "sum" and len(args) != 1):
            return None
        if len(args) == 1:
            vec_type = self._list_arg(args[0], "")[0]
            element = self._REDUCTION_ELEMENTS.get(vec_type)
            if func_name != "sum" and self._is_ordered_type(held := _ELEMENT_OF_CONTAINER.get(vec_type, "")):
                return str(held)
            if element == "char*" and func_name == "sum":
                return None
            return "int" if element == "bool" and func_name == "sum" else element
        # Python returns the winning argument itself, so int and float operands cannot share a C type.
        if any(self._is_bool_expr(arg) for arg in args):
            return None
        kinds = {self._known_type(arg) or "" for arg in args}
        if len(kinds) == 1 and self._is_ordered_type(kind := kinds.pop()):
            return kind
        if all(self._is_int_expr(arg) for arg in args):
            return "int"
        if all(self._is_float_expr(arg) for arg in args):
            return "double"
        return "char*" if all(self._is_string_type(arg) for arg in args) else None

    def _convert_reduction(self, func_name: str, expr: ast.Call, args: list[str]) -> str:
        """Lower min/max over scalars or a list variable, and sum over a list variable."""
        c_type = self._reduction_type(func_name, expr)
        if c_type is None:
            takes = "a list[int] or list[float]"
            if self._sort_keys(expr) is not None:
                takes = "with key= one list, dict or str, or two or more arguments of one type, and no default="
            elif func_name != "sum":
                takes = "a list[int], list[float] or list[str], or two or more int, float or str arguments of one type"
            shown = ast.unparse(getattr(expr, "shown", expr))
            raise UnsupportedFeatureError(f"{shown} is not supported: {func_name}() takes {takes}")
        if (keys := self._sort_keys(expr)) is not None:
            return self._keyed_extreme(func_name, expr, args[0], keys)
        result = self._generate_temp_var_name(func_name)
        sign = "<" if func_name == "min" else ">"

        def wins(value: str) -> str:
            if self._is_instance(c_type):
                return self._comes_first(c_type[:-1], value, result, greater=func_name == "max")
            return f"mgen_str_order({value}, {result}) {sign} 0" if c_type == "char*" else f"{value} {sign} {result}"

        # A str found in a list or variable may change later in the statement.
        final = f"mgen_str_copy({result})" if c_type == "char*" else self._hold_for_statement(c_type, result)
        if len(args) > 1:
            value = self._generate_temp_var_name("arg")
            args = [self._keep_operand(node, arg) for node, arg in zip(expr.args, args)]
            steps = "".join(f" {value} = {arg}; if ({wins(value)}) {result} = {value};" for arg in args[1:])
            return f"({{ {c_type} {result} = {args[0]}; {c_type} {value};{steps} {final}; }})"
        vec_type, container, bind = self._list_arg(expr.args[0], args[0])
        index = self._generate_temp_var_name("idx")
        size = f"{vec_type}_size(&{container})"
        item = _element_read(vec_type, f"{vec_type}_at(&{container}, {index})")
        if func_name == "sum" and c_type == "double":
            return f"({{ {bind}multigen_sum_float_array({container}.data, {size}); }})"
        if func_name == "sum":
            step = f"multigen_add_int({result}, {item})"
            return (
                f"({{ {bind}{c_type} {result} = 0; for (size_t {index} = 0; {index} < {size}; {index}++) "
                f"{result} = {step}; {result}; }})"
            )
        return (
            f"({{ {bind}{self._check_several(func_name, expr, c_type, size)}"
            f'if ({size} == 0) mgen_throw(MGEN_ERROR_VALUE, "{func_name}() iterable argument is empty"); '
            f"{c_type} {result} = {_element_read(vec_type, f'{vec_type}_at(&{container}, 0)')}; "
            f"for (size_t {index} = 1; {index} < {size}; {index}++) "
            f"if ({wins(item)}) {result} = {item}; {final}; }})"
        )

    @staticmethod
    def _check_several(func_name: str, call: ast.Call, c_type: str, size: str) -> str:
        """Return the check that `max(*xs)` has two values or more: `max(x)` reads x as a list."""
        if not hasattr(call, "several"):
            return ""
        shown = f'"{_python_type(c_type)}"' if c_type in _SCALAR_TYPES - {"char*"} else "NULL"
        return f'multigen_check_several({size}, "{func_name}", {shown}); '

    def _convert_print_call(
        self, ast_args: list[ast.expr], converted_args: list[str], keywords: list[ast.keyword]
    ) -> str:
        """Convert print() to printf(): one format per argument, joined by `sep` and ended by `end`."""
        separator: tuple[str, list[str]] = (" ", [])
        ending: tuple[str, list[str]] = ("\\n", [])
        named: list[tuple[ast.keyword, tuple[str, list[str]]]] = []
        output, flush, keywords = self._print_target(keywords)
        for keyword in keywords:
            if keyword.arg not in ("sep", "end"):
                raise UnsupportedFeatureError(f"print({keyword.arg}=...) is not supported")
            given = keyword.value
            piece: tuple[str, list[str]]
            if isinstance(given, ast.Constant) and given.value is None:
                continue
            if isinstance(given, ast.Constant) and isinstance(given.value, str):
                piece = (c_text(given.value).replace("%", "%%"), [])
            elif self._is_string_type(given):
                piece = ("%s", [self._convert_expression(given)])
            else:
                raise UnsupportedFeatureError(f"print({keyword.arg}=) must be a str or None")
            named.append((keyword, piece))
            if keyword.arg == "sep":
                separator = piece
            else:
                ending = piece
        held = [_canonical_type(self._value_type(arg)) for arg in ast_args]
        # C leaves the order of printf's arguments unspecified: gcc runs them right to left, clang left to right.
        varying = [n for n in [*ast_args, *(k.value for k in keywords)] if not isinstance(n, ast.Constant)]
        # `sep` appears once per gap in the printf, so a call there must be bound even when it is alone.
        ordered = (len(varying) > 1 and any(self._has_effects(n) for n in varying)) or any(
            isinstance(n, ast.Call) for k in keywords for n in ast.walk(k.value)
        )
        if not ordered and not any(_is_container_type(c_type) for c_type in held):
            specs = [self._print_format(arg, c_arg) for arg, c_arg in zip(ast_args, converted_args)]
            shown = self._printf(specs, separator, ending, output)
            return f"({{ {shown}; {flush} }})" if flush else shown
        if len(ast_args) == 1 and not named and _is_container_type(held[0]) and not self._is_view_call(ast_args[0]):
            text = self._container_repr(ast_args[0], held[0], self._keep_operand(ast_args[0], converted_args[0]))
            shown = self._printf([("%s", text)], separator, ending, output)
            return f"({{ {shown}; {flush} }})" if flush else shown
        # Python evaluates every argument before it formats any: a later argument may change a list.
        steps: list[str] = []
        builds: list[str] = []
        specs = []
        for arg, c_arg, c_type in zip(ast_args, converted_args, held):
            bound = self._generate_temp_var_name("arg")
            if not _is_container_type(c_type):
                steps.append(f"__auto_type {bound} = {self._keep_operand(arg, c_arg)};")
                specs.append(self._print_format(arg, bound))
                continue
            steps.append(f"{_declare(c_type, bound, self._keep_operand(arg, c_arg))};")
            text = self._generate_temp_var_name("repr")
            specs.append(("%s", text))
            builds.append(f"char* {text} = {self._container_repr(arg, c_type, f'(*{bound})')};")
        for keyword, piece in named:
            if not isinstance(keyword.value, ast.Constant):
                bound = self._generate_temp_var_name(keyword.arg or "arg")
                steps.append(f"__auto_type {bound} = {piece[1][0]};")
                piece[1][:] = [bound]
        return f"({{ {' '.join(steps + builds)} {self._printf(specs, separator, ending, output)}; {flush}}})"

    def _print_target(self, keywords: list[ast.keyword]) -> tuple[str, str, list[ast.keyword]]:
        """Return the stream that print() names, "" for stdout, a statement that flushes it, and the other keywords."""
        output, flush = "", False
        for keyword in keywords:
            value = keyword.value
            if keyword.arg == "file" and isinstance(value, ast.Name) and value.id in self._open_files:
                if self._open_files[value.id] == "r":
                    raise UnsupportedFeatureError(f"print(file={value.id}): the file is opened for reading")
                output = value.id
            elif keyword.arg == "flush" and isinstance(value, ast.Constant):
                flush = bool(value.value)
            elif keyword.arg == "flush" or (keyword.arg == "file" and ast.unparse(value) != "None"):
                raise UnsupportedFeatureError(
                    f"print({keyword.arg}={ast.unparse(value)}) is not supported: "
                    + ("use True or False" if keyword.arg == "flush" else "use a standard stream or an open file")
                )
        rest = [k for k in keywords if k.arg not in ("file", "flush")]
        return output, f"fflush({output or 'stdout'}); " if flush else "", rest

    @staticmethod
    def _printf(
        specs: list[tuple[str, str]], separator: tuple[str, list[str]], ending: tuple[str, list[str]], output: str
    ) -> str:
        """Join print()'s formatted arguments with `sep` and end them with `end`."""
        formats = separator[0].join(fmt for fmt, _ in specs) + ending[0]
        values: list[str] = []
        for index, (_, c_value) in enumerate(specs):
            values.extend([*(separator[1] if index else []), c_value])
        values.extend(ending[1])
        call = f"fprintf({output}, " if output else "printf("
        return f'{call}"{formats}"{"".join(f", {v}" for v in values)})'

    def _is_view_call(self, arg: ast.expr) -> bool:
        """Report whether an expression is d.keys() or d.values(), whose repr() names the view."""
        return isinstance(arg, ast.Call) and isinstance(arg.func, ast.Attribute) and bool(self._view_type(arg))

    def _container_repr(self, arg: ast.expr, c_type: str, value: str) -> str:
        """Return a C expression for Python's repr() of a container value, as a temporary."""
        if _is_container_type(c_type) and not self._is_view_call(arg):
            return f"{self._repr_function(arg, c_type)}({_address(value)})"
        sb = self._generate_temp_var_name("sb")
        self.includes_needed.add('#include "multigen_string_ops.h"')
        text = self._append_repr(arg, c_type, value, sb)
        if self._is_view_call(arg) and isinstance(arg, ast.Call) and isinstance(arg.func, ast.Attribute):
            text = f'multigen_sb_puts(&{sb}, "dict_{arg.func.attr}("); {text} multigen_sb_puts(&{sb}, ")");'
        return f"({{ multigen_sb_t {sb} = {{0}}; {text} multigen_sb_finish(&{sb}); }})"

    def _repr_function(self, arg: ast.expr, c_type: str) -> str:
        """Return the C function that gives the repr() of a container type; `arg` is for the messages."""
        function = f"mgen_repr_{c_type}"
        if function not in self._functions_of_class:
            steps = self._append_repr(arg, c_type, "(*xs)", "sb")
            self._used_containers.add(c_type)
            self.function_return_types[function] = "char*"
            self._param_types[function] = [f"{c_type}*"]
            self._functions_of_class[function] = (
                f"static char* {function}(const {c_type}* xs) {{\n    multigen_sb_t sb = {{0}};\n    {steps}\n"
                "    return multigen_sb_finish(&sb);\n}\n"
            )
            self.includes_needed.add('#include "multigen_string_ops.h"')
        return function

    def _append_repr(self, arg: ast.expr, c_type: str, value: str, sb: str) -> str:
        """Return C statements that append Python's repr() of a value of c_type to the builder sb."""
        if c_type == "int":
            return f"multigen_sb_int(&{sb}, (long long)({value}));"
        if c_type == "bool":
            return f'multigen_sb_puts(&{sb}, ({value}) ? "True" : "False");'
        if c_type == "double":
            return f"multigen_sb_puts(&{sb}, multigen_float_repr({value}, (char[32]){{0}}));"
        if c_type in ("char*", "const char*"):
            return f"multigen_sb_str_repr(&{sb}, {value});"
        if c_type.startswith("set_"):
            raise UnsupportedFeatureError(
                f"print() of the set {ast.unparse(arg)} is not supported: CPython's set order is not reproduced"
            )
        index = self._generate_temp_var_name("idx")
        element = _ELEMENT_OF_CONTAINER.get(c_type) or _vec_row(c_type)
        if c_type.startswith("vec_") and element:
            size = f"{c_type}_size(&{value})"
            at = f"{c_type}_at(&{value}, {index})"
            item = _element_read(c_type, at)
        elif types := _entry_types(c_type):
            header, key_read, value_read = self._map_iteration(c_type, value)
            first = self._generate_temp_var_name("first")
            return (
                f'multigen_sb_puts(&{sb}, "{{"); bool {first} = true; {header} {{ '
                f'if (!{first}) multigen_sb_puts(&{sb}, ", "); {first} = false; '
                f'{self._append_repr(arg, types[0], key_read, sb)} multigen_sb_puts(&{sb}, ": "); '
                f'{self._append_repr(arg, types[1], value_read, sb)} }} multigen_sb_puts(&{sb}, "}}");'
            )
        elif self._optional is not None and self._optional.is_tuple(c_type):
            item = self._generate_temp_var_name("item")
            steps = ""
            fields = self._optional.fields(c_type)
            for nth, field in enumerate(fields):
                read = f"(*{item}->{FIELD}{nth})" if _is_container_type(field) else f"{item}->{FIELD}{nth}"
                steps += (
                    (f'multigen_sb_puts(&{sb}, ", "); ' if nth else "") + self._append_repr(arg, field, read, sb) + " "
                )
            end = ",)" if len(fields) == 1 else ")"
            shown = f'multigen_sb_puts(&{sb}, "("); {steps}multigen_sb_puts(&{sb}, "{end}");'
            return f'{{ {c_type} {item} = {value}; if ({item}) {{ {shown} }} else multigen_sb_puts(&{sb}, "None"); }}'
        elif is_enum_class(c_type):
            item = self._generate_temp_var_name("item")
            text = f'{item} ? {c_type[:-1]}___repr__({item}) : "None"'
            return f"{{ {c_type} {item} = {value}; multigen_sb_puts(&{sb}, {text}); }}"
        elif self._optional is not None and self._optional.is_optional(c_type):
            item = self._generate_temp_var_name("item")
            held_type = self.defined_structs[c_type[:-1]]["attributes"][VALUE]
            read = f"(*{item}->{VALUE})" if _is_container_type(held_type) else f"{item}->{VALUE}"
            held = self._append_repr(arg, held_type, read, sb)
            return f'{{ {c_type} {item} = {value}; if ({item}) {{ {held} }} else multigen_sb_puts(&{sb}, "None"); }}'
        elif (
            self._is_instance(c_type)
            and c_type[:-1] in self._hierarchy.classes
            and (method := self._text_method(c_type[:-1], as_repr=True))
        ):
            if method == SHOWN:
                target, holder = self._shown_function(c_type[:-1]), c_type[:-1]
            else:
                target, holder = self._method_target(c_type[:-1], method, False)
            item, text = self._generate_temp_var_name("item"), self._generate_temp_var_name("text")
            return (
                f"{{ {c_type} {item} = {value}; char* {text} = {item} ? {target}(({holder}*){item}) : NULL; "
                f'multigen_sb_puts(&{sb}, {text} ? {text} : "None"); }}'
            )
        elif c_type.endswith("*") and c_type[:-1] in self.defined_structs:
            raise UnsupportedFeatureError(
                f"print() of {ast.unparse(arg)} is not supported: it holds instances of '{c_type[:-1]}', "
                "which Python prints by address"
            )
        else:
            raise UnsupportedFeatureError(
                f"print() of {ast.unparse(arg)} is not supported: it holds {_python_type(c_type)}"
            )
        return (
            f'multigen_sb_puts(&{sb}, "["); for (size_t {index} = 0; {index} < (size_t){size}; {index}++) {{ '
            f'if ({index}) multigen_sb_puts(&{sb}, ", "); {self._append_repr(arg, element, item, sb)} }} '
            f'multigen_sb_puts(&{sb}, "]");'
        )

    def _print_format(self, arg_expr: ast.expr, c_arg: str) -> tuple[str, str]:
        """Return the printf format and argument that print Python's str() of an expression."""
        if (isinstance(arg_expr, ast.Constant) and isinstance(arg_expr.value, str)) or self._is_string_type(arg_expr):
            return "%s", c_arg
        if isinstance(arg_expr, ast.Name) and self.variable_context.get(arg_expr.id) in ("str", "char*"):
            return "%s", c_arg
        if self._is_bool_expr(arg_expr):
            return "%s", f'({c_arg}) ? "True" : "False"'
        if self._is_float_expr(arg_expr):
            return "%s", f"multigen_float_repr({c_arg}, (char[32]){{0}})"
        if not self._is_int_expr(arg_expr):
            # %lld of a container or struct printed its address.
            raise UnsupportedFeatureError(
                f"print() of {ast.unparse(arg_expr)} is not supported: not an int, float, bool or str"
            )
        # The cast covers size_t from len() and int-returning runtime helpers.
        return "%lld", f"(long long)({c_arg})"

    def _convert_method_call(self, expr: ast.Call) -> str:
        """Convert method calls: obj.method(args) -> ClassName_method(&obj, args)."""
        if not isinstance(expr.func, ast.Attribute):
            raise UnsupportedFeatureError("Expected attribute access for method call")

        obj_expr = expr.func.value
        method_name = expr.func.attr
        if (store := getattr(expr, "splice", None)) and not self._is_list_type(obj_expr):
            raise UnsupportedFeatureError(f"{ast.unparse(store)}: assigning to a slice is only supported on a list")
        if method_name == "clear" and hasattr(expr, "is_delete") and not self._is_list_type(obj_expr):
            raise UnsupportedFeatureError(f"del {ast.unparse(obj_expr)}[...] with a slice is only supported on a list")

        if (math_name := self._math_name(expr.func)) is not None:
            return self._convert_math_call(math_name, expr)
        if (dotted := self._stdlib_attribute(expr.func)) is not None:
            return self._convert_stdlib_call(dotted, expr)

        if isinstance(obj_expr, ast.Name) and obj_expr.id in self._open_files:
            return self._convert_file_method(obj_expr.id, method_name, expr)

        if method_name == "copy" and not (expr.args or expr.keywords) and _is_container_type(self._held_type(obj_expr)):
            return self._convert_expression(self._copy_of(obj_expr))

        # Convert the object and arguments
        obj = self._convert_expression(obj_expr)
        if method_name in _SET_READERS and self._is_set_type(obj_expr) and not expr.keywords:
            return self._combine_method(obj, method_name, obj_expr, expr.args)
        args = [self._convert_expression(arg) for arg in expr.args]

        # Check if this is a string method call
        if self._is_string_type(obj_expr) and method_name == "join":
            return self._convert_str_join(obj, expr)
        if self._is_string_type(obj_expr):
            for arg in expr.args:
                if method_name in ("startswith", "endswith", "count") and not self._is_string_type(arg):
                    raise UnsupportedFeatureError(f"str.{method_name}() takes one str argument here")
            return self._convert_string_method(obj, method_name, args, expr)

        # Check if this is a list method call
        if self._is_list_type(obj_expr):
            if method_name == "sort":
                return self._sort_list(expr, obj, self._held_type(obj_expr))
            if expr.keywords:
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: keyword arguments are not supported")
            return self._convert_list_method(obj, method_name, args, obj_expr, expr.args, expr)

        # Check if this is a set method call
        if self._is_set_type(obj_expr):
            return self._convert_set_method(obj, method_name, args, obj_expr, expr.args)

        # Try to determine the class type from the object
        # For now, we'll use a simple heuristic - look for known class names
        class_name = self._struct_of(obj_expr)
        if class_name:
            # Methods take the struct by pointer; `self` already is one.
            is_pointer = (self._known_type(obj_expr) or "").endswith("*")
            target, holder = self._method_target(class_name, method_name, getattr(expr.func, "direct", False))
            params = self._param_types.get(f"{class_name}_{method_name}", [])
            args = self._copy_borrowed(expr, args)
            args = [
                _stored(self._coerce(expr.args[i], code, params[i]), params[i])
                for i, code in enumerate(args[: len(params)])
            ] + args[len(params) :]
            receiver = self._some(obj_expr, obj, method_name) if is_pointer else f"&{obj}"
            if (failure := getattr(expr.func, "failure", None)) and self._may_be_none(obj_expr):
                receiver = f"MGEN_SOME_OR({obj}, {failure})"
            if holder != class_name:
                receiver = f"({holder}*)({receiver})"
            return f"{target}({', '.join([receiver, *args])})"
        else:
            held = self._held_type(obj_expr)
            if held.startswith("map_"):
                if method_name == "get":
                    return self._convert_dict_get(expr, obj, held, args)
                if method_name in ("keys", "values"):
                    return self._convert_dict_view(expr, obj_expr)
                if method_name in ("pop", "setdefault", "update", "clear"):
                    return self._convert_dict_change(expr, method_name, obj, held, args)
                raise UnsupportedFeatureError(f"dict.{method_name}() is not supported")
            if isinstance(obj_expr, ast.Name) and obj_expr.id in self._closed_files:
                raise UnsupportedFeatureError(
                    f"'{obj_expr.id}.{method_name}()' is called after its with block closed it"
                )
            if not isinstance(obj_expr, ast.Name) or self._local_type(obj_expr.id) is not None:
                # Pasting the method onto a value's C text built nothing that exists.
                raise UnsupportedFeatureError(f"{ast.unparse(expr.func)}() is not supported")
            # A module function: mod.f() -> mod_f()
            args_str = ", ".join(args)
            return f"{obj}_{method_name}({args_str})"

    @typed_as_target
    def _is_string_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a string type."""
        # Check if it's a string literal
        if isinstance(expr, ast.Constant) and isinstance(expr.value, str):
            return True

        if isinstance(expr, ast.JoinedStr):
            return True
        if isinstance(expr, (ast.IfExp, ast.BoolOp)):
            return not self._is_bool_expr(expr) and self._branch_type(expr, _branches(expr)) == "char*"
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name):
            if self.function_return_types.get(expr.func.id) in ("char*", "const char*"):
                return True
        if (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and isinstance(expr.func.value, ast.Name)
            and expr.func.value.id in self._open_files
        ):
            return expr.func.attr in ("read", "readline")
        if (
            isinstance(expr, ast.Subscript)
            and isinstance(expr.value, ast.Name)
            and not isinstance(expr.slice, ast.Slice)
            and self._local_type(expr.value.id) == "vec_cstr"
        ):
            return True
        if isinstance(expr, ast.Subscript) and self._is_string_type(expr.value):
            return True
        if isinstance(expr, ast.Subscript) and self._subscript_c_type(expr) == "char*":
            return True
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Add):
            return self._is_string_type(expr.left) or self._is_string_type(expr.right)
        if self._is_repeat(expr):
            return True
        if (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Name)
            and expr.func.id in {"str", "chr", "repr", REPR, CLASS_NAME} - self.function_return_types.keys()
        ):
            return True
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) and expr.func.id in ("min", "max"):
            return self._known_type(expr) == "char*"

        # Check if it's a variable with string type
        if isinstance(expr, ast.Name):
            var_name = expr.id
            if var_name in self.variable_context:
                var_type = self.variable_context[var_name]
                return var_type in ["str", "char*", "const char*"] or "char*" in var_type

        # Check if it's a method call that returns a string (for chaining)
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Attribute):
            method_name = expr.func.attr
            # String methods that return strings
            if method_name == "join" or RESULTS.get(method_name) == "char*":
                # Check if the object being called on is a string
                return self._is_string_type(expr.func.value)
            if (
                method_name in ("pop", "get", "setdefault")
                and _subscript_type(self._held_type(expr.func.value)) == "char*"
            ):
                return True
            class_name = self._struct_of(expr.func.value)
            if class_name:
                return self.function_return_types.get(f"{class_name}_{method_name}") in ("char*", "const char*")

        # Check if it's an attribute access (e.g., self.text, obj.attr)
        if isinstance(expr, ast.Attribute) and self._attribute_type(expr) is not None:
            return self._attribute_type(expr) in ("char*", "const char*")
        if isinstance(expr, ast.Attribute):
            # For attribute access, look up the attribute in class definitions
            if isinstance(expr.value, ast.Name) and expr.value.id == "self":
                # This is self.attribute - check if we know this attribute is a string
                attr_name = expr.attr
                # Look through defined structs to find this attribute's type
                for _class_name, class_info in self.defined_structs.items():
                    if attr_name in class_info.get("attributes", {}):
                        attr_type = class_info["attributes"][attr_name]
                        return attr_type in ["str", "char*"]
            else:
                # For obj.attr, try to determine the object type
                obj_expr = expr.value
                if isinstance(obj_expr, ast.Name):
                    obj_name = obj_expr.id
                    if obj_name in self.variable_context:
                        obj_type = self.variable_context[obj_name]
                        if obj_type.rstrip("*") in self.defined_structs:
                            attr_name = expr.attr
                            class_info = self.defined_structs[obj_type.rstrip("*")]
                            if attr_name in class_info.get("attributes", {}):
                                attr_type = class_info["attributes"][attr_name]
                                return attr_type in ["str", "char*"]

        return False

    def _convert_str_join(self, sep: str, expr: ast.Call) -> str:
        """Convert sep.join(xs) for a list[str]."""
        source = expr.args[0] if len(expr.args) == 1 and not expr.keywords else None
        c_type = self._value_type(source) if source is not None else ""
        if source is not None and c_type == "char*":
            characters = ast.ListComp(ast.Name("__mgen_item", ast.Load()), [_each("__mgen_item", source)])
            source, c_type = ast.fix_missing_locations(ast.copy_location(characters, source)), "vec_cstr"
        if source is None or c_type != "vec_cstr":
            raise UnsupportedFeatureError("str.join() takes one list[str] here")
        held = self._generate_temp_var_name("join")
        items = self._generate_temp_var_name("items")
        read = self._convert_expression(source)
        return (
            f"({{ vec_cstr {held} = {read}; size_t __mgen_n = vec_cstr_size(&{held}); "
            f"const char** {items} = malloc((__mgen_n ? __mgen_n : 1) * sizeof *{items}); "
            f"for (size_t __mgen_k = 0; __mgen_k < __mgen_n; __mgen_k++) {items}[__mgen_k] = cstr_str(&{held}.data[__mgen_k]); "
            f"char* __mgen_joined = multigen_str_join({sep}, {items}, __mgen_n); free({items}); __mgen_joined; }})"
        )

    def _convert_string_method(self, obj: str, method_name: str, args: list[str], call: ast.Call) -> str:
        """Convert string method calls to appropriate C code.

        Delegates to CStringMethodConverter for the actual conversion.
        """
        if call.keywords:
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: keyword arguments are not supported")
        given = [(code, "char*" if code == "NULL" else self._value_type(a)) for code, a in zip(args, call.args)]
        result = convert_method(obj, method_name, [(code, _canonical_type(kind)) for code, kind in given])
        if result is None:
            result = self._string_converter.convert_string_method(obj, method_name, args)
        # Merge includes needed by string converter
        self.includes_needed.update(self._string_converter.includes_needed)
        if RESULTS[method_name] != "vec_cstr":
            return result
        self._used_containers.add("vec_cstr")
        return f"(*(vec_cstr*)mgen_box_temp({result}))"

    def _is_list_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a list/vector type."""
        # Check if it's a list literal
        if isinstance(expr, ast.List):
            return True

        return self._held_type(expr).startswith("vec_")

    def _convert_list_method(
        self,
        obj: str,
        method_name: str,
        args: list[str],
        obj_expr: ast.expr,
        ast_args: list[ast.expr],
        call: ast.Call,
    ) -> str:
        """Convert list method calls to STC vector operations."""
        # Get the variable name to determine the vec type
        vec_type = self._held_type(obj_expr)
        if not vec_type:
            raise UnsupportedFeatureError(f"{ast.unparse(obj_expr)}.{method_name}() is on a list of unknown type")

        if method_name == "append":
            if len(args) != 1:
                raise UnsupportedFeatureError("list.append() requires exactly one argument")
            if ast_args:
                self._refuse_mistyped(ast_args[0], _literal_slots(vec_type)[1] or "")

            # vec_cstr holds STC cstr: a literal is wrapped, any other str is copied.
            arg_str = args[0]
            if vec_type == "vec_cstr" and ast_args and len(ast_args) == 1:
                literal = isinstance(ast_args[0], ast.Constant)
                arg_str = f"cstr_lit({args[0]})" if literal else f"cstr_from({args[0]})"

            return self._push(vec_type, _address(obj), arg_str)

        elif method_name == "extend" and hasattr(call, "splice"):
            return self._store_slice(obj, vec_type, args, ast_args)

        elif method_name == "extend":
            if len(args) != 1:
                raise UnsupportedFeatureError("list.extend() requires exactly one argument")
            return self._list_extend(obj, vec_type, ast_args[0])

        elif method_name == "pop":
            # vec_int_pop(&data) - returns and removes last element
            if len(args) > 1:
                raise UnsupportedFeatureError("list.pop() takes at most one argument")
            value = self._generate_temp_var_name("pop")
            if ast_args and not self._is_bool_expr(ast_args[0]):
                self._refuse_mistyped(ast_args[0], "int")
            if args or vec_type == "vec_cstr" or self._is_counted(_ELEMENT_OF_CONTAINER.get(vec_type, "")):
                message = "list assignment" if getattr(call, "is_delete", False) else "pop"
                return self._list_pop(obj, vec_type, args[0] if args else None, value, message)
            return (
                f'({{ if ({vec_type}_size(&{obj}) == 0) MGEN_RAISE(MGEN_ERROR_INDEX, "pop from empty list"); '
                f"__typeof__(*{vec_type}_back(&{obj})) {value} = *{vec_type}_back(&{obj}); "
                f"{vec_type}_pop(&{obj}); {value}; }})"
            )

        elif method_name == "clear":
            if getattr(call, "is_delete", False):
                return self._delete_slice(obj, vec_type, args, ast_args)
            if args:
                raise UnsupportedFeatureError("list.clear() takes no arguments")
            return f"{vec_type}_clear(&{obj})"

        elif method_name == "insert" and len(args) == 2:
            self._refuse_mistyped(ast_args[0], "int")
            self._refuse_mistyped(ast_args[1], _literal_slots(vec_type)[1] or "")
            at, item, xs = (self._generate_temp_var_name(name) for name in ("at", "item", "list"))
            value = f"cstr_from({args[1]})" if vec_type == "vec_cstr" else args[1]
            value = _stored(value, _ELEMENT_OF_CONTAINER.get(vec_type, ""))
            return (
                f"({{ long long {at} = {args[0]}; __typeof__(*{obj}.data) {item} = {value}; {vec_type}* {xs} = &{obj}; "
                f"{at} = (long long)multigen_insert_at({at}, (size_t){vec_type}_size({xs})); {vec_type}_push({xs}, {item}); "
                f"memmove({xs}->data + {at} + 1, {xs}->data + {at}, (size_t)({vec_type}_size({xs}) - 1 - {at}) * sizeof *{xs}->data); "
                f"{xs}->data[{at}] = {item}; }})"
            )

        elif method_name == "reverse" and not args:
            lo, hi, item = (self._generate_temp_var_name(name) for name in ("low", "high", "item"))
            return (
                f"({{ for (long long {lo} = 0, {hi} = (long long){vec_type}_size(&{obj}) - 1; {lo} < {hi}; {lo}++, {hi}--) {{ "
                f"__typeof__(*{obj}.data) {item} = {obj}.data[{lo}]; {obj}.data[{lo}] = {obj}.data[{hi}]; {obj}.data[{hi}] = {item}; }} }})"
            )

        elif method_name in ("index", "count", "remove") and len(args) == 1:
            self._refuse_mistyped(ast_args[0], _literal_slots(vec_type)[1] or "")
            return self._list_search(obj, vec_type, method_name, args[0])

        else:
            raise UnsupportedFeatureError(f"Unsupported list method: {method_name}")

    def _element_equals(self, c_type: str, element: str, value: str) -> str:
        """Return Python's == of a list element and a value of its type; refuse types == does not translate for."""
        if c_type == "vec_cstr":
            return f"strcmp(cstr_str(&{element}), {value}) == 0"
        if c_type in ("vec_int", "vec_double", "vec_bool"):
            return f"{element} == {value}"
        held = _ELEMENT_OF_CONTAINER.get(c_type, "")
        if _is_container_type(held):
            return self._same_values(held, element, value)
        return self._instance_values_equal(held, element, value)

    def _instance_values_equal(self, held: str, element: str, value: str) -> str:
        """As _element_equals, for the instances and tuples of a class."""
        if held[:-1] in self._tuples.elements:
            return f"mgen_equal_{held[:-1].removeprefix('mgen_tup_')}({element}, {value})"
        if is_enum_class(held):
            return f"{element} == {value}"
        if self._is_instance(held) and held[:-1] in self._hierarchy.classes and not self._is_generated_class(held):
            return self._instances_equal(held[:-1], element, value)
        raise UnsupportedFeatureError(f"Comparing the elements of a container of {_python_type(held)} is not supported")

    def _is_generated_class(self, c_type: str) -> bool:
        """Report whether a type holds a `T | None` or a tuple."""
        return self._optional is not None and (self._optional.is_optional(c_type) or self._optional.is_tuple(c_type))

    def _list_search(self, obj: str, vec_type: str, method: str, needle: str) -> str:
        """Convert xs.index(v), xs.count(v) or xs.remove(v), comparing from the start as Python does."""
        held, at, total = (self._generate_temp_var_name(name) for name in ("needle", "at", "total"))
        element = "const char*" if vec_type == "vec_cstr" else _slot_type(_ELEMENT_OF_CONTAINER[vec_type])
        needle = _stored(needle, _ELEMENT_OF_CONTAINER[vec_type])
        equal = self._element_equals(vec_type, f"{obj}.data[{at}]", held)
        size = f"(long long){vec_type}_size(&{obj})"
        start = f"({{ {element} {held} = {needle}; long long {at} = 0; "
        if method == "count":
            return f"{start}long long {total} = 0; for (; {at} < {size}; {at}++) if ({equal}) {total}++; {total}; }})"
        search = f"{start}while ({at} < {size} && !({equal})) {at}++; "
        if method == "index":
            return f'{search}if ({at} == {size}) mgen_throw(MGEN_ERROR_VALUE, "value is not in list"); {at}; }})'
        missing = f'if ({at} == {size}) MGEN_RAISE(MGEN_ERROR_VALUE, "list.remove(x): x not in list");'
        close = self._close_gap(obj, vec_type, at)
        if self._is_counted(removed := _ELEMENT_OF_CONTAINER[vec_type]):
            release = "mgen_box_release" if _is_container_type(removed) else "mgen_release"
            gone = self._generate_temp_var_name("removed")
            close = f"void* {gone} = {obj}.data[{at}]; {close} {release}({gone});"
        return f"{search}{missing} {close} }})"

    def _delete_slice(self, obj: str, vec_type: str, args: list[str], ast_args: list[ast.expr]) -> str:
        """Convert `del xs[i:j:k]`: the elements move to the end of the list, which then drops them."""
        for given in (ast_args[1], ast_args[3], ast_args[4]):
            if not self._is_bool_expr(given):
                self._refuse_mistyped(given, "int")
        xs, count = self._generate_temp_var_name("list"), self._generate_temp_var_name("count")
        drop = self._drop_element(vec_type, f"{xs}->data[{xs}->size + {count}]")
        return (
            f"({{ {vec_type}* {xs} = &{obj}; long long {count} = multigen_cut({xs}->data, {vec_type}_size({xs}), "
            f"sizeof *{xs}->data, {', '.join(args)}); {xs}->size -= {count}; "
            f"{f'while ({count}-- > 0) {drop};' if drop else ''} }})"
        )

    def _drop_element(self, vec_type: str, element: str) -> str:
        """Return the expression that frees what an element of a list holds, or "" if it holds nothing."""
        if vec_type == "vec_cstr":
            return f"cstr_drop(&{element})"
        if self._is_counted(held := _ELEMENT_OF_CONTAINER[vec_type]):
            return f"{'mgen_box_release' if _is_container_type(held) else 'mgen_release'}({element})"
        return ""

    def _store_slice(self, obj: str, vec_type: str, args: list[str], ast_args: list[ast.expr]) -> str:
        """Convert `xs[i:j:k] = ys`. The new elements are copied first: `ys` may be `xs` or hold what is replaced."""
        value = ast_args[0]
        for given in (ast_args[2], ast_args[4], ast_args[5]):
            if not self._is_bool_expr(given):
                self._refuse_mistyped(given, "int")
        empty = isinstance(value, ast.List) and not value.elts
        if not empty:
            given_type = self._value_type(value)
            if given_type.startswith(("map_", "set_")) or given_type == "char*" or self.is_row(given_type):
                shown = ast.unparse(value)
                raise UnsupportedFeatureError(f"Assigning {shown} to a slice is not supported: use list({shown})")
            self._refuse_mistyped(value, vec_type)
            if self._value_type(value) != vec_type:
                raise UnsupportedFeatureError(f"{ast.unparse(value)} is not a {_python_type(vec_type)}")
        ys, xs, new, first, count, step, k, size = (
            self._generate_temp_var_name(name)
            for name in ("values", "list", "new", "first", "count", "step", "k", "size")
        )
        code = "NULL" if empty else _address(self._coerce(value, args[0], vec_type))
        drop = self._drop_element(vec_type, f"{xs}->data[{first} + {k} * {step}]")
        copied = self._element_copy(vec_type, f"{ys}->data[{k}]")
        return (
            f"({{ {'' if empty else f'const {vec_type}* {ys} = {code}; '}{vec_type}* {xs} = &{obj}; "
            f"long long {size}, {first}, {step} = {args[5]}, {count} = multigen_slice_adjust({vec_type}_size({xs}), "
            f"{', '.join(args[1:5])}, {step}, &{first}); "
            f"multigen_check_splice({step}, {count}, {'0' if empty else f'{vec_type}_size({ys})'}); "
            f"{vec_type} {new} = {{0}}; "
            + ("" if empty else f"for (long long {k} = 0; {k} < {ys}->size; {k}++) {vec_type}_push(&{new}, {copied}); ")
            + (f"for (long long {k} = 0; {k} < {count}; {k}++) {drop}; " if drop else "")
            + f"if (({size} = {xs}->size - {count} + {new}.size) > {vec_type}_capacity({xs})) "
            f"{vec_type}_reserve({xs}, {size} + {size} / 2); "
            f"{xs}->size += multigen_splice({xs}->data, {xs}->size, sizeof *{xs}->data, {first}, {count}, {step}, "
            f"{new}.data, {new}.size); {new}.size = 0; {vec_type}_drop(&{new}); }})"
        )

    @staticmethod
    def _close_gap(obj: str, vec_type: str, at: str) -> str:
        """Return statements that remove the element at a checked index; a list of str frees the text."""
        drop = f"cstr_drop(&{obj}.data[{at}]); " if vec_type == "vec_cstr" else ""
        return (
            f"{drop}memmove({obj}.data + {at}, {obj}.data + {at} + 1, "
            f"(size_t)({vec_type}_size(&{obj}) - 1 - {at}) * sizeof *{obj}.data); {obj}.size--;"
        )

    def _list_pop(self, obj: str, vec_type: str, index: str | None, value: str, action: str) -> str:
        """Convert xs.pop(i), `del xs[i]`, or xs.pop() of a list of str, whose text becomes a temporary."""
        at = self._generate_temp_var_name("at")
        size = f"{vec_type}_size(&{obj})"
        empty = '"pop from empty list"'
        outside = f'"{action} index out of range"'
        message = empty if index is None else outside if action != "pop" else f"{size} ? {outside} : {empty}"
        read = f"mgen_str_copy(cstr_str(&{obj}.data[{at}]))" if vec_type == "vec_cstr" else f"{obj}.data[{at}]"
        return (
            f"({{ ptrdiff_t {at} = {index or -1}; {at} = multigen_index_or({at}, {size}, {message}); "
            f"__auto_type {value} = {read}; {self._close_gap(obj, vec_type, at)} {value}; }})"
        )

    def _reverse_flag(self, call: ast.Call) -> str:
        """Return the C value of sort's and sorted's reverse=."""
        given = [k for k in call.keywords if k.arg != "key"]
        if not given:
            return "false"
        if len(given) > 1 or given[0].arg != "reverse" or not self._is_bool_expr(given[0].value):
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: only key=, and reverse= with a bool, are supported")
        return self._convert_expression(given[0].value)

    @staticmethod
    def _sort_keys(call: ast.Call) -> ast.ListComp | None:
        """Return the comprehension _BuiltByComprehension made of a sort's key=."""
        keys = next((k.value for k in call.keywords if k.arg == "key"), None)
        return keys if isinstance(keys, ast.ListComp) else None

    def _key_names_element(self, call: ast.Call) -> bool:
        """Report whether a key includes the element itself, so that no two elements of a set have equal keys."""
        keys = self._sort_keys(call)
        if keys is None or self._has_effects(keys.elt):
            return False
        parts = keys.elt.elts if isinstance(keys.elt, ast.Tuple) else [keys.elt]
        if self._catches and not all(map(self._cannot_raise, parts)):
            return False
        target = keys.generators[0].target
        return any(isinstance(p, ast.Name) and isinstance(target, ast.Name) and p.id == target.id for p in parts)

    def _keyed_types(self, items: str, vec_type: str, keys: ast.ListComp) -> dict[str, str]:
        """Return the type of the name that the key of a sort gives an element."""
        each = ast.comprehension(keys.generators[0].target, ast.Name(items, ast.Load()), [], 0)
        with self._scoped_types({items: vec_type}):
            return self._comprehension_types(each)

    def _key_list(self, items: str, vec_type: str, keys: ast.ListComp) -> tuple[str, str, str]:
        """Return the type of the list of keys, C for it, and its comparator, given a pointer to the elements."""
        if isinstance(keys.elt, ast.Tuple):
            return self._key_rows(items, vec_type, keys, self._flat_key(items, vec_type, keys, keys.elt.elts))
        source = keys.generators[0]
        with self._scoped_types(self._keyed_types(items, vec_type, keys)):
            if self._changes.in_expression(keys.elt, self._is_string_type, self._is_plain, self._is_builtin):
                raise UnsupportedFeatureError(f"{ast.unparse(keys.elt)} changes an object, so it cannot be a sort key")
        made = ast.ListComp(keys.elt, [ast.comprehension(source.target, ast.Name(items, ast.Load()), [], 0)])
        with self._scoped_types({items: vec_type}):
            if self._optional is not None:
                rewritten = self._optional.expression(ast.fix_missing_locations(made))
                assert isinstance(rewritten, ast.ListComp)
                made = rewritten
                with self._scoped_types(self._comprehension_types(made.generators[0])):
                    parts = self._optional.sort_parts(made.elt)
                if parts is not None:
                    return self._key_rows(items, vec_type, keys, parts)
            key_type = self._known_type(made) or ""
            if key_type not in ("vec_int", "vec_double", "vec_cstr", "vec_bool") and not self._is_ordered_type(
                _ELEMENT_OF_CONTAINER.get(key_type, "")
            ):
                raise UnsupportedFeatureError(f"The sort key {ast.unparse(keys.elt)} is not an int, float, bool or str")
            return key_type, self._convert_expression(made), self._comparator(key_type)

    def _flat_key(self, items: str, vec_type: str, keys: ast.ListComp, parts: list[ast.expr]) -> list[ast.expr]:
        """Replace each part of a sort key that is a tuple by its elements: rows compare one level of columns."""
        if self._optional is None:
            return parts
        flat: list[ast.expr] = []
        for part in parts:
            if isinstance(part, ast.Tuple):
                flat += self._flat_key(items, vec_type, keys, part.elts)
                continue
            source = ast.comprehension(keys.generators[0].target, ast.Name(items, ast.Load()), [], 0)
            made = ast.fix_missing_locations(ast.copy_location(ast.ListComp(part, [source]), keys))
            with self._scoped_types({items: vec_type}):
                rewritten = self._optional.expression(made)
                assert isinstance(rewritten, ast.ListComp)
                with self._scoped_types(self._comprehension_types(rewritten.generators[0])):
                    flat += self._optional.sort_parts(rewritten.elt) or [part]
        return flat

    def _key_rows(self, items: str, vec_type: str, keys: ast.ListComp, parts: list[ast.expr]) -> tuple[str, str, str]:
        """As _key_list, for a tuple: a list per element, and a list of row numbers to sort by them."""
        if not 0 < len(parts) <= 8 or any(isinstance(part, (ast.Tuple, ast.Starred)) for part in parts):
            raise UnsupportedFeatureError(f"The sort key {ast.unparse(keys.elt)} is not a flat tuple of 1 to 8 values")
        with self._scoped_types(self._keyed_types(items, vec_type, keys)):
            changes = len(parts) > 1 and self._has_effects(keys.elt)
        if changes:
            raise UnsupportedFeatureError(
                f"The sort key {ast.unparse(keys.elt)} has effects: its elements are computed list by list"
            )
        lists, columns = "", ""
        for at, part in enumerate(parts):
            name = self._generate_temp_var_name("column")
            key_type, code, compare = self._key_list(items, vec_type, ast.ListComp(part, keys.generators))
            lists += f"{key_type}* {name} = {_address(code)}; "
            columns += f"multigen_key_columns[{at}] = (multigen_key_column_t){{{name}->data, sizeof *{name}->data, {compare}}}; "
        self._used_containers.add("vec_int")
        rows, row = self._generate_temp_var_name("rows"), self._generate_temp_var_name("row")
        return (
            "vec_int",
            f"(*({{ {lists}vec_int* {rows} = {_address(_typed('{0}', 'vec_int'))}; "
            f"for (ptrdiff_t {row} = 0; {row} < {vec_type}_size({items}); {row}++) vec_int_push({rows}, {row}); "
            f"{columns}multigen_key_column_count = {len(parts)}; {rows}; }}))",
            "multigen_compare_rows",
        )

    def _keyed_extreme(self, func_name: str, call: ast.Call, code: str, keys: ast.ListComp) -> str:
        """Convert min() or max() with key=: the first element whose key is the smallest or largest."""
        vec_type = self._list_arg(call.args[0], "")[0]
        element = _subscript_type(vec_type) or ""
        items, held, at = (self._generate_temp_var_name(n) for n in ("items", "keys", "at"))
        key_type, made, compare = self._key_list(items, vec_type, keys)
        size = f"{vec_type}_size({items})"
        read = _element_read(vec_type, f"{vec_type}_at({items}, (ptrdiff_t){at})")
        # The list may be a temporary, or lose the element later in the statement.
        read = f"mgen_str_copy({read})" if element == "char*" else self._hold_for_statement(element, read)
        chosen = (
            f"({{ {vec_type}* {items} = {_address(code)}; "
            f"{self._check_several(func_name, call, element, size)}if ({size} == 0) mgen_throw(MGEN_ERROR_VALUE, "
            f'"{func_name}() iterable argument is empty"); {key_type}* {held} = {_address(made)}; '
            f"size_t {at} = multigen_best_key({held}->data, (size_t){size}, sizeof *{held}->data, "
            f"{compare}, {'true' if func_name == 'max' else 'false'}); {_stored(read, element)}; }})"
        )
        return f"(*{chosen})" if _is_container_type(element) else chosen

    def _keyed_sort(self, items: str, vec_type: str, keys: ast.ListComp, call: ast.Call) -> tuple[str, str]:
        """Return C that binds reverse=, and C that sorts the list `items` points to by its keys."""
        reverse, held = self._generate_temp_var_name("reverse"), self._generate_temp_var_name("keys")
        bind = f"bool {reverse} = {self._reverse_flag(call)};"
        key_type, code, compare = self._key_list(items, vec_type, keys)
        return bind, (
            f"{key_type}* {held} = {_address(code)}; "
            f"multigen_sort_by_key({items}->data, (size_t){vec_type}_size({items}), sizeof *{items}->data, "
            f"{held}->data, sizeof *{held}->data, {compare}, {reverse});"
        )

    def _comparator(self, vec_type: str) -> str:
        """Return the C function that orders two elements of a list."""
        element = _ELEMENT_OF_CONTAINER[vec_type]
        if self._is_instance(element):
            function = f"mgen_compare_{element[:-1]}"
            if function not in self._functions_of_class:
                after, before = (self._comes_first(element[:-1], *pair) for pair in (("y", "x"), ("x", "y")))
                read = "".join(f"{element} {n} = *({element} const*){at}; " for n, at in (("x", "a"), ("y", "b")))
                self._functions_of_class[function] = (
                    f"static int32_t {function}(const void* a, const void* b) {{\n"
                    f"    {read}\n    return {after} ? 1 : {before} ? -1 : 0;\n}}\n"
                )
            return function
        return (
            "mgen_compare_cstr" if vec_type == "vec_cstr" else f"multigen_qsort_cmp_{_ELEMENT_OF_CONTAINER[vec_type]}"
        )

    def _sort_code(self, target: str, vec_type: str, reverse: str) -> str:
        """Return a statement that sorts a list lvalue in place."""
        if vec_type not in ("vec_int", "vec_double", "vec_cstr") and not self._is_ordered_type(
            _ELEMENT_OF_CONTAINER.get(vec_type, "")
        ):
            raise UnsupportedFeatureError(
                f"Sorting a {_python_type(vec_type) or vec_type} is not supported; only list[int], list[float], "
                "list[str], or a list of instances whose class defines __lt__()"
            )
        return (
            f"multigen_stable_sort({target}.data, (size_t){vec_type}_size(&{target}), sizeof *{target}.data, "
            f"{self._comparator(vec_type)}, {reverse});"
        )

    def _sort_list(self, call: ast.Call, obj: str, vec_type: str) -> str:
        """Convert xs.sort(), with key= and reverse=."""
        if call.args:
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: sort() takes no positional arguments")
        if (keys := self._sort_keys(call)) is not None:
            items, held, end = (self._generate_temp_var_name(n) for n in ("unsorted", "held", "sorting"))
            target = self._generate_temp_var_name("list")
            reverse, sort = self._keyed_sort(items, vec_type, keys, call)
            return (
                f"({{ {vec_type}* {target} = {_address(obj)}; {reverse} {vec_type} {held} = *{target}; "
                f"*{target} = ({vec_type}){{0}}; {vec_type}* {items} = &{held}; "
                f"mgen_sorting_t {end} = {{{target}, {items}, sizeof {held}}}; MGEN_OWN({end}, mgen_sort_end); {sort} }})"
            )
        return f"({{ {self._sort_code(obj, vec_type, self._reverse_flag(call))} }})"

    def _is_set_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a set type."""
        # Check if it's a set literal
        if isinstance(expr, ast.Set):
            return True

        return self._held_type(expr).startswith("set_")

    @staticmethod
    def _set_add(set_type: str, obj: str, value: str) -> str:
        """Add to a set lvalue; set_str copies the char* into a cstr it owns."""
        return f"{set_type}_{'emplace' if set_type == 'set_str' else 'insert'}({_address(obj)}, {value})"

    def _as_set(self, node: ast.expr) -> ast.expr:
        """Return a set method's argument as a set: Python takes any iterable."""
        if _empty_call(node) or (not _is_range_call(node) and self._value_type(node).startswith("set_")):
            return node
        made = ast.SetComp(ast.Name("__mgen_item", ast.Load()), [_each("__mgen_item", node)])
        setattr(made, "shown", node)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def _copy_of(self, node: ast.expr) -> ast.expr:
        """Return `xs[:]`, or the comprehension that builds the same set or dict."""
        held = self._held_type(node)
        made: ast.expr
        if held.startswith("vec_"):
            made = ast.Subscript(node, ast.Slice(), ast.Load())
        elif held.startswith("set_"):
            made = ast.SetComp(ast.Name("__mgen_item", ast.Load()), [_each("__mgen_item", node)])
        else:
            names = ("__mgen_key", "__mgen_value")
            key, value = (ast.Name(name, ast.Load()) for name in names)
            target = ast.Tuple([ast.Name(name, ast.Store()) for name in names], ast.Store())
            items = ast.Call(ast.Attribute(node, "items", ast.Load()), [], [])
            made = ast.DictComp(key, value, [ast.comprehension(target, items, [], 0)])
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def _convert_set_method(
        self, obj: str, method_name: str, args: list[str], obj_expr: ast.expr, arg_nodes: list[ast.expr]
    ) -> str:
        """Convert set method calls to STC hset operations."""
        # Get the variable name to determine the set type
        set_type = self._held_type(obj_expr)
        if not set_type:
            raise UnsupportedFeatureError(f"{ast.unparse(obj_expr)}.{method_name}() is on a set of unknown type")

        if method_name == "add":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.add() requires exactly one argument")
            if arg_nodes:
                self._refuse_mistyped(arg_nodes[0], _literal_slots(set_type)[1] or "")
            return self._set_add(set_type, obj, args[0])

        elif method_name == "remove":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.remove() requires exactly one argument")
            # Python raises KeyError for a missing element; erase returns the count removed.
            key, held = self._generate_temp_var_name("key"), _ELEMENT_OF_CONTAINER.get(set_type, "")
            return (
                f"({{ __auto_type {key} = {args[0]}; "
                f"if ({set_type}_erase({_address(obj)}, {key}) == 0) {self._missing_key(key, held)}; }})"
            )

        elif method_name == "discard":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.discard() requires exactly one argument")
            return f"{set_type}_erase({_address(obj)}, {args[0]})"

        elif method_name == "clear":
            if args:
                raise UnsupportedFeatureError("set.clear() takes no arguments")
            return f"{set_type}_clear({_address(obj)})"

        else:
            raise UnsupportedFeatureError(f"Unsupported set method: {method_name}")

    def _combine_method(self, obj: str, method_name: str, obj_expr: ast.expr, arg_nodes: list[ast.expr]) -> str:
        """Convert a set method that takes iterables, as the operator that takes sets."""
        set_type = self._held_type(obj_expr)
        if "symmetric" in method_name or method_name in _SET_TESTS:
            if len(arg_nodes) != 1:
                raise UnsupportedFeatureError(f"set.{method_name}() requires exactly one argument")
        if method_name in _SET_OPERATIONS:
            made = obj_expr
            for node in map(self._as_set, arg_nodes):
                made = ast.copy_location(ast.BinOp(made, _SET_OPERATIONS[method_name](), node), obj_expr)
            return self._convert_expression(made if arg_nodes else self._copy_of(obj_expr))

        if method_name in _SET_UPDATES:
            steps = [self._extend(_SET_UPDATES[method_name](), obj, set_type, self._as_set(n)) for n in arg_nodes]
            return f"({{ {' '.join(f'{step};' for step in steps)} }})"

        other = self._as_set(arg_nodes[0])
        if method_name != "isdisjoint":
            op = ast.LtE() if method_name == "issubset" else ast.GtE()
            return self._convert_expression(ast.copy_location(ast.Compare(obj_expr, [op], [other]), obj_expr))
        binds: list[str] = []
        if (operands := self._set_operands([obj_expr, other], binds)) is None:
            raise UnsupportedFeatureError(f"isdisjoint() of a {_python_type(set_type)} takes elements of its type")
        a, b = operands[1]
        return f"({{ {' '.join(binds)} {self._no_element(a, b, found=True, start='true')}; }})"

    def _get_type_annotation(self, annotation: ast.expr) -> str:
        """Extract type from annotation."""
        # A C variable has one type; passing Union through emitted an unknown type name.
        is_union = isinstance(annotation, ast.BinOp) and isinstance(annotation.op, ast.BitOr)
        if is_union or (
            isinstance(annotation, ast.Subscript)
            and isinstance(annotation.value, ast.Name)
            and annotation.value.id in ("Union", "Optional")
        ):
            raise UnsupportedFeatureError(f"C backend does not support union types: {ast.unparse(annotation)}")
        if isinstance(annotation, ast.Name):
            return annotation.id
        elif isinstance(annotation, ast.Constant):
            return str(annotation.value)
        elif isinstance(annotation, ast.Subscript):
            # Handle subscripted types like list[int], list[list[int]], dict[str, int]
            return ast.unparse(annotation)
        raise UnsupportedFeatureError(f"The annotation {ast.unparse(annotation)} is not supported")

    def _infer_dict_type_from_usage(self, var_name: str) -> str | None:
        """Infer dict type by scanning forward for subscript assignments.

        For example: data[i] = i * 3 -> infer map_int_int
        """
        if not self.current_function_ast:
            return None

        # A loop target is not typed until its loop is converted, which the scan runs ahead of.
        targets = {
            loop.target.id: "int"
            for loop in ast.walk(self.current_function_ast)
            if isinstance(loop, ast.For)
            and isinstance(loop.target, ast.Name)
            and isinstance(loop.iter, ast.Call)
            and isinstance(loop.iter.func, ast.Name)
            and loop.iter.func.id == "range"
        }
        with self._scoped_types({name: c_type for name, c_type in targets.items() if self._local_type(name) is None}):
            for node in ast.walk(self.current_function_ast):
                target = None
                if isinstance(node, ast.Assign) and len(node.targets) == 1:
                    target = node.targets[0]
                elif isinstance(node, ast.AugAssign):
                    target = node.target
                if (
                    isinstance(target, ast.Subscript)
                    and isinstance(target.value, ast.Name)
                    and target.value.id == var_name
                ):
                    assert isinstance(node, (ast.Assign, ast.AugAssign))
                    key, value = self._infer_expression_type(target.slice), self._infer_expression_type(node.value)
                    if (label := _map_of(key, value)) is None:
                        raise UnsupportedFeatureError(
                            f"dict[{_python_type(key)}, {_python_type(value)}] is not supported"
                        )
                    return label
        return None

    def _uniform_type(self, exprs: list[ast.expr]) -> str | None:
        """Return the C type shared by every expression, or None if they differ."""
        types = {self._value_type(e) for e in exprs}
        return types.pop() if len(types) == 1 else None

    def _known_uniform_type(self, exprs: list[ast.expr]) -> str | None:
        """Return the C type shared by every expression, or None if they differ or one is unknown."""
        if any(kinds := [_empty_kind(e) for e in exprs]) and not all(kinds):
            # An empty container is of the type of the others.
            shared = self._known_uniform_type([e for e, kind in zip(exprs, kinds) if not kind])
            return shared if shared and all(shared.startswith(kind) for kind in kinds) else None
        if not exprs or any(self._known_type(e) is None for e in exprs):
            return None
        return self._uniform_type(exprs)

    def _infer_expression_type(self, expr: ast.expr) -> str:
        """Return an expression's C type.

        Raises:
            UnsupportedFeatureError: The type cannot be determined.
        """
        if (c_type := self._known_type(expr)) is None:
            if missing := self._class_operators.missing(expr):
                raise UnsupportedFeatureError(missing)
            raise UnsupportedFeatureError(f"cannot determine the type of {ast.unparse(expr)}")
        return c_type

    @typed_as_target
    def _known_type(self, expr: ast.expr) -> str | None:
        """Return an expression's C type, or None if it cannot be determined."""
        if isinstance(expr, ast.JoinedStr):
            return "char*"
        if isinstance(expr, (*_LITERALS, ast.Call)) and (slot := getattr(expr, "c_type", None)):
            return str(slot)
        if isinstance(expr, ast.Constant):
            if expr.value is None:
                return "NoneType"
            # Note: In Python, bool is a subclass of int, so check bool first
            if isinstance(expr.value, bool):
                return "bool"
            elif isinstance(expr.value, int):
                return "int"
            elif isinstance(expr.value, float):
                return "double"
            elif isinstance(expr.value, str):
                return "char*"
        elif isinstance(expr, (ast.Name, ast.Attribute)) and self._math_name(expr) in _MATH_CONSTANTS:
            return "double"
        elif (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Name)
            and (math_name := self._math_name(expr.func)) is not None
        ):
            return self._math_call_type(math_name)
        elif isinstance(expr, ast.Attribute) and (field_type := self._attribute_type(expr)):
            return field_type
        elif isinstance(expr, ast.Name):
            return self._local_type(expr.id)
        elif isinstance(expr, (ast.Compare, ast.BoolOp, ast.UnaryOp, ast.IfExp, ast.BinOp)) and self._is_bool_expr(
            expr
        ):
            return "bool"
        elif isinstance(expr, (ast.IfExp, ast.BoolOp)):
            return self._branch_type(expr, _branches(expr))
        elif isinstance(expr, ast.Subscript) and self._is_string_type(expr.value):
            return "char*"
        elif (
            isinstance(expr, ast.Subscript)
            and isinstance(expr.slice, ast.Slice)
            and self._held_type(expr.value).startswith("vec_")
        ):
            return self._held_type(expr.value)
        elif (
            isinstance(expr, ast.Subscript)
            and isinstance(expr.value, (ast.Name, ast.Attribute))
            and not isinstance(expr.slice, ast.Slice)
            and (element := _subscript_type(self._held_type(expr.value)))
        ):
            return element
        elif isinstance(expr, ast.Subscript) and (element := self._subscript_c_type(expr)):
            # A nested read such as m[i][j]: the branch above sees only a named container.
            return element
        elif isinstance(expr, (ast.BinOp, ast.UnaryOp)) and self._is_float_expr(expr):
            return "double"
        elif isinstance(expr, ast.BinOp) and self._is_string_type(expr):
            return "char*"
        elif (repeated := self._repeated_list(expr)) is not None:
            return self._known_type(repeated[0])
        elif isinstance(expr, ast.BinOp) and _is_container_type(
            held := self._known_type(expr.right if _empty_call(expr.left) else expr.left) or ""
        ):
            return held
        elif isinstance(expr, (ast.BinOp, ast.UnaryOp)) and self._is_int_expr(expr):
            return "int"
        elif isinstance(expr, ast.List) and not expr.elts:
            return None
        elif isinstance(expr, ast.List) and (element := self._known_uniform_type(expr.elts)):
            if vec_type := _VEC_OF_ELEMENT.get(element) or (f"vec_{element}" if _is_container_type(element) else None):
                return vec_type
            if element.endswith("*") and self._is_instance(element):
                return self._comprehension_vec_type(element)
        elif isinstance(expr, ast.Set) and (
            (element := self._known_uniform_type(expr.elts)) in _VEC_OF_ELEMENT or is_key_class(element or "")
        ):
            return self._set_type(element or "")
        elif (
            isinstance(expr, ast.Dict)
            and None not in expr.keys
            and (key := self._known_uniform_type([k for k in expr.keys if k is not None]))
            and (label := _map_of(key, self._known_uniform_type(expr.values)))
        ):
            return label
        elif isinstance(expr, ast.DictComp):
            # Same typing as the conversion, so the declared type matches the built one.
            with self._comprehension_scope(expr.generators):
                key_type = self._known_type(expr.key)
                value_type = self._known_type(expr.value)

            if key_type in ("int", "char*") or is_key_class(key_type or ""):
                return _map_of(key_type, value_type)
            return None
        elif isinstance(expr, (ast.ListComp, ast.SetComp)):
            # Same element typing as the conversion, so the declared type matches the built one.
            with self._comprehension_scope(expr.generators):
                element_type = self._known_type(expr.elt)
            if element_type is None:
                return None
            if isinstance(expr, ast.ListComp):
                return self._comprehension_vec_type(element_type)
            return self._set_type(element_type)
        elif isinstance(expr, ast.Call):
            # Check for method calls that return specific types
            if isinstance(expr.func, ast.Attribute) and expr.func.attr == "_replace":
                if self.is_row(row := self._known_type(expr.func.value) or ""):
                    return row
            if isinstance(expr.func, ast.Attribute):
                method_name = expr.func.attr
                if (math_name := self._math_name(expr.func)) is not None:
                    return self._math_call_type(math_name)
                if self._stdlib_attribute(expr.func) in _OS_PATH_PREDICATES:
                    return "bool"
                # String method calls
                if method_name == "split":
                    return "vec_cstr"
                elif method_name in ("upper", "lower", "strip", "replace", "lstrip", "rstrip"):
                    return "char*"
                elif method_name == "join" and self._is_string_type(expr.func.value):
                    return "char*"
                elif method_name in RESULTS and self._is_string_type(expr.func.value):
                    return RESULTS[method_name]
                elif method_name in ("index", "count") and self._is_list_type(expr.func.value):
                    return "int"
                elif view := self._view_type(expr):
                    return view
                elif method_name == "copy" and _is_container_type(held := self._held_type(expr.func.value)):
                    return held
                elif method_name in _SET_READERS and (held := self._held_type(expr.func.value)).startswith("set_"):
                    return held if method_name in _SET_OPERATIONS else "bool" if method_name in _SET_TESTS else "void"
                elif (
                    method_name in ("get", "setdefault")
                    and len(expr.args) in (1, 2)
                    and (types := _entry_types(self._held_type(expr.func.value)))
                    and (len(expr.args) == 2 or types[1][:-1] in self._nullable)
                ):
                    return types[1]
                elif (
                    method_name == "write"
                    and isinstance(expr.func.value, ast.Name)
                    and expr.func.value.id in self._open_files
                ):
                    return "int"
                elif self._is_string_type(expr):
                    return "char*"
                elif method_name == "pop" and (held := self._held_type(expr.func.value)):
                    element = _subscript_type(held) or held.removeprefix("vec_")
                    if element != held:
                        return element
                class_name = self._struct_of(expr.func.value)
                if class_name and f"{class_name}_{method_name}" in self.function_return_types:
                    return self.function_return_types[f"{class_name}_{method_name}"]
                if class_name and (owner := self._hierarchy.owner(class_name, method_name)):
                    returned = self._hierarchy.methods(owner)[method_name].returns  # Its prototype comes later.
                    return self._annotation_c_type(returned) if returned is not None else "void"
            # Check for function calls with known return types
            elif isinstance(expr.func, ast.Name):
                func_name = expr.func.id
                if func_name in self.function_return_types:  # It replaces a builtin of the same name.
                    return self.function_return_types[func_name]
                if func_name in ("str", "chr", "repr", REPR, CLASS_NAME):
                    return "char*"
                if func_name.startswith(IS):
                    return "bool"
                if to := cast_to(expr):
                    held = self._known_type(expr.args[0]) or ""
                    kept = func_name.startswith(DOWN) and self._hierarchy.extends(held[:-1], to)
                    return held if kept else f"{to}*"
                if func_name == UNPACK:
                    return "void"
                if func_name in (SPREAD, CHECKED):
                    return self._known_type(expr.args[3 if func_name == SPREAD else 1])
                if func_name in (MATCHES, RAN, KEYWORD, GIVEN, ABSENT):
                    return "bool"
                if func_name == REST:
                    held = self._known_type(expr.args[0]) or ""
                    if self.is_row(held):
                        held = list(self.defined_structs[held[:-1]]["attributes"].values())[expr.args[1].value]  # type: ignore[attr-defined]
                        return self._comprehension_vec_type(held)
                    return "vec_cstr" if held == "char*" else held if held.startswith("vec_") else None
                elif func_name == "int":
                    return "int"
                elif func_name == "float":
                    return "double"
                elif func_name in ("bool", "any", "all"):
                    return "bool"
                elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                    return "double"
                elif func_name == "round" and len(expr.args) == 2 and self._is_float_expr(expr.args[0]):
                    return "double"
                elif func_name == BOUND:
                    return "bool"
                elif func_name in ("len", "ord", "round", "abs", ADDRESS):
                    return "int"
                elif func_name in self.defined_structs:
                    return f"{func_name}*" if func_name in self._shared_classes else func_name
                elif func_name in ("min", "max", "sum"):
                    return self._reduction_type(func_name, self._over_a_list(expr))
                elif func_name == "sorted" and expr.args:
                    return self._list_arg(self._over_a_list(expr).args[0], "")[0] or None

        return None

    def _uses_containers(self, node: ast.AST) -> bool:
        """Check if AST uses container types."""
        for child in ast.walk(node):
            if isinstance(child, ast.Name) and child.id in ["list", "dict", "set"]:
                return True
            if isinstance(child, ast.Call):
                # Check for direct calls: list(), dict(), set()
                if isinstance(child.func, ast.Name):
                    if child.func.id in ["list", "dict", "set", "append", "extend"]:
                        return True
                # Check for method calls: numbers.append(), items.extend()
                elif isinstance(child.func, ast.Attribute):
                    if child.func.attr in [
                        "append",
                        "extend",
                        "add",
                        "remove",
                        "pop",
                        "clear",
                        "update",
                        "keys",
                        "values",
                        "items",
                    ]:
                        return True
        return False

    def _needs_containers(self) -> bool:
        """Check if container support is needed."""
        return len(self.container_variables) > 0

    def _uses_comprehensions(self, node: ast.AST) -> bool:
        """Check if the AST contains comprehensions."""
        for child in ast.walk(node):
            if isinstance(child, (ast.ListComp, ast.DictComp, ast.SetComp)):
                return True
        return False

    def _sanitize_type_name(self, type_name: str) -> str:
        """Sanitize type name for use in STC containers."""
        # Check for special types BEFORE doing character replacement
        if type_name == "char*":
            return "str"
        elif type_name == "const char*":
            return "cstr"
        # Replace special characters and keywords
        sanitized = type_name.replace("*", "ptr").replace(" ", "_")
        return sanitized

    def _generate_main_function(self) -> str:
        """Generate an empty main, matching a Python module that defines only functions."""
        return "int main(void) {\n    return 0;\n}"

    def _convert_if(self, stmt: ast.If) -> str:
        """Convert if statements."""
        self._holding = self._may_release([stmt.test])  # An elif arrives here directly.
        condition = self._truth(stmt.test)

        body = []
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                body.extend(converted.split("\n"))

        result = f"if ({condition}) {{\n"
        for line in body:
            result += f"    {line}\n"
        result += "}"

        if stmt.orelse:
            # Handle elif and else
            if len(stmt.orelse) == 1 and isinstance(stmt.orelse[0], ast.If):
                # This is an elif
                nested = self._rewritten(stmt.orelse[0])
                assert isinstance(nested, ast.If)
                elif_converted = self._convert_if(nested)
                result += " else " + elif_converted
            else:
                # This is an else
                result += " else {\n"
                for s in stmt.orelse:
                    converted = self._convert_statement(s)
                    if converted:
                        for line in converted.split("\n"):
                            result += f"    {line}\n"
                result += "}"

        return result

    def _convert_loop(self, stmt: ast.While | ast.For) -> str:
        """Convert a loop; a break that must jump over MGEN_TRY's do-while gets a label after the loop."""
        loop = _Loop(unwind=len(self._unwind), capture=self._capture_depth, has_else=bool(stmt.orelse))
        self._loops.append(loop)
        targets = (
            {n.id for n in ast.walk(stmt.target) if isinstance(n, ast.Name)} if isinstance(stmt, ast.For) else set()
        )
        scoped = targets - self._outliving_targets - self.variable_context.keys()
        try:
            code = self._convert_while(stmt) if isinstance(stmt, ast.While) else self._convert_for(stmt)
        finally:
            self._loops.pop()
        for name in scoped & self.variable_context.keys():
            # C ends the target's scope with the loop, so a later assignment declares the name again.
            if _is_container_type(c_type := self.variable_context.pop(name)):
                self._used_containers.add(c_type)
        # The else block runs when the loop ends without break.
        orelse = [converted for s in stmt.orelse if (converted := self._convert_statement(s))]
        if orelse:
            code = "\n".join([code, "{", *orelse, "}"])
        return f"{code}\n{loop.label}_break: ;" if loop.breaks else code

    def _loop_body(self, body: list[ast.stmt]) -> list[str]:
        """Convert a loop body; a continue that jumps over MGEN_TRY's do-while lands on a label at its end."""
        lines = []
        for s in body:
            converted = self._convert_statement(s)
            if converted:
                lines.extend(converted.split("\n"))
        loop = self._loops[-1]
        if loop.continues:
            # The block keeps the jump from entering the scope of a local declared after it.
            lines = ["{", *lines, f"}} {loop.label}_continue: ;"]
        return lines

    def _convert_loop_exit(self, stmt: ast.Break | ast.Continue) -> str:
        """Convert break or continue.

        Inside a try or with body, MGEN_TRY's do-while would capture a plain break or continue,
        and the frame and file must be released first, so it becomes the unwind steps and a goto.
        """
        if not self._loops:
            raise UnsupportedFeatureError(f"'{type(stmt).__name__.lower()}' outside a loop")
        loop = self._loops[-1]
        keyword = "break" if isinstance(stmt, ast.Break) else "continue"
        if self._capture_depth == loop.capture and not (keyword == "break" and loop.has_else):
            return f"{keyword};"
        if not loop.label:
            loop.label = self._generate_temp_var_name("loop")
        if keyword == "break":
            loop.breaks = True
        else:
            loop.continues = True
        pops = " ".join(reversed(self._unwind[loop.unwind :]))
        return f"{pops} goto {loop.label}_{keyword};".lstrip()

    def _convert_while(self, stmt: ast.While) -> str:
        """Convert while loop."""
        condition = self._truth(stmt.test)
        body = self._loop_body(stmt.body)
        if self._allocates.search(condition):
            body.insert(0, _RELEASE)

        result = f"while ({condition}) {{\n"
        for line in body:
            result += f"    {line}\n"
        result += "}"
        return result

    def _range_loop(self, counter: str, call: ast.Call, stored: set[str]) -> tuple[list[str], str]:
        """Return the statements to run before a range() loop and its `for (...)` header.

        Python evaluates range() once, so a bound that may change during the loop
        (a call, or a name in `stored`, as the loop's target is) is copied first. A zero step raises ValueError.
        """
        args = call.args
        if call.keywords or not 1 <= len(args) <= 3:
            raise UnsupportedFeatureError("Invalid range() arguments")
        start_node, stop_node = (None, args[0]) if len(args) == 1 else (args[0], args[1])
        step_node = args[2] if len(args) == 3 else None
        start = self._convert_expression(start_node) if start_node else "0"
        stop = self._convert_expression(stop_node)
        step = self._convert_expression(step_node) if step_node else "1"

        def changes(bound: ast.expr) -> bool:
            return not isinstance(bound, ast.Constant) and not (isinstance(bound, ast.Name) and bound.id not in stored)

        prelude: list[str] = []
        first = any(self._has_effects(n) for n in (stop_node, step_node) if n)
        # In `for n in range(n, 9)` the C counter hides the n that the start reads.
        hidden = any(isinstance(n, ast.Name) and n.id == counter for n in ast.walk(call))
        if start_node and changes(start_node) and (first or hidden):
            start_var = self._generate_temp_var_name("start")
            prelude.append(f"int {start_var} = {start};")
            start = start_var
        if changes(stop_node):
            stop_var = self._generate_temp_var_name("stop")
            prelude.append(f"int {stop_var} = {stop};")
            stop = stop_var
        if isinstance(step_node, ast.Constant) and step_node.value == 0:
            raise UnsupportedFeatureError("range() step must not be zero")
        if step_node is not None and not isinstance(step_node, ast.Constant):
            if changes(step_node):
                step_var = self._generate_temp_var_name("step")
                prelude.append(f"int {step_var} = {step};")
                step = step_var
            prelude.append(f'if ({step} == 0) MGEN_RAISE(MGEN_ERROR_VALUE, "range() arg 3 must not be zero");')
        positive_step = step_node is None or (
            isinstance(step_node, ast.Constant) and isinstance(step_node.value, int) and step_node.value > 0
        )
        condition = (
            f"{counter} < {stop}" if positive_step else f"({step}) > 0 ? {counter} < {stop} : {counter} > {stop}"
        )
        unit_step = step_node is None or (isinstance(step_node, ast.Constant) and step_node.value in (1, -1))
        if unit_step:
            return prelude, f"for (int {counter} = {start}; {condition}; {counter} += {step})"
        # The step past the last value can exceed 64 bits; Python's range ends there, so the loop does too.
        more = self._generate_temp_var_name("more")
        return prelude, (
            f"for (int {counter} = {start}, {more} = 1; {more} && ({condition}); "
            f"{more} = !__builtin_add_overflow({counter}, {step}, &{counter}))"
        )

    def _convert_for(self, stmt: ast.For) -> str:
        """Convert for loop (supports range() and container iteration)."""
        if (code := self._loop_over_held_container(stmt)) is not None:
            return code
        if isinstance(stmt.target, ast.Tuple):
            return self._convert_for_items(stmt)
        if not isinstance(stmt.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported")

        var_name = stmt.target.id

        # Handle range-based iteration
        if isinstance(stmt.iter, ast.Call) and isinstance(stmt.iter.func, ast.Name) and stmt.iter.func.id == "range":
            self.variable_context[var_name] = "int"
            body = self._loop_body(stmt.body)

            # Python ignores rebinding of the loop variable, so a body that rebinds it gets a separate counter.
            stored = {
                node.id
                for s in stmt.body
                for node in ast.walk(s)
                if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store)
            }
            separate = var_name in stored or var_name in self._outliving_targets
            counter = self._generate_temp_var_name("k") if separate else var_name
            prelude, header = self._range_loop(counter, stmt.iter, stored | {var_name})
            loop = [f"{header} {{"]
            if counter != var_name:
                loop.append(f"    {self._bind_loop_target(var_name, 'int', counter)}")
            loop.extend(f"    {line}" for line in body)
            loop.append("}")
            if not prelude:
                return "\n".join(loop)
            return "\n".join(["{", *(f"    {line}" for line in [*prelude, *loop]), "}"])

        # Handle dict.values(), dict.keys(), dict.items() iteration
        elif (
            isinstance(stmt.iter, ast.Call)
            and isinstance(stmt.iter.func, ast.Attribute)
            and stmt.iter.func.attr in ("values", "keys", "items")
            and isinstance(stmt.iter.func.value, (ast.Name, ast.Attribute))
        ):
            if stmt.iter.args or stmt.iter.keywords:
                raise UnsupportedFeatureError(f"dict.{stmt.iter.func.attr}() takes no arguments")
            if stmt.iter.func.attr == "items":
                raise UnsupportedFeatureError("dict.items() requires 2-tuple unpacking (for k, v in ...)")
            return self._dict_for_loop(stmt, stmt.iter.func.value, stmt.iter.func.attr)

        # Handle container iteration (for x in container)
        elif isinstance(stmt.iter, (ast.Name, ast.Attribute)):
            shown = ast.unparse(stmt.iter)
            container_name = self._convert_expression(stmt.iter)
            index_var = self._generate_temp_var_name("loop_idx")
            container_type = self._held_type(stmt.iter) or None
            backwards = getattr(stmt, "backwards", False)
            if (
                backwards
                and container_type not in ("char*", "const char*")
                and not (container_type or "vec_").startswith("vec_")
            ):
                raise UnsupportedFeatureError(
                    f"reversed() of the {_python_type(container_type or '')} {shown} is not supported: reverse a list"
                )
            if container_type and _entry_types(container_type):
                return self._dict_for_loop(stmt, stmt.iter, "keys")
            if container_type and container_type.startswith("set_") and not self._order_free_set_loop(stmt):
                raise UnsupportedFeatureError(
                    f"Iterating over set {shown!r} is only supported when the result does not depend on "
                    "order: CPython's set order is not reproduced"
                )
            is_str = container_type in ("char*", "const char*")
            if not is_str and (not container_type or not container_type.startswith(("vec_", "set_"))):
                raise UnsupportedFeatureError(f"Cannot iterate over {shown!r} of type {container_type or 'unknown'!r}")

            # Set loop variable type BEFORE converting body (so it's available in body statements)
            if is_str:
                self.variable_context[var_name] = "char*"
            else:
                # The check above admits only vec_ and set_ here. vec_int -> int; a cstr element is read as char*.
                assert container_type is not None
                self.variable_context[var_name] = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
            self._borrow_loop_target(var_name, stmt)
            if container_type in _CSTR_CONTAINERS and self._changes_str_container(stmt.body, container_type):
                self._owned_strs.add(var_name)

            body = self._loop_body(stmt.body)

            # Generate iteration code based on container type
            if is_str:
                # One code point per step, over the string the loop started with, as Python iterates.
                source, at = self._generate_temp_var_name("chars"), index_var
                if backwards:
                    container_name = f"multigen_str_slice_step({container_name}, false, 0, false, 0, -1)"
                rebound = (
                    backwards
                    or not isinstance(stmt.iter, ast.Name)
                    or any(
                        isinstance(n, ast.Name) and n.id == stmt.iter.id and isinstance(n.ctx, ast.Store)
                        for s in stmt.body
                        for n in ast.walk(s)
                    )
                )
                result = (
                    f"{self._declare_str(source, container_name)}\n"
                    if rebound
                    else f"const char* {source} = {container_name};\n"
                )
                self._owned_strs.add(var_name)  # Each step makes a new str.
                result += (
                    f"for (size_t {at} = 0; {source}[{at}]; {at} += multigen_str_char_width({source} + {at})) {{\n"
                )
                read = f"multigen_str_char_at({source} + {at})"
                result += f"    {self._bind_loop_target(var_name, 'char*', read)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            elif container_type and container_type.startswith("set_"):
                # STC set iteration using iterator (var_name already set above)
                # Extract element type from set_TYPE (e.g., set_int -> int)
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                before, header, iter_var = self._set_iteration(container_type, container_name)
                result = f"{before}\n{header} {{\n"
                read = _element_read(container_type, f"{iter_var}.ref")
                result += f"    {self._bind_loop_target(var_name, element_type, read)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            elif container_type and container_type.startswith("vec_"):
                # STC vector iteration (var_name already set above)
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                element = _element_read(container_type, f"{container_type}_at(&{container_name}, {index_var})")
                size = f"{container_type}_size(&{container_name})"
                result = f"for (size_t {index_var} = 0; {index_var} < {size}; {index_var}++) {{\n"
                if backwards:
                    size = f"(long long){size}"
                    result = (
                        f"for (long long {index_var} = {size} - 1; {index_var} >= 0 && {index_var} < {size}; "
                        f"{index_var}--) {{\n"
                    )
                result += f"    {self._bind_loop_target(var_name, element_type, element)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            else:
                raise UnsupportedFeatureError(f"Cannot iterate over {shown!r} of type {container_type!r}")
            return result

        else:
            raise UnsupportedFeatureError("Only for loops with range() or container iteration supported")

    def _loop_over_held_container(self, stmt: ast.For) -> str | None:
        """Give a loop its own pointer to a container, counted if the body may drop the reference it was read from."""
        if isinstance(stmt.iter, ast.List) and (c_type := self._known_type(stmt.iter)):
            name = self._generate_temp_var_name("source")  # The elements of a tuple.
            lines = self._declare_counted(c_type, name, self._convert_expression(stmt.iter))
            self.variable_context[name] = c_type
            held = copy.copy(stmt)
            held.iter = ast.copy_location(ast.Name(name, ast.Load()), stmt.iter)
            return "\n".join(["{", *lines, self._convert_for(held), "}"])
        call = stmt.iter if isinstance(stmt.iter, ast.Call) and isinstance(stmt.iter.func, ast.Attribute) else None
        view = call.func.attr if call and isinstance(call.func, ast.Attribute) else ""
        source = call.func.value if call and isinstance(call.func, ast.Attribute) else stmt.iter
        c_type = self._held_type(source)
        made = self._makes_container(source)
        if not _is_container_type(c_type) or (made and not call):
            return None
        if call and view not in _VIEW_METHODS:
            return None
        body: list[ast.AST] = [stmt.target, *stmt.body]
        stored = {n.id for s in body for n in ast.walk(s) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)}
        rebound = any(isinstance(n, ast.Name) and n.id in stored for n in ast.walk(source))
        if isinstance(source, ast.Name) and not rebound:
            return None
        name = self._generate_temp_var_name("source")
        code = self._convert_expression(source)
        if made or rebound or self._drops(body, self._releasing):
            lines = self._declare_counted(c_type, name, code)
        else:
            lines = [f"{_declare(c_type, name, code)};"]
        self.variable_context[name] = c_type
        held = copy.copy(stmt)
        iterable: ast.expr = ast.copy_location(ast.Name(name, ast.Load()), stmt.iter)
        if call:
            iterable = ast.copy_location(
                ast.Call(ast.Attribute(iterable, view, ast.Load()), call.args, call.keywords), call
            )
        held.iter = iterable
        return "\n".join(["{", *lines, self._convert_for(held), "}"])

    def _set_iteration(self, set_type: str, code: str) -> tuple[str, str, str]:
        """Return (declarations, loop header, iterator name) for a loop over a set lvalue."""
        it, size = self._generate_temp_var_name("set_iter"), self._generate_temp_var_name("size")
        xs = self._generate_temp_var_name("set")
        before = (
            f"const {set_type}* {xs} = {_address(code)}; {set_type}_iter {it} = {set_type}_begin({xs}); "
            f"const ptrdiff_t {size} = {set_type}_size({xs});"
        )
        step = f"mgen_check_set_size({set_type}_size({xs}), {size}), {set_type}_next(&{it})"
        return before, f"for (; {it}.ref; {step})", it

    def _changes_str_container(self, body: Iterable[ast.AST], c_type: str) -> bool:
        """Report whether running `body` may change a container of type `c_type`, under any name, and so free or move its text."""
        for node in (n for top in body for n in ast.walk(top)):
            if isinstance(node, ast.Subscript) and isinstance(node.ctx, ast.Store):
                changed: ast.expr = node.value
            elif isinstance(node, ast.AugAssign) and not isinstance(node.target, ast.Subscript):
                changed = node.target
            elif isinstance(node, ast.Call) and self._changes.of_call(node, self._is_string_type):
                func = node.func
                if not isinstance(func, ast.Attribute) or self._effects.is_method(func.attr):
                    return True  # A function of the module.
                changed = func.value
            else:
                continue
            # The type of a name the body has yet to declare is a guess.
            declared = all(n.id in self.variable_context for n in ast.walk(changed) if isinstance(n, ast.Name))
            if not declared or self._held_type(changed) in ("", c_type):
                return True
        return False

    def _borrow_loop_target(self, name: str, stmt: ast.For) -> None:
        """Let a for target read its container's reference to an element, if nothing can release that in the body."""
        assert self.current_function_ast is not None
        nodes = list(ast.walk(self.current_function_ast))
        targets = sum(isinstance(n, ast.For) and isinstance(n.target, ast.Name) and n.target.id == name for n in nodes)
        stores = sum(isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Store) for n in nodes)
        self._borrowed_instances.discard(name)  # Another loop's target may have the same name.
        if (
            self._is_counted(self.variable_context[name])
            and name not in self._outliving_targets
            and stores == targets
            and not self._drops(stmt.body, self._releasing)
        ):
            self._borrowed_instances.add(name)

    def _bind_loop_target(self, name: str, c_type: str, read: str) -> str:
        """Return the body line binding a for target to `read`.

        A target read after its loop lives at function scope, so the loop assigns it rather than declaring it.
        """
        if name not in self._outliving_targets:
            if self._owns_str(name):
                return self._declare_str(name, read)
            if self._is_counted(c_type) and name not in self._borrowed_instances:
                return "\n".join(self._declare_counted(c_type, name, read))
            return f"{_declare(c_type, name, read)};"
        declared = self._hoist_declared.get(name)
        func = self.current_function_ast
        if declared is None and func is not None and name in {a.arg for a in func.args.args}:
            declared = self.variable_context.get(name)
        if declared is None:
            self._declare_hoisted(name, c_type, "")
        elif declared != c_type:
            raise UnsupportedFeatureError(f"'{name}' is bound to both {declared} and {c_type}")
        self.variable_context[name] = c_type
        if self._is_counted(c_type):
            return self._replace_container(name, read)
        return self._set_str(name, read) if self._owns_str(name) else f"{name} = {read};"

    def _cannot_raise(self, expr: ast.expr) -> bool:
        """Report whether evaluating an expression can neither raise nor have effects."""
        methods: set[int] = set()
        for node in ast.walk(expr):
            if (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in SAFE_METHODS
                and self._is_string_type(node.func.value)
            ):
                methods |= {id(node), id(node.func)}
            if isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and node.func.id.startswith(TUPLE_PREFIX):
                methods.add(id(node))
            if isinstance(node, ast.Attribute) and node.attr.startswith(FIELD):
                methods.add(id(node))
            # % and // raise only on a zero divisor.
            constant_divisor = (
                isinstance(node, ast.BinOp)
                and isinstance(node.op, (ast.Mod, ast.FloorDiv))
                and isinstance(node.right, ast.Constant)
                and type(node.right.value) is int
                and node.right.value != 0
            )
            if isinstance(node, ast.BinOp) and not (isinstance(node.op, _ORDER_FREE_OPS) or constant_divisor):
                return False
            length = (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Name)
                and node.func.id == "len"
                and "len" not in self.function_return_types
            )
            if isinstance(node, ast.Attribute) and self._may_be_none(node.value):
                return False
            if not (isinstance(node, _PURE_NODES) or length or id(node) in methods):
                return False
        return True

    def _order_free_set_loop(self, stmt: ast.For) -> bool:
        """Report whether `for x in s` gives the same result in every iteration order.

        The body may hold int accumulation (`n op= e`, `n = n op e`) with + - * | & ^, adds to another set,
        pass, continue and if. Expressions read only the loop variable and names the body does not assign,
        and cannot raise, so no partial result escapes. The loop variable is unused after the loop.
        """
        if not isinstance(stmt.target, ast.Name) or not isinstance(stmt.iter, ast.Name):
            return False
        loop_var, set_name = stmt.target.id, stmt.iter.id
        assigned = {
            n.id for s in stmt.body for n in ast.walk(s) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)
        }
        func = self.current_function_ast
        if func is not None:
            inside = {id(n) for n in ast.walk(stmt)}
            if any(isinstance(n, ast.Name) and n.id == loop_var and id(n) not in inside for n in ast.walk(func)):
                return False

        def pure(expr: ast.expr) -> bool:
            nodes = list(ast.walk(expr))
            # The body may add to a set, so even len() depends on the order.
            changes = any(isinstance(n, ast.Call) or (isinstance(n, ast.Name) and n.id in assigned) for n in nodes)
            return not changes and self._cannot_raise(expr)

        def accumulator(target: ast.expr) -> bool:
            return isinstance(target, ast.Name) and self._local_type(target.id) in ("int", "long long")

        def order_free(body: list[ast.stmt]) -> bool:
            for s in body:
                if isinstance(s, (ast.Pass, ast.Continue)):
                    continue
                if isinstance(s, ast.AugAssign):
                    if not (accumulator(s.target) and isinstance(s.op, _ORDER_FREE_OPS) and pure(s.value)):
                        return False
                elif isinstance(s, ast.Assign):
                    v, target = s.value, s.targets[0]
                    if not (len(s.targets) == 1 and isinstance(target, ast.Name) and accumulator(target)):
                        return False
                    if not isinstance(v, ast.BinOp):
                        return False
                    name = target.id
                    acc_left = isinstance(v.left, ast.Name) and v.left.id == name and pure(v.right)
                    acc_right = isinstance(v.right, ast.Name) and v.right.id == name and pure(v.left)
                    commutes = not isinstance(v.op, ast.Sub)
                    if not (isinstance(v.op, _ORDER_FREE_OPS) and (acc_left or (acc_right and commutes))):
                        return False
                elif isinstance(s, ast.Expr) and isinstance(s.value, ast.Call):
                    call = s.value
                    if not (
                        isinstance(call.func, ast.Attribute)
                        and call.func.attr == "add"
                        and isinstance(call.func.value, ast.Name)
                        and call.func.value.id != set_name
                        and (self._local_type(call.func.value.id) or "").startswith("set_")
                        and len(call.args) == 1
                        and not call.keywords
                        and pure(call.args[0])
                    ):
                        return False
                elif isinstance(s, ast.If):
                    if not (pure(s.test) and order_free(s.body) and order_free(s.orelse)):
                        return False
                else:
                    return False
            return True

        return order_free(stmt.body)

    def _convert_for_items(self, stmt: ast.For) -> str:
        """Convert `for k, v in d.items()` over a dict with scalar or str keys."""
        key_var, value_var = self._items_target_names(stmt.target)
        source = self._items_dict_name(stmt.iter)
        header, key_read, value_read, key_type, value_type = self._dict_loop(source)
        reads = [(key_var, key_type, key_read), (value_var, value_type, value_read)]
        return self._loop_with_reads(stmt, self._held_type(source), header, reads)

    def _dict_for_loop(self, stmt: ast.For, dict_name: ast.expr, method: str) -> str:
        """Convert `for x in d`, `for x in d.keys()` or `for x in d.values()`."""
        if not isinstance(stmt.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported")
        header, key_read, value_read, key_type, value_type = self._dict_loop(dict_name)
        read = (stmt.target.id, key_type, key_read) if method == "keys" else (stmt.target.id, value_type, value_read)
        return self._loop_with_reads(stmt, self._held_type(dict_name), header, [read])

    def _loop_with_reads(self, stmt: ast.For, map_type: str, header: str, reads: list[tuple[str, str, str]]) -> str:
        """Emit a loop over a dict with each (name, C type, read) bound at the top of the body."""
        for name, c_type, _ in reads:
            self.variable_context[name] = c_type
            self._borrow_loop_target(name, stmt)
            if c_type == "char*" and self._changes_str_container(stmt.body, map_type):
                self._owned_strs.add(name)
        binds = [self._bind_loop_target(name, c_type, read) for name, c_type, read in reads]
        body = self._loop_body(stmt.body)

        lines = [f"{header} {{", *(f"    {bind}" for bind in binds)]
        lines += [f"    {line}" for line in body]
        return "\n".join([*lines, "}"])

    def _view_type(self, expr: ast.expr) -> str | None:
        """Return the list type `d.keys()` or `d.values()` builds, else None."""
        if not (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and expr.func.attr in ("keys", "values")
            and not expr.args
            and not expr.keywords
            and (types := _entry_types(self._held_type(expr.func.value)))
        ):
            return None
        element = types[0] if expr.func.attr == "keys" else types[1]
        return self._comprehension_vec_type(element) if self._is_counted(element) else _VEC_OF_ELEMENT.get(element)

    def _convert_dict_view(self, expr: ast.Call, dict_expr: ast.expr) -> str:
        """Convert `d.keys()` or `d.values()` used as a value to a new list, in insertion order."""
        vec_type = self._view_type(expr)
        if vec_type is None or not isinstance(expr.func, ast.Attribute):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
        self._used_containers.add(vec_type)
        header, key_read, value_read, _, _ = self._dict_loop(dict_expr)
        read = key_read if expr.func.attr == "keys" else value_read
        if vec_type in _CSTR_CONTAINERS:
            read = f"cstr_from({read})"
        read = _stored(read, _ELEMENT_OF_CONTAINER[vec_type])
        result = self._generate_temp_var_name("view")
        return _box_temp(
            vec_type, f"({{ {vec_type} {result} = {{0}}; {header} {vec_type}_push(&{result}, {read}); {result}; }})"
        )

    def _list_arg(self, arg: ast.expr, c_arg: str) -> tuple[str, str, str]:
        """Return (list type, C lvalue, declaration) for a list argument; an expression is bound to a temporary."""
        if isinstance(arg, ast.Name) or (isinstance(arg, ast.Attribute) and not self._has_effects(arg)):
            return self._held_type(arg), c_arg, ""
        vec_type = self._known_type(arg) or ""
        if not vec_type.startswith("vec_"):
            return "", c_arg, ""
        held = self._generate_temp_var_name("list")
        return vec_type, held, f"{vec_type} {held} = {c_arg}; "

    def _convert_dict_get(self, expr: ast.Call, obj: str, map_type: str, args: list[str]) -> str:
        """Convert `d.get(key, default)`; the default is evaluated whether or not the key is present, as in Python."""
        types = _entry_types(map_type)
        if types is None:
            raise UnsupportedFeatureError(f"dict.get() on a {_python_type(map_type)} is not supported")
        key_type, value_type = types
        if expr.keywords or len(expr.args) not in (1, 2):
            raise UnsupportedFeatureError("dict.get() takes a key and a default here")
        if len(expr.args) == 1 and self._is_instance(value_type) and value_type[:-1] in self._nullable:
            expr = copy.copy(expr)
            expr.args = [*expr.args, ast.copy_location(ast.Constant(None), expr)]
            args = [*args, "NULL"]
        if len(expr.args) == 1:
            hint = f"; annotate its result `{value_type[:-1]} | None`" if self._is_instance(value_type) else ""
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} returns None for a missing key, which {_article(value_type)} cannot hold; "
                f"pass a default{hint}"
            )
        self._refuse_mistyped(expr.args[0], key_type)
        self._refuse_mistyped(expr.args[1], value_type)
        simple = any(isinstance(a, (ast.Name, ast.Constant)) for a in expr.args)  # Else both may raise, in order.
        if simple and not _is_container_type(value_type) and not any(map(self._has_effects, expr.args)):
            return f"{map_type}_get_or({_address(obj)}, {args[0]}, {args[1]})"
        key, default, found = (self._generate_temp_var_name(n) for n in ("key", "default", "found"))
        key_decl = "const char*" if key_type == "char*" else key_type
        value_slot = _slot_type(value_type)
        entry = self._generate_temp_var_name("entry")
        lookup = (
            f"const {map_type}_value* {entry} = {map_type}_get({_address(obj)}, {key}); "
            f"{value_slot} const* {found} = {entry} ? &{entry}->second : NULL;"
        )
        value = (
            f"({{ {key_decl} {key} = {args[0]}; {_declare(value_type, default, args[1])}; {lookup} "
            f"{found} ? *{found} : {default}; }})"
        )
        return f"(*{value})" if _is_container_type(value_type) else value

    def _dict_read(self, map_type: str, obj: str, key_code: str) -> str:
        """Return `d[k]` as a C value, a list as an lvalue: a lookup that raises KeyError for a missing key."""
        key, found = self._generate_temp_var_name("key"), self._generate_temp_var_name("found")
        read = (
            f"({{ __auto_type {key} = {key_code}; __auto_type {found} = {map_type}_get({_address(obj)}, {key}); "
            f"if (!{found}) {self._missing_key(key, (_entry_types(map_type) or ('', ''))[0])}; {found}->second; }})"
        )
        return f"(*{read})" if _row_type(map_type) else read

    def _convert_dict_change(self, expr: ast.Call, method: str, obj: str, map_type: str, args: list[str]) -> str:
        """Convert d.pop(k[, default]), d.setdefault(k, v), d.update(other), d.clear(), or `del d[k]`."""
        types = _entry_types(map_type)
        takes = {"pop": (1, 2), "setdefault": (2,), "update": (1,), "clear": (0,)}[method]
        if types is None or expr.keywords or len(args) not in takes:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
        key_type, value_type = types
        ref, insert = _address(obj), f"{map_type}_insert_or_assign"
        if method == "clear":
            return f"{map_type}_clear({ref})"
        if method == "update":
            other = expr.args[0]
            if self._value_type(other) != map_type:
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: update() takes a dict of the same type")
            header, key_read, value_read = self._map_iteration(map_type, args[0])
            return f"({{ {header} {insert}({ref}, {key_read}, {_stored(value_read, value_type)}); }})"
        self._refuse_mistyped(expr.args[0], key_type)
        for given in expr.args[1:]:
            self._refuse_mistyped(given, value_type)
        key, default, found, result = (self._generate_temp_var_name(n) for n in ("key", "default", "found", "value"))
        key_decl = "const char*" if key_type == "char*" else key_type
        steps = [f"{key_decl} {key} = {args[0]};"]
        if len(args) == 2:
            steps.append(f"{_declare(value_type, default, args[1])};")
        steps.append(f"__auto_type {found} = {map_type}_get({ref}, {key});")
        keep = ""
        if method == "pop" and self._is_counted(value_type):
            keep = "mgen_box_retain" if _is_container_type(value_type) else "mgen_retain"
        slot = _slot_type(value_type)
        read = f"{found}->second"
        if method == "pop" and value_type == "char*":
            read = f"mgen_str_copy({read})"  # The entry's text goes with it.
        if method == "setdefault":
            steps.append(f"{slot} {result} = {found} ? {read} : {default};")
            steps.append(f"if (!{found}) {insert}({ref}, {key}, {default});")
        elif len(args) == 2:
            steps.append(f"{slot} {result} = {keep}({found} ? {read} : {default});")
            steps.append(f"if ({found}) {map_type}_erase({ref}, {key});")
        else:
            steps.append(f"if (!{found}) {self._missing_key(key, key_type)}; {slot} {result} = {keep}({read});")
            steps.append(f"{map_type}_erase({ref}, {key});")
        value = f"({{ {' '.join(steps)} {result}; }})"
        return f"(*{value})" if method == "setdefault" and _is_container_type(value_type) else value

    def _dict_loop(self, node: ast.expr) -> tuple[str, str, str, str, str]:
        """Return (header, key read, value read, key type, value type) for a loop over a dict in insertion order."""
        map_type = self._held_type(node)
        types = _entry_types(map_type)
        if types is None:
            raise UnsupportedFeatureError(
                f"Cannot iterate over dict {ast.unparse(node)!r} of type {map_type or 'unknown'!r}"
            )
        return *self._map_iteration(map_type, self._convert_expression(node)), *types

    def _map_iteration(self, map_type: str, value: str) -> tuple[str, str, str]:
        """Return (header, key read, value read) for a loop in insertion order over the map lvalue `value`."""
        it = self._generate_temp_var_name("iter")
        header = f"for ({map_type}_iter {it} = {map_type}_begin({_address(value)}); {it}.ref; {map_type}_next(&{it}))"
        value_read = f"{it}.ref->second"
        return header, f"{it}.ref->first", f"(*{value_read})" if _row_type(map_type) else value_read

    def _items_dict_name(self, iter_node: ast.expr) -> ast.expr:
        """Return the dict in `name.items()` or `obj.field.items()`, or raise."""
        if not (
            isinstance(iter_node, ast.Call)
            and isinstance(iter_node.func, ast.Attribute)
            and iter_node.func.attr == "items"
            and isinstance(iter_node.func.value, (ast.Name, ast.Attribute))
            and not iter_node.args
            and not iter_node.keywords
        ):
            raise UnsupportedFeatureError("Only simple loop variables, or two names over name.items(), supported")
        return iter_node.func.value

    def _items_target_names(self, target: ast.expr) -> tuple[str, str]:
        """Return the two distinct names in a `k, v` unpacking target, or raise."""
        if (
            not isinstance(target, ast.Tuple)
            or len(target.elts) != 2
            or not all(isinstance(e, ast.Name) for e in target.elts)
        ):
            raise UnsupportedFeatureError("Tuple unpacking only supported as two plain names (k, v)")
        names = [e.id for e in target.elts if isinstance(e, ast.Name)]
        if names[0] == names[1]:
            raise UnsupportedFeatureError("Tuple unpacking requires two distinct names")
        return names[0], names[1]

    @contextmanager
    def _scoped_types(self, types: dict[str, str]) -> Iterator[None]:
        """Set variable types for a comprehension's duration, then restore the previous entries."""
        saved = {name: self.variable_context.get(name) for name in types}
        self.variable_context.update(types)
        borrowed, self._borrowed_targets = self._borrowed_targets, self._borrowed_targets | set(types)
        try:
            yield
        finally:
            self._borrowed_targets = borrowed
            for name, prev in saved.items():
                if prev is None:
                    self.variable_context.pop(name, None)
                else:
                    self.variable_context[name] = prev

    def _convert_expression_statement(self, stmt: ast.Expr) -> str:
        """Convert expression statement."""
        # Check if this is a docstring (string literal as standalone statement)
        if isinstance(stmt.value, ast.Constant) and isinstance(stmt.value.value, str):
            return _c_comment(stmt.value.value)

        expr = self._convert_expression(stmt.value)
        if made := self._made_instance(expr):
            return f"mgen_release({made});"
        if made := _made_box(expr):
            return f"mgen_box_release({made});"
        return f"{expr};"

    def _convert_assert(self, stmt: ast.Assert) -> str:
        """Convert `assert x, m` as `if not x: raise AssertionError(m)`; C's assert() would lose buffered output."""
        test = self._truth(stmt.test)
        error = ast.Call(ast.Name("AssertionError", ast.Load()), [stmt.msg] if stmt.msg else [], [])
        failed = ast.fix_missing_locations(ast.copy_location(ast.Raise(error, None), stmt))
        return f"if (!({test})) {{ {self._convert_statement(failed)} }}"

    def _convert_try(self, stmt: ast.Try) -> str:
        """Convert Python try/except to C using setjmp/longjmp macros.

        Uses the MGEN_TRY/MGEN_CATCH/MGEN_END_TRY macros from the runtime.

        Example:
            try:
                x = 1 // 0
            except ZeroDivisionError:
                return 0

            Becomes:
            MGEN_TRY {
                x = 1 / 0;
            } MGEN_CATCH(MGEN_ERROR_VALUE) {
                return 0;
            } MGEN_END_TRY;
        """
        if number := finally_number(stmt):
            return self._convert_finally(stmt, number)
        lines: list[str] = []
        # `else` runs after the frame is gone, so the handlers do not catch its exceptions.
        # volatile: the flag is written after setjmp and read after a possible longjmp.
        ran = self._generate_temp_var_name("try_ok") if stmt.orelse else None
        if ran:
            lines.append(f"volatile int {ran} = 0;")

        # Start the try block
        lines.append("MGEN_TRY {")

        # Convert try body. A return in here leaves this frame; a handler runs without it.
        self._unwind.append("mgen_try_pop();")
        for s in stmt.body:
            body_line = self._convert_statement(s)
            if body_line:
                lines.append(f"    {body_line}")
        self._unwind.pop()
        if ran:
            lines.append(f"    {ran} = 1;")

        # Convert exception handlers
        for handler in stmt.handlers:
            is_exception = isinstance(handler.type, ast.Name) and handler.type.id == "Exception"
            names = (
                [e.id for e in handler.type.elts if isinstance(e, ast.Name)]
                if isinstance(handler.type, ast.Tuple)
                else []
            )
            wanted = names or ([ast.unparse(handler.type)] if handler.type else [])
            if own := {c for n in wanted for c in self._exceptions.caught_by(n)} - set(wanted):
                names = [*wanted, *sorted(own)]
            subclasses = {"OSError": ["FileNotFoundError", "PermissionError"], "NameError": ["UnboundLocalError"]}
            subclasses["RuntimeError"] = ["RecursionError", *(["NotImplementedError"] if self._not_implemented else [])]
            for below in [n for w in wanted for n in subclasses.get(w, [])]:
                names = sorted({*(names or wanted), below, *self._exceptions.caught_by(below)})
            if self._exits and (is_exception or "Exception" in names) and EXIT not in names:
                lines.append("} MGEN_CATCH_IF(mgen_current_exception_type() != MGEN_ERROR_EXIT) {")
            elif handler.type is None or is_exception or "Exception" in names:
                # Every other exception this runtime raises derives from Exception.
                lines.append("} MGEN_CATCH_ALL {")
            elif names:
                tests = " || ".join(
                    f"mgen_current_exception_type() == {self.exception_map.get(n, 'MGEN_ERROR_GENERIC')}" for n in names
                )
                lines.append(f"}} MGEN_CATCH_IF({tests}) {{")
            else:
                # Specific exception type
                exc_type = handler.type.id if isinstance(handler.type, ast.Name) else "Exception"
                c_exc_type = self.exception_map.get(exc_type, "MGEN_ERROR_GENERIC")
                lines.append(f"}} MGEN_CATCH({c_exc_type}) {{")

            caught = self._generate_temp_var_name("caught")
            lines.append(f"    mgen_caught_t {caught} = mgen_catch_current();")
            lines.append(f"    MGEN_OWN({caught}, mgen_caught_drop);")
            if handler.name:
                self._refuse_exception_uses(handler)
                self._caught_names[handler.name] = caught
                self.variable_context[handler.name] = "char*"

            self._handlers.append(caught)
            try:
                for s in handler.body:
                    body_line = self._convert_statement(s)
                    if body_line:
                        lines.append(f"    {body_line}")
            finally:
                self._handlers.pop()
                if handler.name:
                    del self._caught_names[handler.name], self.variable_context[handler.name]

        lines.append("} MGEN_END_TRY;")
        if ran:
            lines.append(f"if ({ran}) {{")
            for s in stmt.orelse:
                body_line = self._convert_statement(s)
                if body_line:
                    lines.append(f"    {body_line}")
            lines.append("}")

        return "\n".join(lines)

    def _convert_finally(self, stmt: ast.Try, number: int) -> str:
        """Convert a try whose finally block rewrite_finally() prepared: its frame catches everything."""
        inner: list[ast.stmt] = [*stmt.body]
        if stmt.handlers:
            inner = [ast.copy_location(ast.Try(stmt.body, stmt.handlers, stmt.orelse, []), stmt)]
        self._finally[number] = len(self._unwind)
        self._unwind.append("mgen_try_pop();")
        body = [code for s in inner if (code := self._convert_statement(s))]
        self._unwind.pop()
        pending = f"mgen_pending_{number}"
        lines = [
            f"mgen_caught_t {pending} = {{0}};",
            f"MGEN_OWN({pending}, mgen_caught_drop);",
            "MGEN_TRY {",
            *(f"    {code}" for code in body),
            "} MGEN_CATCH_ALL {",
            f"    {pending} = mgen_catch_current();",
            f"    {LEFT}{number} = {RAISES};",
            "} MGEN_END_TRY;",
        ]
        if any(isinstance(n, Leave) and n.number == number for n in ast.walk(stmt)):
            lines.append(f"mgen_finally_{number}: ;")
        lines += [code for s in stmt.finalbody if (code := self._convert_statement(s))]
        return "\n".join(lines)

    def _refuse_exception_uses(self, handler: ast.ExceptHandler) -> None:
        """Refuse uses of `except X as e`'s name other than its text, and a second meaning of the name."""
        assert self.current_function_ast is not None
        name = handler.name or ""
        nodes = list(ast.walk(self.current_function_ast))
        inside = {id(n) for h in nodes if isinstance(h, ast.ExceptHandler) and h.name == name for n in ast.walk(h)}
        other = any(
            (isinstance(n, ast.arg) and n.arg == name)
            or (isinstance(n, ast.Name) and n.id == name and (id(n) not in inside or not isinstance(n.ctx, ast.Load)))
            for n in nodes
        ) or any(isinstance(n, ast.ExceptHandler) and n.name == name for s in handler.body for n in ast.walk(s))
        if other:
            # Python unbinds the name when the handler ends.
            raise UnsupportedFeatureError(f"'{name}' names a caught exception and something else; use another name")
        text_uses = {
            id(n)
            for node in nodes
            for n in (
                node.args
                if isinstance(node, ast.Call)
                and isinstance(node.func, ast.Name)
                and (node.func.id == "print" or (node.func.id == "str" and len(node.args) == 1))
                else [node.value]
                if isinstance(node, ast.FormattedValue) and node.format_spec is None
                else []
            )
        }
        for use in nodes:
            if isinstance(use, ast.Name) and use.id == name and id(use) not in text_uses:
                raise UnsupportedFeatureError(
                    f"a caught exception can only be read as text here: print({name}), str({name}) or an f-string",
                    SourceLocation.from_ast_node(use),
                )

    def _convert_raise(self, stmt: ast.Raise) -> str:
        """Convert Python raise to C exception throw.

        Example:
            raise ValueError("message")  ->  MGEN_RAISE(MGEN_ERROR_VALUE, "message");
            raise  (bare raise)          ->  mgen_rethrow();
        """
        if stmt.exc is None:
            # Python re-raises the exception its innermost enclosing handler caught.
            if not self._handlers:
                raise UnsupportedFeatureError("bare raise outside an except block is not supported")
            caught = self._handlers[-1]
            return f"mgen_raise_again(&{caught});"

        if isinstance(stmt.exc, ast.Name) and stmt.exc.id == "NotImplementedError":
            return 'MGEN_RAISE(MGEN_ERROR_NOT_IMPLEMENTED, "");'
        if isinstance(stmt.exc, ast.Call) and isinstance(stmt.exc.func, ast.Name):
            exc_type = stmt.exc.func.id
            if exc_type.startswith(RAISE):
                return self._raise_object(exc_type[len(RAISE) :], stmt.exc.args[0])
            if exc_type in self._exceptions.codes and self._exceptions.builtin(exc_type) == "KeyError":
                shown_as_repr = True
            else:
                shown_as_repr = exc_type == "KeyError"
            if exc_type == EXIT:
                return self._convert_exit(stmt.exc.args)
            c_exc_type = self.exception_map.get(exc_type, "MGEN_ERROR_GENERIC")

            if len(stmt.exc.args) > 1 or stmt.exc.keywords:
                raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: an exception takes one argument here")
            if stmt.exc.args:
                # Exception with message
                arg = stmt.exc.args[0]
                msg_expr = self._to_c_string_expr(self._convert_expression(arg), arg)
                if shown_as_repr and self._is_string_type(arg):
                    # str() of a KeyError is the repr of its argument.
                    sb = self._generate_temp_var_name("sb")
                    msg_expr = (
                        f"({{ multigen_sb_t {sb} = {{0}}; multigen_sb_str_repr(&{sb}, {msg_expr}); "
                        f"multigen_sb_finish(&{sb}); }})"
                    )
                raised = "mgen_throw" if getattr(stmt, "varies", False) else "MGEN_RAISE"
                return f"{raised}({c_exc_type}, {msg_expr});"
            else:
                # Exception without message
                return f'MGEN_RAISE({c_exc_type}, "");\n'

        # Fallback for other raise patterns
        raise UnsupportedFeatureError(f"{ast.unparse(stmt)} is not supported: raise needs an exception call")

    def _convert_exit(self, args: list[ast.expr]) -> str:
        """Convert `raise SystemExit(x)`, for which sys.exit(x) also stands."""
        if not args or ast.unparse(args[0]) == "None":
            return f'mgen_exit_text("{"None" if args else ""}", 0);'
        code, kind = self._convert_expression(args[0]), self._known_type(args[0])
        if kind == "void":
            return f'{code}; mgen_exit_text("", 0);'
        if kind in ("int", "bool"):
            return f"mgen_exit_status({code}, {int(kind == 'bool')});"
        if kind == "char*":
            return f"mgen_exit_text({code}, 1);"
        raise UnsupportedFeatureError(
            f"exit with {ast.unparse(args[0])} is not supported: use an int, bool, str or None"
        )

    def _raise_object(self, name: str, held: ast.expr) -> str:
        """Raise the exception instance that a local holds, with its text."""
        text: ast.expr = ast.Attribute(held, TEXT_FIELD, ast.Load())
        if self._special(name, "__str__", exact=True):
            text = ast.Call(ast.Attribute(held, "__str__", ast.Load()), [], [])
        text = ast.fix_missing_locations(ast.copy_location(text, held))
        code, instance = self.exception_map[name], self._convert_expression(held)
        return f"mgen_raise_object({code}, {self._convert_expression(text)}, {instance});"

    # Text modes, mapped to fopen. '+' (read and write) and binary modes are refused.
    _OPEN_MODES = {"r": "r", "w": "w", "a": "a", "x": "wx"}

    def _convert_with(self, stmt: ast.With) -> str:
        """Convert `with open(...) as f` to fopen, closing the file on every exit as Python does."""
        if len(stmt.items) != 1:
            raise UnsupportedFeatureError("with statements with more than one item are not supported")
        item = stmt.items[0]
        context_expr = item.context_expr
        if not (
            isinstance(context_expr, ast.Call)
            and isinstance(context_expr.func, ast.Name)
            and context_expr.func.id == "open"
        ):
            raise UnsupportedFeatureError("with is only supported for open()")
        if not isinstance(item.optional_vars, ast.Name):
            raise UnsupportedFeatureError("with open() must bind the file to a name")
        var_name = item.optional_vars.id
        mode = self._open_mode(context_expr)
        filename = self._convert_expression(context_expr.args[0])

        lines = ["{", f'FILE* {var_name} = multigen_file_open({filename}, "{self._OPEN_MODES[mode]}");', "MGEN_TRY {"]
        outer = self._open_files
        self._open_files = outer | {var_name: mode}
        self._unwind += [f"multigen_file_close({var_name});", "mgen_try_pop();"]
        self._capture_depth += 1
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                lines.append(f"    {converted}")
        self._capture_depth -= 1
        del self._unwind[-2:]
        self._open_files = outer
        self._closed_files.add(var_name)
        # An exception closes the file, then propagates. A close error there would mask it, so it is ignored.
        lines.append(f"}} MGEN_CATCH_ALL {{\n    fclose({var_name});\n    mgen_rethrow();\n}} MGEN_END_TRY;")
        lines.append(f"multigen_file_close({var_name});")
        lines.append("}")
        return "\n".join(lines)

    def _open_mode(self, call: ast.Call) -> str:
        """Return the open() mode as one of _OPEN_MODES, refusing what fopen cannot honour."""
        mode_node: ast.expr | None = call.args[1] if len(call.args) > 1 else None
        if len(call.args) not in (1, 2):
            raise UnsupportedFeatureError("open() takes a file name and an optional mode")
        for kw in call.keywords:
            if kw.arg == "mode" and mode_node is None:
                mode_node = kw.value
            elif (
                kw.arg == "encoding"
                and isinstance(kw.value, ast.Constant)
                and str(kw.value.value).lower().replace("_", "-") in ("utf-8", "utf8")
            ):
                continue  # Bytes pass through unchanged, so UTF-8 is what C reads and writes.
            else:
                raise UnsupportedFeatureError(f"open() argument {kw.arg}= is not supported")
        if mode_node is None:
            return "r"
        if not (isinstance(mode_node, ast.Constant) and isinstance(mode_node.value, str)):
            raise UnsupportedFeatureError("open() mode must be a string literal")
        mode = mode_node.value.replace("t", "", 1)
        if mode not in self._OPEN_MODES:
            raise UnsupportedFeatureError(f"open() mode '{mode_node.value}' is not supported: use r, w, a or x")
        return mode

    def _convert_file_method(self, name: str, method: str, call: ast.Call) -> str:
        """Convert a method call on a file opened by with."""
        mode = self._open_files[name]
        if call.keywords:
            raise UnsupportedFeatureError(f"Keyword arguments to {name}.{method}() are not supported")
        if method == "write":
            if mode == "r":
                raise UnsupportedFeatureError(f"{name}.write(): the file is opened for reading")
            if len(call.args) != 1 or not self._is_string_type(call.args[0]):
                raise UnsupportedFeatureError(f"{name}.write() takes one str argument")
            return f"multigen_file_write({name}, {self._convert_expression(call.args[0])})"
        if method in ("read", "readline"):
            if mode != "r":
                raise UnsupportedFeatureError(f"{name}.{method}(): the file is opened for writing")
            if call.args:
                raise UnsupportedFeatureError(f"{name}.{method}() with a size is not supported")
            return f"multigen_file_{method}({name})"
        if method == "flush" and not call.args:
            return f"(void)fflush({name})"
        raise UnsupportedFeatureError(f"File method {method}() is not supported")

    def _stdlib_attribute(self, expr: ast.expr) -> str | None:
        """Return the dotted name of an attribute of a standard-library module other than math, else None."""
        parts: list[str] = []
        node = expr
        while isinstance(node, ast.Attribute):
            parts.append(node.attr)
            node = node.value
        if not parts or not isinstance(node, ast.Name) or node.id not in self._stdlib_modules:
            return None
        return ".".join([node.id, *reversed(parts)])

    def _convert_stdlib_call(self, dotted: str, expr: ast.Call) -> str:
        """Convert a call to os.path.exists/isfile/isdir; refuse every other module function."""
        predicate = dotted.rsplit(".", 1)[-1]
        removes = dotted in ("os.remove", "os.unlink")
        if (dotted not in _OS_PATH_PREDICATES and not removes) or len(expr.args) != 1 or expr.keywords:
            raise UnsupportedFeatureError(f"{dotted}() is not supported")
        if not self._is_string_type(expr.args[0]):
            raise UnsupportedFeatureError(f"{dotted}() takes a str here")
        self.includes_needed.add('#include "multigen_file_ops.h"')
        if removes:
            return f"multigen_file_remove({self._convert_expression(expr.args[0])})"
        return f"(multigen_{predicate}({self._convert_expression(expr.args[0])}) != 0)"

    def _convert_attribute(self, expr: ast.Attribute) -> str:
        """Convert attribute access."""
        math_name = self._math_name(expr)
        if math_name:
            return self._math_constant(math_name)
        if (dotted := self._stdlib_attribute(expr)) is not None:
            raise UnsupportedFeatureError(f"{dotted} is not supported")
        obj = self._convert_expression(expr.value)
        if expr.attr.startswith(FIELD) or hasattr(expr, "by_position"):
            if (failure := getattr(expr, "failure", None)) is not None and self._may_be_none(expr.value):
                obj = f"MGEN_SOME_OR({obj}, {failure})"
            member = f"({obj})->{expr.attr}" if obj.startswith("*") else f"{obj}->{expr.attr}"
        elif (failure := getattr(expr, "failure", None)) is not None and expr.attr == "value":
            # A member of an Enum read as its int or str.
            obj = f"MGEN_SOME_OR({obj}, {failure})" if self._may_be_none(expr.value) else obj
            member = f"({obj})->value" if obj.startswith("*") else f"{obj}->value"
        elif expr.attr == VALUE:
            if (failure := getattr(expr, "failure", None)) is not None:
                obj = f"MGEN_SOME_OR({obj}, {failure})"
            member = f"{obj}->{VALUE}"
        else:
            member = self._member(expr.value, obj, expr.attr)
        return f"(*{member})" if _is_container_type(self._attribute_type(expr) or "") else member

    def _convert_subscript(self, expr: ast.Subscript) -> str:
        """Convert subscript access (including nested like a[i][j]) and slicing."""
        if isinstance(expr.value, ast.Tuple):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} indexes a literal; bind the literal to a name first")
        # Check if this is a slice operation (e.g., list[1:3])
        if isinstance(expr.slice, ast.Slice):
            return self._convert_slice(expr)
        index_type = (_entry_types(self._held_type(expr.value)) or ("int",))[0]
        if not (index_type == "int" and self._is_bool_expr(expr.slice)):
            self._refuse_mistyped(expr.slice, index_type)
        # C indexing yields a char, where Python yields a one-character str.
        if self._is_string_type(expr.value):
            self.includes_needed.add('#include "multigen_string_ops.h"')
            index_code = self._convert_expression(expr.slice)
            text = self._convert_expression(expr.value)
            if known := self._text_description(expr.value, text):
                return f"(char*)mgen_text_index({known}, {text}, {index_code})"
            return f"(char*)multigen_str_index({text}, {index_code})"

        # Handle both Python 3.8 (with ast.Index) and Python 3.9+ (without ast.Index)
        if hasattr(ast, "Index") and isinstance(expr.slice, ast.Index):  # Python < 3.9
            index = self._convert_expression(expr.slice.value)  # type: ignore
        else:  # Python >= 3.9
            index = self._convert_expression(expr.slice)

        # A nested subscript a[i][j]: a[i] is an lvalue of the inner vec type, read through a pointer once.
        if isinstance(expr.value, (ast.Subscript, ast.Call)) and (inner_type := self._held_type(expr.value)).startswith(
            ("vec_", "map_")
        ):
            inner = self._convert_expression(expr.value)
            if inner_type.startswith("map_"):
                return self._dict_read(inner_type, inner, index)
            row = self._generate_temp_var_name("row")
            at = f"{inner_type}_at({row}, multigen_index({index}, {inner_type}_size({row})))"
            bind = f"{inner_type}* {row} = {_address(inner)};"
            if _vec_row(inner_type):
                return f"(*({{ {bind} *{at}; }}))"
            return f"({{ {bind} {_element_read(inner_type, at)}; }})"

        # Convert object expression
        obj = self._convert_expression(expr.value)

        # Check if this is an STC container access
        if isinstance(expr.value, (ast.Name, ast.Attribute)):
            c_type = self._held_type(expr.value)

            if c_type:
                # An element of a nested list is a list too: an lvalue, so methods can grow it in place.
                if c_type.startswith("vec_"):
                    return _element_read(c_type, f"{c_type}_at(&{obj}, multigen_index({index}, {c_type}_size(&{obj})))")
                if c_type.startswith("map_"):
                    return self._dict_read(c_type, obj, index)

        # C's [] on a container struct does not compile, and on a pointer reads unchecked memory.
        raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported: index a list, dict or str")

    def _last_key(self, expr: ast.Subscript) -> str:
        """Convert the key that popitem() removes."""
        made = expr.value
        assert isinstance(made, (ast.ListComp, ast.Call))
        source = made.generators[0].iter if isinstance(made, ast.ListComp) else made.args[0]
        map_type = self._held_type(source)
        if not map_type.startswith("map_"):
            raise UnsupportedFeatureError(f"{ast.unparse(source)}.popitem() is only supported on a dict")
        key_type = (_entry_types(map_type) or ("",))[0]
        read = f"{map_type}_last({_address(self._convert_expression(source))})->first"
        return f"mgen_str_copy({read})" if key_type == "char*" else self._hold_for_statement(key_type, read)

    def _convert_slice(self, expr: ast.Subscript) -> str:
        """Convert slice operation to C code.

        Examples:
            list[1:3] → creates new vec with elements [1, 2]
            list[1:] → creates new vec from index 1 to end
            list[:2] → creates new vec from start to index 2
            list[::2] → creates new vec with every 2nd element (step)

        Args:
            expr: ast.Subscript with ast.Slice as slice

        Returns:
            C expression that creates a new vector with sliced elements
        """
        slice_obj = expr.slice
        assert isinstance(slice_obj, ast.Slice), "Expected ast.Slice"

        # Get container name and type
        obj = self._convert_expression(expr.value)

        # Determine container type
        c_type = self._held_type(expr.value)
        if not c_type and self._is_string_type(expr.value):
            c_type = "char*"
        for part in (slice_obj.lower, slice_obj.upper, slice_obj.step):
            if part is not None and (self._is_float_expr(part) or self._is_string_type(part)):
                raise UnsupportedFeatureError("Slice bounds and steps must be int")

        def bound(node: ast.expr | None) -> str:
            # An omitted bound depends on the step's sign, so the runtime resolves it.
            return f"true, {self._convert_expression(node)}" if node is not None else "false, 0"

        step = self._convert_expression(slice_obj.step) if slice_obj.step is not None else "1"
        lo_hi = f"{bound(slice_obj.lower)}, {bound(slice_obj.upper)}"

        if c_type in ("char*", "const char*"):
            if slice_obj.step is not None:
                return f"multigen_str_slice_step({obj}, {lo_hi}, {step})"
            start = self._convert_expression(slice_obj.lower) if slice_obj.lower else "0"
            stop = self._convert_expression(slice_obj.upper) if slice_obj.upper else "LLONG_MAX"
            if known := self._text_description(expr.value, obj):
                return f"mgen_text_slice({known}, {obj}, {start}, {stop})"
            return f"multigen_str_slice({obj}, {start}, {stop})"

        if not c_type or not c_type.startswith("vec_"):
            if (shown := getattr(expr, "shown", None)) is not None:
                raise UnsupportedFeatureError(f"{ast.unparse(shown)} is only supported on a list, a str or a range")
            raise UnsupportedFeatureError(f"Slicing only supported for vec_* containers and strings, got {c_type}")

        slice_var = self._generate_temp_var_name("slice")
        element = f"*{c_type}_at(&{obj}, __mgen_first + __mgen_k * __mgen_step)"
        if c_type in _CSTR_CONTAINERS:
            element = f"cstr_clone({element})"  # A shallow copy shares the heap buffer a store rewrites.
        return _box_temp(
            c_type,
            f"""({{
        {c_type} {slice_var} = {{0}};
        long long __mgen_step = {step}, __mgen_first;
        long long __mgen_count = multigen_slice_adjust((long long){c_type}_size(&{obj}), {lo_hi}, __mgen_step, &__mgen_first);
        for (long long __mgen_k = 0; __mgen_k < __mgen_count; __mgen_k++) {{
            {c_type}_push(&{slice_var}, {element});
        }}
        {slice_var};
    }})""",
        )

    def _convert_f_string(self, expr: ast.JoinedStr) -> str:
        """Convert f-string to C string concatenation using multigen_string_concat.

        Example:
            f"Result: {x}" -> multigen_string_concat_int("Result: ", x)
            f"Count: {len(items)}" -> multigen_string_concat_int("Count: ", vec_int_len(&items))

        Note: This generates a call to multigen runtime functions that handle string building.
        The runtime will need to implement multigen_string_concat_* functions for different types.
        """
        # For simplicity in Phase 1, we'll generate a multi-part concatenation
        # using a helper function that takes multiple arguments

        # Count format string placeholders and collect arguments
        format_parts: list[str] = []
        args: list[str] = []
        ordered = any(self._has_effects(v.value) for v in expr.values if isinstance(v, ast.FormattedValue))

        for value in expr.values:
            if isinstance(value, ast.Constant):
                # Literal string part: escape for the C literal, then protect '%'
                # from being read as a printf directive.
                if isinstance(value.value, str):
                    format_parts.append(c_text(value.value).replace("%", "%%"))
            elif isinstance(value, ast.FormattedValue):
                self._check_percent(value)
                value = copy.copy(value)
                if value.format_spec is None:
                    value.value = self._shown(value.value)
                elif is_truncated(value) and self._is_float_expr(value.value):
                    value.value = ast.copy_location(ast.Call(ast.Name("int", ast.Load()), [value.value], []), value)
                expr_code = self._convert_expression(value.value)
                if ordered:
                    expr_code = self._keep_operand(value.value, expr_code)
                if value.format_spec is not None:
                    format_parts.append("%s")
                    args.append(self._format_with_spec(expr_code, value))
                else:
                    # Expression - add placeholder
                    format_parts.append("%s")
                    # Wrap in appropriate conversion based on type; the text is copied, so a buffer will do.
                    args.append(self._to_c_string_expr(expr_code, value.value, scratch=True))

        format_string = "".join(format_parts)

        if len(args) == 0:
            # Plain literal: no printf involved, so '%' must not stay doubled.
            return f'"{format_string.replace("%%", "%")}"'
        if len(args) == 1:
            return f'multigen_sprintf_string("{format_string}", {args[0]})'
        # C leaves the order of call arguments unspecified; Python evaluates fields left to right.
        names = [self._generate_temp_var_name("field") for _ in args]
        binds = " ".join(f"__auto_type {name} = {arg};" for name, arg in zip(names, args))
        return f'({{ {binds} multigen_sprintf_string("{format_string}", {", ".join(names)}); }})'

    def _check_percent(self, field: ast.FormattedValue) -> None:
        """Refuse `text % t` for a tuple t: Python takes its elements as the values."""
        value = field.value
        while is_lone(field) and isinstance(value, ast.Call) and called(value) in ("str", "repr", REPR):
            value = value.args[0]
        held = (self._known_type(value) or "").rstrip("*") if is_lone(field) else ""
        if held in self._tuples.elements or held in self.named_tuples:
            raise UnsupportedFeatureError(
                f"`%` with the tuple {ast.unparse(value)}: write its elements, or use an f-string"
            )

    _FORMAT_SPEC = re.compile(
        r"(?:(?P<fill>.)?(?P<align>[<>=^]))?(?P<sign>[-+ ])?(?P<alt>#)?(?P<zero>0)?(?P<width>\d+|\0)?(?P<group>[,_])?"
        r"(?:\.(?P<prec>\d+|\0))?(?P<type>[sdxXobeEfFgG%])?",
        re.S,
    )

    def _format_with_spec(self, expr_code: str, field: ast.FormattedValue) -> str:
        """Return a C expression for Python's format(value, spec)."""
        node = field.value
        assert isinstance(field.format_spec, ast.JoinedStr)
        parts = field.format_spec.values
        # A computed width or precision is a NUL in the text, and a 1 where CPython checks it.
        spec = "".join(str(p.value) if isinstance(p, ast.Constant) else "\0" for p in parts)
        shown = ast.unparse(ast.JoinedStr([field]))
        sample: str | float | int
        if self._is_string_type(node):
            kind, sample = "str", ""
        elif self._is_float_expr(node):
            kind, sample = "float", 0.0
        elif self._is_int_expr(node) or self._is_bool_expr(node):
            # With a non-empty spec, bool formats as an int.
            kind, sample = "int", 0
        else:
            held = _python_type(self._known_type(node) or "")
            raise UnsupportedFeatureError(f"{shown}: a format needs a str, int, float or bool, not {held or 'this'}")
        match = self._FORMAT_SPEC.fullmatch(spec)
        try:
            format(sample, spec.replace("\0", "1"))  # CPython decides which specs are valid for the type.
        except ValueError as e:
            raise UnsupportedFeatureError(f"Format spec ':{spec}' is invalid for {kind}: {e}") from e
        # An int is converted to a float first, as Python does.
        real = match is not None and (kind == "float" or (match["type"] or "d") in "eEfFgG%")
        if not match or (match["alt"] and real):
            raise UnsupportedFeatureError(f"The format of {shown} is not supported for {kind}")

        type_char = match["type"] if match["type"] != "s" else None
        fill = match["fill"] or ("0" if match["zero"] else " ")
        align = match["align"] or ("=" if match["zero"] and kind != "str" else "<" if kind == "str" else ">")
        type_lit = f"'{type_char}'" if type_char else "0"
        plain = match["sign"] in (None, "-") and not match["alt"] and not match["group"] and "\0" not in spec
        plain = plain and fill.isascii() and (kind == "str" or (type_char or "d") in "dxXobfeE%")
        if plain and not (kind == "float" and not type_char and match["prec"]):
            width = int(match["width"] or 0)
            prec = int(match["prec"]) if match["prec"] else -1
            if fill == "\0":
                raise UnsupportedFeatureError(f"{shown}: a NUL character cannot fill a format")
            fill = "\\'" if fill == "'" else c_text(fill)
            if kind == "str":
                return f"multigen_pyformat_str({expr_code}, '{fill}', '{align}', {width}, {prec})"
            if not real:
                cap = 72 + width
                return f"multigen_pyformat_int((long long)({expr_code}), '{fill}', '{align}', {width}, {type_lit}, (char[{cap}]){{0}}, {cap})"
            # 'f' of 1e308 has 309 integer digits.
            cap = 340 + max(prec, 0) + width
            return f"multigen_pyformat_float((double)({expr_code}), '{fill}', '{align}', {width}, {prec}, {type_lit}, (char[{cap}]){{0}}, {cap})"

        computed = [p.value for p in parts if isinstance(p, ast.FormattedValue)]
        sizes = []
        for name in ("width", "prec"):
            text = match[name]
            if text != "\0":
                sizes.append(text or "-1")
                continue
            value = computed.pop(0)
            if not self._is_int_expr(value) or self._is_bool_expr(value) or self._has_effects(value):
                raise UnsupportedFeatureError(f"{shown}: {ast.unparse(value)} must be an int without effects")
            sizes.append(f"multigen_spec_size({self._convert_expression(value)})")
        flags = [f'"{c_text(fill)}"', f"'{align}'", f"'{match['sign'] or '-'}'"]
        flags += [str(int(bool(match["alt"]))), f"'{match['group']}'" if match["group"] else "0", *sizes, type_lit]
        function, cast_to_c = ("float", "(double)") if real else (kind, "(long long)" if kind == "int" else "")
        return f"multigen_spec_{function}({cast_to_c}({expr_code}), (multigen_spec_t){{{', '.join(flags)}}})"

    def _to_c_string_expr(self, expr_code: str, node: ast.expr, scratch: bool = False) -> str:
        """Wrap an expression for string formatting in C.

        Returns an expression that can be used as a %s argument to sprintf.
        For non-strings, we need to convert them first.
        """
        if self._is_string_type(node):
            return expr_code
        if self._is_bool_expr(node):
            return f'(({expr_code}) ? "True" : "False")'
        if self._is_float_expr(node):
            # The buffer lives to the end of the enclosing block; callers that keep the result copy it.
            return f"multigen_float_repr({expr_code}, (char[32]){{0}})"
        if self._is_int_expr(node):
            if scratch:
                # A block-scoped buffer, as for floats: the caller copies the text before the block ends.
                return f"multigen_pyformat_int((long long)({expr_code}), ' ', '>', 0, 0, (char[72]){{0}}, 72)"
            self.includes_needed.add('#include "multigen_string_ops.h"')
            return f"multigen_int_to_string({expr_code})"
        if _is_container_type(_canonical_type(c_type := self._value_type(node))):
            if isinstance(node, ast.Name):
                return self._container_repr(node, c_type, expr_code)
            held = self._generate_temp_var_name("held")
            return f"({{ __auto_type {held} = {expr_code}; {self._container_repr(node, c_type, held)}; }})"
        raise UnsupportedFeatureError(f"Cannot format {ast.unparse(node)} as a string: its type is unknown")

    def _register_class(self, node: ast.ClassDef) -> None:
        """Record a class's fields in defined_structs."""
        class_name = node.name
        base = self._hierarchy.base.get(class_name)
        inherited: dict[str, str] = self.defined_structs[base]["instance_vars"] if base else {}
        if base:
            generated = [bool(self.defined_structs[base].get("is_dataclass")), self._is_dataclass(node)]
            constructed = inherited or self._hierarchy.owner(base, "__init__")
            if generated[0] != generated[1] and (generated[0] or constructed):
                raise UnsupportedFeatureError(
                    f"'{class_name}' inherits from '{base}': only one of them is a dataclass, which is not supported"
                )
        if self._is_dataclass(node) and self._has_init(node):
            raise UnsupportedFeatureError(f"'{class_name}' defines __init__; it would replace the generated one")
        if self._is_dataclass(node):
            fields = {**inherited, **self._extract_dataclass_fields(node)}
            self.defined_structs[class_name] = {
                "instance_vars": fields,
                "attributes": fields,
                "given": {f: t for f, t in fields.items() if self._field_holds(class_name, f, "init")},
                "is_dataclass": True,
            }
        else:
            fields = self._extract_instance_variables(node)
            self.defined_structs[class_name] = {
                "instance_vars": fields,
                "attributes": fields,  # For compatibility with string method detection
                "methods": [m.name for m in self._extract_methods(node)],
            }
        for field, c_type in inherited.items():
            if fields[field] != c_type:
                raise UnsupportedFeatureError(
                    f"Field '{field}' of '{class_name}' has another type than in '{base}': "
                    f"{_python_type(fields[field])}, not {_python_type(c_type)}"
                )
        for field, c_type in fields.items():
            _refuse_unsupported_map(c_type)
            known = c_type in _SCALAR_TYPES or _is_container_type(c_type) or c_type.rstrip("*") in self._module_classes
            if not known:
                raise UnsupportedFeatureError(f"Field '{field}' of '{class_name}' has the type {c_type}: not supported")
            if _is_container_type(c_type):
                # Its type is declared before the struct.
                self._used_containers.add(c_type)

    def _ordered_structs(self, struct_defs: dict[str, str]) -> list[str]:
        """Order struct definitions so a struct follows those it holds by value."""
        ordered: list[str] = []
        pending = dict(struct_defs)
        while pending:
            ready = [
                name
                for name in pending
                if self._hierarchy.base.get(name) not in pending
                and not any(t in pending for t in self.defined_structs[name]["instance_vars"].values())
            ]
            if not ready:
                raise UnsupportedFeatureError(f"Classes {', '.join(pending)} contain each other by value")
            for name in ready:
                ordered.extend([pending.pop(name), ""])
        return ordered

    def _class_prototypes(self, node: ast.ClassDef) -> list[str]:
        """Return prototypes for a class's constructor and methods, recording their return types."""
        info = self.defined_structs[node.name]
        prototypes = []
        if self._separate_init(node.name) and not info.get("is_dataclass"):
            params = [f"{_slot_type(t)} {name}" for t, name in self._constructor_params(node.name)]
            prototypes.append(f"{node.name}* {node.name}_new({', '.join(params) or 'void'});")
            self.function_return_types[f"{node.name}_new"] = f"{node.name}*"
            self._param_types[f"{node.name}_new"] = [t for t, _ in self._constructor_params(node.name)]
        elif info.get("is_dataclass"):
            fields = ", ".join(f"{_slot_type(c_type)} {name}" for name, c_type in info["given"].items())
            prototypes.append(f"{node.name}* make_{node.name}({fields or 'void'});")
        elif not self._has_init(node):
            prototypes.append(f"{node.name}* {node.name}_new(void);")
        for method in self._translated_methods(node):
            signature, return_type = self._method_signature(node.name, method)
            self.function_return_types[self._method_c_name(node.name, method)] = return_type
            c_name = self._method_c_name(node.name, method)
            self._param_types[c_name] = [t for t, _ in self._method_params(method)]
            prototypes.append(f"{signature};")
        return prototypes

    def _convert_class(self, node: ast.ClassDef) -> str:
        """Convert a class's constructor and methods; its struct is emitted by _register_class."""
        info = self.defined_structs[node.name]
        parts = []
        if info.get("is_dataclass"):
            # The generated constructor takes the fields; methods are translated as for any class.
            parts.append(self._generate_dataclass_constructor(node.name, info["given"]))
            parts.extend(self._generate_method(node.name, m) for m in self._translated_methods(node))
            return "\n\n".join(parts)
        if self._separate_init(node.name):
            parts.append(self._inherited_constructor(node.name))
        elif not self._has_init(node):
            parts.append(f"{node.name}* {node.name}_new(void) {{\n    return {self._new_instance(node.name)};\n}}")
        for method in self._translated_methods(node):
            if method.name == "__init__" and not hasattr(method, "initializes"):
                parts.append(self._generate_constructor(node.name, method))
            else:
                parts.append(self._generate_method(node.name, method))
        return "\n\n".join(parts)

    def _translated_methods(self, node: ast.ClassDef) -> list[ast.FunctionDef]:
        """Return a class's methods without the abstract ones; in a hierarchy, __init__ runs on an existing instance."""
        methods = []
        for method in self._extract_methods(node):
            if self._hierarchy.is_abstract_method(node.name, method.name):
                # Only its types are used: every call reaches an override.
                c_name = self._method_c_name(node.name, method)
                self.function_return_types[c_name] = self._method_signature(node.name, method)[1]
                self._param_types[c_name] = [t for t, _ in self._method_params(method)]
                continue
            if method.name == "__init__" and self._separate_init(node.name):
                method = copy.copy(method)
                method.initializes = True  # type: ignore[attr-defined]
            methods.append(method)
        return methods

    def _separate_init(self, name: str) -> bool:
        """Report whether an instance is allocated in one function and set by __init__ in another."""
        init = self._hierarchy.methods(name).get("__init__")
        # setjmp() needs the instance unchanged; `obj` is the name of the instance in a constructor that does both.
        return self._hierarchy.related(name) or (
            init is not None
            and any(
                isinstance(n, ast.Try) or "obj" in (getattr(n, "id", ""), getattr(n, "arg", "")) for n in ast.walk(init)
            )
        )

    def _constructor_params(self, name: str) -> list[tuple[str, str]]:
        """Return (c_type, name) for each parameter of the __init__ that an instance of a class runs."""
        owner = self._hierarchy.owner(name, "__init__")
        return self._method_params(self._hierarchy.methods(owner)["__init__"]) if owner else []

    def _inherited_constructor(self, name: str) -> str:
        """Return a constructor that allocates, then runs the class's own or its base's __init__."""
        params = self._constructor_params(name)
        signature = ", ".join(f"{_slot_type(t)} {n}" for t, n in params) or "void"
        owner = self._hierarchy.owner(name, "__init__")
        if owner is None:
            return f"{name}* {name}_new(void) {{\n    return {self._new_instance(name)};\n}}"
        given = ", ".join([f"({owner}*)__mgen_made", *(n for _, n in params)])
        lines = [
            "MGEN_SCOPE;",
            f"{name}* __mgen_made = {self._new_instance(name)};",
            *([f"{STATICS} = __mgen_made;"] if name == STATICS_CLASS else []),  # For the functions it calls.
            "MGEN_OWN(__mgen_made, mgen_release_slot);  // __init__ may raise.",
            f"{owner}___init__({given});",
            f"{name}* __mgen_done = __mgen_made;",
            "__mgen_made = NULL;",
            "return __mgen_done;",
        ]
        return "\n".join([f"{name}* {name}_new({signature}) {{", *(f"    {line}" for line in lines), "}"])

    def _has_init(self, node: ast.ClassDef) -> bool:
        return any(method.name == "__init__" for method in self._extract_methods(node))

    @staticmethod
    def _method_c_name(class_name: str, method: ast.FunctionDef) -> str:
        makes = method.name == "__init__" and not hasattr(method, "initializes")
        return f"{class_name}_new" if makes else f"{class_name}_{method.name}"

    def _method_params(self, method: ast.FunctionDef) -> list[tuple[str, str]]:
        """Return (c_type, name) for a method's parameters after self."""
        return [(self._annotation_c_type(arg.annotation), arg.arg) for arg in method.args.args[1:]]

    def _method_signature(self, class_name: str, method: ast.FunctionDef) -> tuple[str, str]:
        """Return a method's (or constructor's) C signature and return type."""
        try_assigned = _names_assigned_in_try(method)
        params = [
            f"{_slot_type(c_type)} {name}__arg"
            if self._rebinds_owned_param(method, c_type, name)
            else f"{'volatile ' if name in try_assigned and c_type in _VOLATILE_SCALARS else ''}{_slot_type(c_type)} {name}"
            for c_type, name in self._method_params(method)
        ]
        if method.name == "__init__" and not hasattr(method, "initializes"):
            return f"{class_name}* {class_name}_new({', '.join(params) or 'void'})", f"{class_name}*"
        return_type = self._annotation_c_type(method.returns) if method.returns else "void"
        params_str = ", ".join([f"{class_name}* self", *params])
        return f"{_slot_type(return_type)} {class_name}_{method.name}({params_str})", return_type

    def _extract_instance_variables(self, class_node: ast.ClassDef) -> dict[str, str]:
        """Collect the fields __init__ assigns anywhere in its body, with their C types."""
        base = self._hierarchy.base.get(class_node.name)
        instance_vars: dict[str, str] = dict(self.defined_structs[base]["instance_vars"]) if base else {}
        for init in self._extract_methods(class_node):
            if init.name != "__init__" and not (self._getters and init.name.endswith(SETTER)):
                continue
            # Infer field types with the parameters in scope; their annotations type the fields copied from them.
            saved, module_types = self.variable_context, self.inferred_types
            bound = bound_names(init)
            self.variable_context = {k: v for k, v in self._module_constants.items() if k not in bound}
            self.variable_context |= {name: c_type for c_type, name in self._method_params(init)}
            self.inferred_types = EnhancedTypeInferenceEngine().analyze_module(ast.Module([init], []))
            # A field read later in __init__, as in `self.n = -self.n`, has the type collected so far.
            self.variable_context["self"] = f"{class_node.name}*"
            if self._has_statics:
                self.variable_context[STATICS] = f"{STATICS_CLASS}*"
            self.defined_structs[class_node.name] = {"attributes": instance_vars}
            try:
                for stmt in ast.walk(init):
                    value: ast.expr | None
                    annotation: ast.expr | None
                    if isinstance(stmt, ast.Assign):
                        targets, value, annotation = stmt.targets, stmt.value, None
                    elif isinstance(stmt, ast.AnnAssign):
                        targets, value, annotation = [stmt.target], stmt.value, stmt.annotation
                    else:
                        continue
                    for target in targets:
                        if not (
                            isinstance(target, ast.Attribute)
                            and isinstance(target.value, ast.Name)
                            and target.value.id == "self"
                        ):
                            continue
                        if annotation is not None:
                            var_type = self._annotation_c_type(annotation)
                        else:
                            assert value is not None
                            if (
                                isinstance(value, ast.Constant)
                                and value.value is None
                                and instance_vars.get(target.attr, "")[:-1] in self._nullable
                            ):
                                continue  # Its annotation includes None.
                            if isinstance(value, _CONTAINER_NODES):
                                if _is_container_type(instance_vars.get(target.attr, "")):
                                    continue
                                raise UnsupportedFeatureError(
                                    f"Field '{target.attr}' of '{class_node.name}' holds a container; "
                                    f"annotate its type, as in self.{target.attr}: list[int] = []"
                                )
                            self._type_locals(init, value)
                            if class_node.name == STATICS_CLASS and self._known_type(value) is None:
                                raise UnsupportedFeatureError(
                                    f"Annotate {target.attr}: cannot determine the type of {ast.unparse(value)}",
                                    SourceLocation.from_ast_node(stmt),
                                )
                            if self._optional is not None:
                                value = self._optional.expression(value)
                            var_type = self._infer_expression_type(value)
                        previous = instance_vars.get(target.attr, var_type)
                        if self._optional is not None and self._optional.holds(previous, var_type):
                            var_type = previous
                        if {previous, var_type} == {"int", "double"}:
                            var_type = "double"
                        elif self._hierarchy.extends(var_type[:-1], previous[:-1]):
                            var_type = previous
                        elif previous != var_type:
                            raise UnsupportedFeatureError(
                                f"Field '{target.attr}' of '{class_node.name}' is assigned both {previous} and {var_type}"
                            )
                        instance_vars[target.attr] = var_type
            finally:
                self.variable_context, self.inferred_types = saved, module_types
                del self.defined_structs[class_node.name]
        return instance_vars

    def _type_locals(self, init: ast.FunctionDef, value: ast.expr, open_names: frozenset[str] = frozenset()) -> None:
        """Record the types of the locals that a value reads, from the bindings that show them.

        A binding of another type is refused when it is converted.
        """
        for name in {n.id for n in ast.walk(value) if isinstance(n, ast.Name)} - open_names:
            if name in self.variable_context:
                continue
            kinds = set()
            for stmt in ast.walk(init):
                if isinstance(stmt, ast.AnnAssign) and ast.unparse(stmt.target) == name:
                    kinds = {self._annotation_c_type(stmt.annotation)}
                    break
                try:
                    if isinstance(stmt, ast.Assign) and [ast.unparse(t) for t in stmt.targets] == [name]:
                        self._type_locals(init, stmt.value, open_names | {name})
                        if not isinstance(stmt.value, _CONTAINER_NODES):
                            kinds.add(self._infer_expression_type(stmt.value))
                    elif isinstance(stmt, ast.For) and name in ast.unparse(stmt.target).strip("()").split(", "):
                        self._type_locals(init, stmt.iter, open_names | {name})
                        loop = ast.comprehension(stmt.target, stmt.iter, [], 0)
                        kinds.add(self._comprehension_element_types(loop)[name])
                except UnsupportedFeatureError:
                    continue
            if len(kinds) == 1:
                self.variable_context[name] = kinds.pop()

    def _extract_methods(self, class_node: ast.ClassDef) -> list[ast.FunctionDef]:
        """Extract method definitions from class."""
        methods = []
        for stmt in class_node.body:
            if isinstance(stmt, ast.FunctionDef):
                methods.append(stmt)
        return methods

    def _generate_struct_definition(self, class_name: str, instance_vars: dict[str, str]) -> str:
        """Generate C struct definition for Python class."""
        lines = [f"typedef struct {class_name} {{"]
        base = self._hierarchy.base.get(class_name)
        if base:
            lines.append(f"    {base} mgen_base;")
            instance_vars = {
                k: t for k, t in instance_vars.items() if k not in self.defined_structs[base]["attributes"]
            }
        elif class_name in self._shared_classes:
            header = "mgen_cyclic_t" if class_name in self._cyclic_classes else "mgen_instance_t"
            lines.append(f"    {header} mgen_header;")

        if instance_vars:
            for var_name, var_type in instance_vars.items():
                lines.append(f"    {_slot_type(var_type)} {var_name};")
                if var_type == "char*" and var_name in self._described_fields:
                    lines.append(f"    mgen_text_t mgen_text_{var_name};")
        elif class_name not in self._shared_classes:
            # Empty struct needs at least one member in C
            lines.append("    char _dummy;  // Empty struct placeholder")

        lines.append(f"}} {class_name};")

        return "\n".join(lines)

    def _generate_constructor(self, class_name: str, init_method: ast.FunctionDef) -> str:
        """Generate the constructor: __init__ runs as a method on a zeroed local struct."""
        signature, _ = self._method_signature(class_name, init_method)
        self._enter_function_scope(init_method)
        old_function, old_ast = self.current_function, self.current_function_ast
        self.current_function, self.current_function_ast = f"{class_name}_new", init_method
        self._in_constructor = True
        # An exception in __init__ gives up its reference to the instance.
        may_raise = any(
            isinstance(n, (ast.Raise, ast.Assert, ast.Call, ast.Subscript, ast.BinOp)) for n in ast.walk(init_method)
        )
        owner: list[str] = []
        self._return_object = "return obj;"
        if may_raise:
            owner = ["MGEN_OWN(obj, mgen_release_slot);"]
            self._return_object = "return ({ __auto_type __mgen_made = obj; obj = NULL; __mgen_made; });"
        self.variable_context["self"] = f"{class_name}*"
        for c_type, name in self._method_params(init_method):
            self.variable_context[name] = c_type

        body_lines: list[str] = []
        for stmt in init_method.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines = [
            f"{class_name}* obj = {self._new_instance(class_name)};",
            f"{class_name}* self = obj;",
            *([f"{STATICS} = self;"] if class_name == STATICS_CLASS else []),  # For the functions it calls.
            *owner,
            *self._scope_lines(self._method_params(init_method), body_lines),
            *body_lines,
            self._return_object,
        ]

        self._in_constructor = False
        self.current_function, self.current_function_ast = old_function, old_ast
        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)
        return f"{signature} {{\n{body}\n}}"

    def _generate_method(self, class_name: str, method: ast.FunctionDef) -> str:
        """Generate C function for class method."""
        signature, return_type = self._method_signature(class_name, method)
        self._enter_function_scope(method)
        self.variable_context["self"] = f"{class_name}*"
        for c_type, name in self._method_params(method):
            self.variable_context[name] = c_type

        # Convert method body
        old_function, old_ast = self.current_function, self.current_function_ast
        self.current_function, self.current_function_ast = f"{class_name}_{method.name}", method

        body_lines = []
        for stmt in method.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines[0:0] = self._scope_lines(self._method_params(method), body_lines)
        try_assigned = _names_assigned_in_try(method)
        body_lines = [_qualify_try_assigned(line, try_assigned) for line in body_lines]
        body_lines = _escape_struct_locals(body_lines, method)
        if return_type[:-1] in self._nullable:
            body_lines.append("return NULL;")  # As in _convert_function.

        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)

        self.current_function, self.current_function_ast = old_function, old_ast
        return f"{signature} {{\n{body}\n}}"

    def _is_dataclass(self, node: ast.ClassDef) -> bool:
        """Check if class has @dataclass decorator.

        Args:
            node: Class definition node

        Returns:
            True if class has @dataclass decorator

        Example:
            @dataclass
            class Point:
                x: int
                y: int
        """
        for decorator in node.decorator_list:
            # Handle @dataclass
            if isinstance(decorator, ast.Name) and decorator.id == "dataclass":
                return True
            # Handle @dataclass(...) with arguments
            elif isinstance(decorator, ast.Call) and isinstance(decorator.func, ast.Name):
                if decorator.func.id == "dataclass":
                    return True
        return False

    def _extract_dataclass_fields(self, node: ast.ClassDef) -> dict[str, str]:
        """Extract field names and types from dataclass.

        Args:
            node: Dataclass definition node

        Returns:
            Dictionary mapping field names to C types

        Example:
            @dataclass
            class Point:
                x: int  →  {"x": "int"}
                y: int  →  {"y": "int"}
        """
        fields = {}

        for stmt in node.body:
            if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name):
                field_name = stmt.target.id

                # Extract type annotation
                fields[field_name] = self._annotation_c_type(stmt.annotation)

        return fields

    def _default_store(self, name: str, field: str, default: ast.expr) -> str:
        """Return the C that gives a new instance the default of a field that its constructor does not take."""
        c_type = self.defined_structs[name]["instance_vars"][field]
        self._refuse_mistyped(default, c_type)
        slot = f"obj->{self._field_path(name, field)}"
        if isinstance(default, ast.Constant):
            code = self._convert_expression(default)
            return f"\n    {slot} = {f'multigen_strdup({code})' if c_type == 'char*' else code};"
        if _is_container_type(c_type) and not any(isinstance(n, ast.expr) for n in ast.iter_child_nodes(default)):
            return f"\n    {slot} = {c_type}_new();"
        raise UnsupportedFeatureError(
            f"The default of '{field}', which has init=False: use a constant or an empty list, dict or set"
        )

    def _generate_dataclass_constructor(self, struct_name: str, fields: dict[str, str]) -> str:
        """Generate constructor function for dataclass.

        Args:
            struct_name: Name of the struct
            fields: Dictionary of field names to C types

        Returns:
            C constructor function as string

        Example:
            make_Point(int x, int y), which allocates a Point and stores x and y
        """
        # Create parameter list
        params = [f"{_slot_type(c_type)} {name}" for name, c_type in fields.items()]
        params_str = ", ".join(params) or "void"

        # The instance owns its strings, and adds a reference to each list and instance it holds.
        keep = {
            name: "multigen_strdup" if t == "char*" else "mgen_box_retain" if _is_container_type(t) else "mgen_retain"
            for name, t in fields.items()
        }
        stores = "\n".join(
            f"    obj->{self._field_path(struct_name, name)} = {f'{keep[name]}({name})' if t == 'char*' or self._is_counted(t) else name};"
            for name, t in fields.items()
        )

        for c in reversed(self._hierarchy.line(struct_name)):
            for s in self._hierarchy.classes[c].body if c in self._hierarchy.classes else ():
                if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name) and s.target.id not in fields:
                    default = self._field_default(s.value)  # init=False
                    if default is not None:
                        stores += self._default_store(struct_name, s.target.id, default)
        if owner := self._hierarchy.owner(struct_name, "__post_init__"):
            return "\n".join(
                [
                    f"{struct_name}* make_{struct_name}({params_str})\n{{",
                    "    MGEN_SCOPE;",
                    f"    {struct_name}* obj = {self._new_instance(struct_name)};",
                    "    MGEN_OWN(obj, mgen_release_slot);  // __post_init__ may raise.",
                    stores,
                    f"    {owner}___post_init__(({owner}*)obj);",
                    f"    {struct_name}* __mgen_done = obj;",
                    "    obj = NULL;",
                    "    return __mgen_done;\n}",
                ]
            )

        # Generate constructor function
        constructor = f"""{struct_name}* make_{struct_name}({params_str})
{{
    {struct_name}* obj = {self._new_instance(struct_name)};
{stores}
    return obj;
}}"""

        return constructor

    def _convert_comprehension(self, expr: ast.ListComp | ast.SetComp | ast.DictComp) -> str:
        """Convert a comprehension to a loop that fills a new container."""
        elements = [expr.key, expr.value] if isinstance(expr, ast.DictComp) else [expr.elt]
        c_type, result = "", ""
        build: Callable[[str, str], str] | None = None

        def step() -> str:
            nonlocal c_type, result, build
            self._declare_all_named(elements)
            result, build = self._new_container("result", [*elements, *_later_parts(expr.generators)])
            if isinstance(expr, ast.DictComp):
                c_type, code = self._dict_comprehension_step(expr, result)
            elif isinstance(expr, ast.SetComp):
                c_type = self._set_type(self._infer_expression_type(expr.elt))
                code = f"{self._set_add(c_type, result, self._convert_expression(expr.elt))};"
            else:
                c_type = self._comprehension_vec_type(self._infer_expression_type(expr.elt))
                element = self._convert_expression(expr.elt)
                if c_type == "vec_cstr":
                    element = f"cstr_from({element})"
                code = f"{self._push(c_type, f'&{result}', element)};"
            self._used_containers.add(c_type)
            return code

        loop = self._comprehension_loops(expr, expr.generators, elements, step)
        assert build is not None
        return build(c_type, loop)

    @contextmanager
    def _comprehension_scope(self, generators: list[ast.comprehension]) -> Iterator[None]:
        """Set the types of the loop variables of a comprehension's `for` clauses, each in the scope of the last."""
        with ExitStack() as scopes:
            for generator in generators:
                scopes.enter_context(self._scoped_types(self._comprehension_types(generator)))
            yield

    def _comprehension_loops(
        self,
        whole: ast.expr,
        generators: list[ast.comprehension],
        elements: list[ast.expr],
        step: Callable[[], str],
        after: Callable[[], str] = str,
    ) -> str:
        """Return the loops of a comprehension's `for` clauses around `step`; `after` follows each inner loop."""
        generator, *rest = generators
        body = [*elements, *_later_parts(generators)]
        with self._scoped_types(self._comprehension_types(generator)):
            self._declare_all_named(generator.ifs)
            if self._comprehension_source(generator)[0].startswith("set_"):
                self._refuse_set_order(whole, self._hides_set_order(whole, body))
            if not rest:
                return self._comprehension_loop(generator, elements, step())
            inner = self._comprehension_loops(whole, rest, elements, step, after)
            return self._comprehension_loop(generator, body, f"{{ {inner} {after()}}}")

    def _new_container(self, prefix: str, elements: list[ast.expr]) -> tuple[str, Callable[[str, str], str]]:
        """Return an lvalue for a container under construction, and the function that wraps the C filling it.

        If an element may raise, the running statement holds the container from the start, so a throw frees it.
        """
        name = self._generate_temp_var_name(prefix)
        if all(map(self._cannot_raise, elements)):
            return name, lambda c_type, fill: _box_temp(
                c_type, f"({{\n    {c_type} {name} = {{0}};\n    {fill}\n    {name};\n}})"
            )
        return f"(*{name})", lambda c_type, fill: (
            f"(*({{\n    {c_type}* {name} = {_address(_typed('{0}', c_type))};\n    {fill}\n    {name};\n}}))"
        )

    def _convert_any_all(self, func_name: str, expr: ast.Call) -> str:
        """Convert any() or all() to a loop that stops at the element which decides the result."""
        if len(expr.args) != 1 or expr.keywords:
            raise UnsupportedFeatureError(f"{func_name}() takes one argument")
        arg = expr.args[0]
        if isinstance(arg, ast.ListComp) and getattr(expr, "lazy", False):
            generators, element = arg.generators, arg.elt
        else:
            element = ast.Name(self._generate_temp_var_name("item"), ast.Load())
            generators = [ast.comprehension(ast.Name(element.id, ast.Store()), arg, [], 0)]
        start = "true" if func_name == "all" else "false"
        result = ""

        def step() -> str:
            nonlocal result
            self._declare_all_named([element])
            found = self._truth(element)
            result = self._generate_temp_var_name(func_name)
            found = f"!({found})" if func_name == "all" else found
            return f"if ({found}) {{ {result} = !{start}; break; }}"

        loop = self._comprehension_loops(expr, generators, [element], step, lambda: f"if ({result} != {start}) break; ")
        return f"({{ bool {result} = {start}; {loop} {result}; }})"

    def _hides_set_order(self, expr: ast.expr, parts: list[ast.expr]) -> bool:
        """Report whether a comprehension over a set, or any() or all(), gives the same result in every order.

        `parts` are what it evaluates for each element of the set.
        """
        if isinstance(expr, ast.Call):
            return all(map(self._cannot_raise, parts))
        if any(map(self._has_effects, parts)) or (self._catches and not all(map(self._cannot_raise, parts))):
            return False
        if isinstance(expr, ast.SetComp):
            return True
        consumer = getattr(expr, "consumer", "")
        # A float sum, a nan and the sign of a zero depend on the order.
        exact = False
        if isinstance(expr, ast.ListComp) and consumer:
            with self._comprehension_scope(expr.generators):
                exact = self._has_exact_order(self._known_type(expr.elt) or "")
        return consumer == "len" or (consumer != "" and exact) or (consumer == "sorted" and self._may_tie(expr))

    def _has_exact_order(self, c_type: str) -> bool:
        """Report whether equal values of a type are the same to the program: not so for 0.0 and -0.0, or a nan."""
        if c_type[:-1] in self._tuples.elements or self._is_ordered_by_fields(c_type[:-1]):
            return all(map(self._has_exact_order, self.defined_structs[c_type[:-1]]["instance_vars"].values()))
        return c_type in ("int", "bool", "char*") or is_enum_class(c_type)

    def _is_ordered_by_fields(self, name: str) -> bool:
        """Report whether a class is a dataclass that orders its instances by all of their fields."""
        node = self._hierarchy.classes.get(name)
        if node is None or not dataclass_option(node, "order") or self._class_operators.order(name, False):
            return False
        return len(self._class_operators.compared_fields(name)) == len(self.defined_structs[name]["instance_vars"])

    def _may_tie(self, copied: ast.expr) -> bool:
        """Report whether sorted() of a set may show its order: a class's own __lt__ may leave elements unordered."""
        if not isinstance(copied, ast.ListComp) or len(copied.generators) > 1:
            return False
        with self._comprehension_scope(copied.generators):
            held = self._known_type(copied.elt) or ""
        from_set = self._comprehension_source(copied.generators[0])[0].startswith("set_")
        return from_set and held[:-1] in self._hierarchy.classes and not self._has_exact_order(held)

    def _refuse_set_order(self, expr: ast.expr, order_free: bool) -> None:
        if not order_free:
            raise UnsupportedFeatureError(
                f"{ast.unparse(getattr(expr, 'shown', expr))} may depend on the order of a set: "
                "CPython's set order is not reproduced; iterate over sorted() of the set"
            )

    def _set_type(self, element_type: str) -> str:
        """Return the type of a set with elements of this type."""
        if is_key_class(element_type):
            _register_instance_containers(element_type[:-1])
            return f"set_{element_type[:-1]}_ptr"
        return f"set_{self._sanitize_type_name(element_type)}"

    def _comprehension_vec_type(self, element_type: str) -> str:
        """Return the list type a comprehension builds; list[str] is vec_cstr, as annotations declare it."""
        if element_type.endswith("*") and element_type[:-1] in self._shared_classes:
            _register_instance_containers(element_type[:-1])
            return f"vec_{element_type[:-1]}_ptr"
        if element_type in self.defined_structs:
            # A NamedTuple is a value: vec_<NT> would be declared before its struct.
            raise UnsupportedFeatureError(f"Lists of NamedTuples ({element_type}) are not supported")
        return _VEC_OF_ELEMENT.get(element_type) or f"vec_{self._sanitize_type_name(element_type)}"

    def _comprehension_source(self, generator: ast.comprehension) -> tuple[str, ast.expr, str]:
        """Return (container type, container, what a step reads): "keys", "values" or "items" of a dict, else ""."""
        source = generator.iter
        if (
            isinstance(source, ast.Call)
            and isinstance(source.func, ast.Attribute)
            and source.func.attr in _VIEW_METHODS
            and not (source.args or source.keywords)
            and _entry_types(held := self._known_type(source.func.value) or "")
        ):
            return held, source.func.value, source.func.attr
        c_type = self._known_type(source) or ""
        return c_type, source, "keys" if _entry_types(c_type) else ""

    def _comprehension_types(self, generator: ast.comprehension) -> dict[str, str]:
        """Return the C types of a comprehension's loop variables, with an enumerate() counter and zip() partners."""
        types = self._comprehension_element_types(generator)
        if counter := getattr(generator, "counter", None):
            types[counter[0]] = "int"
        for name, partner in getattr(generator, "partners", ()):
            element = _ELEMENT_OF_CONTAINER.get(held := self._known_type(partner) or "")
            if not held.startswith("vec_") or element is None:
                raise UnsupportedFeatureError(f"zip() over {ast.unparse(partner)} is not supported: use a list")
            types[name] = element
        return types

    def _comprehension_element_types(self, generator: ast.comprehension) -> dict[str, str]:
        c_type, source, view = self._comprehension_source(generator)
        entry = _entry_types(c_type)
        if isinstance(generator.target, ast.Tuple) and view == "items" and entry:
            return dict(zip(self._items_target_names(generator.target), entry))
        if not isinstance(generator.target, ast.Name) or view == "items":
            raise UnsupportedFeatureError(
                "Only simple loop variables, or two names over a dict's items(), are supported in comprehensions"
            )
        if _is_range_call(source):
            return {generator.target.id: "int"}
        element = entry[view == "values"] if entry else _ELEMENT_OF_CONTAINER.get(c_type)
        if _canonical_type(c_type) == "char*":
            element = "char*"
        if element is None:
            raise UnsupportedFeatureError(
                f"Comprehensions over {_python_type(c_type) or ast.unparse(getattr(source, 'shown', source))} are not supported"
            )
        return {generator.target.id: element}

    def _comprehension_loop(self, generator: ast.comprehension, elements: list[ast.expr], step: str) -> str:
        """Return the loop that runs `step` for each element that passes the comprehension's `if`."""
        reads: list[str] = []
        types = self._comprehension_element_types(generator)
        c_type, source, view = self._comprehension_source(generator)
        before = ""
        body = [*elements, *generator.ifs]
        if _is_range_call(source):
            assert isinstance(source, ast.Call)
            prelude, header = self._range_loop(next(iter(types)), source, set(types))
            before = " ".join(prelude)
        elif _canonical_type(c_type) == "char*":
            text, at = self._generate_temp_var_name("chars"), self._generate_temp_var_name("loop_idx")
            code = self._convert_expression(source)
            if not isinstance(source, (ast.Name, ast.Constant)) and any(map(self._has_effects, body)):
                code = f"mgen_str_copy({code})"  # The elements' code may free the field or element.
            before = f"const char* {text} = {code};"
            header = f"for (size_t {at} = 0; {text}[{at}]; {at} += multigen_str_char_width({text} + {at}))"
            reads = [f"multigen_str_char_at({text} + {at})"]
        else:
            code = self._convert_expression(source)
            if not isinstance(source, ast.Name) or source.id in types:
                # Bound once: the elements' code may replace the field.
                held = self._generate_temp_var_name("source")
                before, code = f"{_declare(c_type, held, code)};", f"(*{held})"
            if c_type.startswith("set_"):
                start, header, it = self._set_iteration(c_type, code)
                before = f"{before} {start}".strip()
                reads = [_element_read(c_type, f"{it}.ref")]
            elif c_type.startswith("vec_"):
                at = self._generate_temp_var_name("idx")
                header = f"for (size_t {at} = 0; {at} < {c_type}_size({_address(code)}); {at}++)"
                reads = [_element_read(c_type, f"{c_type}_at({_address(code)}, {at})")]
            else:
                header, key, value = self._map_iteration(c_type, code)
                reads = {"keys": [key], "values": [value], "items": [key, value]}[view]
        copied = "char*" in types.values() and _is_container_type(c_type) and self._changes_str_container(body, c_type)
        bind = "".join(
            f"{_declare(t, name, f'mgen_str_copy({read})' if copied and t == 'char*' else self._held_code(t, read))};\n        "
            for (name, t), read in zip(types.items(), reads)
        )
        extra_before, extra_bind = self._comprehension_partners(generator, body)
        before, bind = f"{before} {extra_before}".strip(), bind + extra_bind
        condition = self._comprehension_condition(generator)
        mark, release = self._release_each(bind, condition, step)
        # The mark follows the source: a source made for this statement must outlive every iteration.
        lead = f"{before}\n    " if before else ""
        return f"{lead}{mark}{header} {{\n        {bind}{condition}{step}{release}\n    }}"

    def _comprehension_partners(self, generator: ast.comprehension, body: list[ast.expr]) -> tuple[str, str]:
        """Return the lines before the loop and in it that read a counter and the other lists of zip()."""
        before, bind, tests = [], [], []
        partners = getattr(generator, "partners", ())
        if partners:
            at = self._generate_temp_var_name("idx")
            before.append(f"size_t {at} = 0;")
        for name, partner in partners:
            c_type = self._known_type(partner) or ""
            held = self._generate_temp_var_name("partner")
            before.append(f"{_declare(c_type, held, self._convert_expression(partner))};")
            tests.append(f"{at} < {c_type}_size({held})")
            element = _ELEMENT_OF_CONTAINER[c_type]
            read = _element_read(c_type, f"{c_type}_at({held}, {at})")
            copied = element == "char*" and self._changes_str_container(body, c_type)
            read = f"mgen_str_copy({read})" if copied else self._held_code(element, read)
            bind.append(f"{_declare(element, name, read)};\n        ")
        if tests:
            bind.insert(0, f"if (!({' && '.join(tests)})) break;\n        ")
            bind.append(f"{at}++;\n        ")
        if counter := getattr(generator, "counter", None):
            name, start = counter
            count = self._generate_temp_var_name("count")
            before.append(f"int {count} = {self._convert_expression(start)};")
            bind.append(f"int {name} = {count}++;\n        ")
        return " ".join(before), "".join(bind)

    def _dict_comprehension_step(self, node: ast.DictComp, result: str) -> tuple[str, str]:
        """Return (dict type, C that stores one entry in `result`)."""
        key_type = self._infer_expression_type(node.key)
        value_type = self._infer_expression_type(node.value)
        label = _map_of(key_type, value_type)
        if label is None or not (key_type in ("int", "char*") or self._is_instance(key_type)):
            raise UnsupportedFeatureError(
                f"{ast.unparse(node)} builds a dict[{_python_type(key_type)}, {_python_type(value_type)}]; "
                "dict comprehensions need int or str keys, and scalar values or lists of them"
            )
        binds, (key, value) = self._bind_in_order([node.key, node.value])
        key_code = self._convert_expression(key)
        value_code = _stored(self._convert_expression(value), value_type)
        store = f"{label}_insert_or_assign(&{result}, {key_code}, {value_code});"
        return label, f"{{ {' '.join(binds)} {store} }}" if binds else store

    def _release_each(self, *code: str) -> tuple[str, str]:
        """Return the lines before and inside a comprehension's loop that free each iteration's temporaries."""
        if not any(self._allocates.search(part) for part in code):
            return "", ""
        mark = self._generate_temp_var_name("mark")
        return f"size_t {mark} = mgen_temps.count;\n    ", f" mgen_temps_release({mark});"

    def _comprehension_condition(self, generator: ast.comprehension) -> str:
        """Return `if (...) ` for a comprehension's `if` clauses; normalize_ast has joined several with `and`."""
        if not generator.ifs:
            return ""
        if len(generator.ifs) > 1:
            raise UnsupportedFeatureError("Several if clauses in one comprehension are not supported")
        return f"if ({self._truth(generator.ifs[0])}) "

    def _convert_literal(self, expr: ast.List | ast.Dict | ast.Set) -> str:
        """Convert a list, dict or set literal in expression position to a new container."""
        if not any(isinstance(n, ast.expr) for n in ast.iter_child_nodes(expr)):
            return _typed("{0}", getattr(expr, "c_type", None) or "")
        c_type = self._known_type(expr) or ""
        elements = [n for n in ast.iter_child_nodes(expr) if isinstance(n, ast.expr)]
        result, build = self._new_container("list" if isinstance(expr, ast.List) else "built", elements)
        entries = self._literal_entries(c_type, _address(result), expr)
        keys = elements if isinstance(expr, ast.Set) else expr.keys if isinstance(expr, ast.Dict) else []
        for name in (self._struct_of(key) for key in keys if key is not None):
            if name in self._unhashable:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)}: '{name}' cannot be a key: {self._unhashable[name]}"
                )
        if entries is None or (isinstance(expr, ast.Dict) and None in expr.keys):
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)}: outside an annotated assignment, a literal needs elements of one type: "
                "int, float, bool or str, or for a list or dict, lists of these"
            )
        self._used_containers.add(c_type)
        return build(c_type, " ".join(entries))

    def _generate_temp_var_name(self, prefix: str) -> str:
        """Generate a unique temporary variable name using sequential counters.

        Uses short, human-readable names instead of timestamp-based names.
        Examples: i0, i1, j0, result0, filtered0
        """
        # Map verbose prefixes to shorter, more natural names
        prefix_map = {
            "loop_idx": "i",
            "iter": "it",
            "set_iter": "sit",
            "comp_result": "result",
            "dict_comp_result": "dict_result",
            "set_comp_result": "set_result",
            "idx": "j",
        }
        short_prefix = prefix_map.get(prefix, prefix)

        # Get and increment counter for this prefix
        count = self._temp_var_counters.get(short_prefix, 0)
        self._temp_var_counters[short_prefix] = count + 1

        # The prefix keeps temps apart from user names.
        return f"__mgen_{short_prefix}{count or ''}"
