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
from collections.abc import Callable, Iterator
from contextlib import contextmanager
from dataclasses import dataclass
from typing import Any

from ...frontend.ast_analyzer import is_typevar_call
from ..converter_utils import (
    MUTATING_METHODS,
    escape_string_for_c_family,
    extract_format_spec,
    find_in_place_mutated_params,
    get_augmented_assignment_operator,
    get_standard_binary_operator,
    get_standard_comparison_operator,
    get_standard_unary_operator,
    normalize_ast,
)
from ..errors import SourceLocation, TypeMappingError, UnsupportedFeatureError
from ..preferences import BackendPreferences, CPreferences
from .aliasing import ELEMENT, Path, path_of, refuse_aliasing
from .container_codegen import ContainerCodeGenerator
from .containers import CContainerSystem
from .effects import EffectAnalysis
from .enhanced_type_inference import EnhancedTypeInferenceEngine, InferredType, TypeConfidence
from .ext.stc.nested_containers import NestedContainerManager
from .ownership import KINDS, OwnershipAnalysis
from .reserved_names import C_RESERVED_NAMES
from .string_methods import CStringMethodConverter

# C leaves a non-volatile local indeterminate after longjmp if it changed since setjmp.
_VOLATILE_SCALARS = ("int", "long long", "double", "bool", "char*", "const char*")
_SCALAR_DECLARATION = re.compile(r"^(\s*)(long long|const char\*|char\*|int|double|bool) (\w+)\b(?! *\()")


# Skips string literals and comments; `int main` is required by C.
_C_INT_KEYWORD = re.compile(r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|//[^\n]*|/\*.*?\*/|\bint\b(?!\s+main\b)', re.S)


def _widen_python_int(code: str) -> str:
    """Emit Python int as `long long`.

    The converter's type strings keep "int" as the label for a Python int, so
    its comparisons and the vec_int container names stay valid.
    """
    return _C_INT_KEYWORD.sub(lambda m: "long long" if m.group() == "int" else m.group(), code)


def _names_assigned_in_try(function: ast.FunctionDef) -> set[str]:
    """Collect the names a try body assigns, which a handler or later code may read."""
    names: set[str] = set()
    for node in ast.walk(function):
        if isinstance(node, ast.Try):
            for stmt in node.body:
                for inner in ast.walk(stmt):
                    if isinstance(inner, ast.Assign):
                        targets = inner.targets
                    elif isinstance(inner, (ast.AugAssign, ast.AnnAssign)):
                        targets = [inner.target]
                    else:
                        continue
                    names.update(t.id for t in targets if isinstance(t, ast.Name))
    return names


_ELEMENT_OF_CONTAINER = {
    "vec_int": "int",
    "vec_double": "double",
    "vec_cstr": "char*",
    "set_int": "int",
    "set_double": "double",
    "set_str": "char*",
}
# Containers whose elements are STC cstr: elements are read as their char*.
_CSTR_CONTAINERS = frozenset({"vec_cstr", "set_str"})


def _element_read(container_type: str, ref: str) -> str:
    """Read the element a container ref points to; a cstr element is read as its char*."""
    return f"(char*)cstr_str({ref})" if container_type in _CSTR_CONTAINERS else f"*{ref}"


def _subscript_type(container_type: str) -> str | None:
    """Return the C type of `c[i]` for a list or a map, else None."""
    if found := _str_map(container_type):
        return found[1]
    if container_type in _INSTANCE_MAP_VALUES:
        return _INSTANCE_MAP_VALUES[container_type]
    if container_type.startswith("map_") and not container_type.startswith("map_str_"):
        return {"int": "int", "double": "double"}.get(container_type.rsplit("_", 1)[1])
    return _ELEMENT_OF_CONTAINER.get(container_type) if container_type.startswith("vec_") else None


# int-keyed maps of class instances: map_int_P_ptr -> P*. Filled by _register_instance_containers.
_INSTANCE_MAP_VALUES: dict[str, str] = {}


def _register_instance_containers(class_name: str) -> None:
    """Name the containers that hold a class's instances by pointer: vec_P_ptr, map_int_P_ptr and map_str_P_ptr.

    The tables are module-wide; a name always means the same element type, so entries never conflict.
    """
    pointer = f"{class_name}*"
    _ELEMENT_OF_CONTAINER[f"vec_{class_name}_ptr"] = pointer
    _INSTANCE_MAP_VALUES[f"map_int_{class_name}_ptr"] = pointer
    _STR_MAPS[f"map_str_{class_name}_ptr"] = (f"multigen_str_{class_name}_map", pointer)
    _INSTANCE_STR_MAPS.add(f"multigen_str_{class_name}_map")


# Runtime str maps of instances: instantiated in the generated file, after the struct typedefs.
_INSTANCE_STR_MAPS: set[str] = set()


_SCALAR_TYPES = frozenset({"int", "double", "bool", "char*"})
_LITERALS = (ast.List, ast.Set, ast.Dict)
_BITWISE_OPS = (ast.BitAnd, ast.BitOr, ast.BitXor)
# A split() result is converted where a list[str] is declared (`_coerce`).
_CONVERTED_CONTAINERS = frozenset({("multigen_string_array_t*", "vec_cstr")})
_PYTHON_SCALARS = {"int": "int", "double": "float", "bool": "bool", "char*": "str", "cstr": "str", "str": "str"}


def _canonical_type(c_type: str) -> str:
    """Return one name per type: `const char*` is `char*`, a str-keyed map is `map_str_V`."""
    if c_type == "const char*":
        return "char*"
    for name, (prefix, _) in _STR_MAPS.items():
        if c_type == f"{prefix}_t*":
            return name
    return c_type


# Builtins with no side effects: evaluating one twice gives the same value.
_PURE_BUILTINS = frozenset({"len", "abs", "min", "max", "ord"})


def _may_have_effects(expr: ast.expr) -> bool:
    """Whether evaluating expr calls anything other than a side-effect-free builtin."""
    return any(
        isinstance(n, ast.Call) and not (isinstance(n.func, ast.Name) and n.func.id in _PURE_BUILTINS)
        for n in ast.walk(expr)
    )


def _python_type(c_type: str) -> str:
    """Return the Python spelling of a converter type, for diagnostics."""
    c_type = _canonical_type(c_type)
    if c_type in _PYTHON_SCALARS:
        return _PYTHON_SCALARS[c_type]
    if c_type.startswith(("vec_", "set_")):
        return f"{'list' if c_type.startswith('vec_') else 'set'}[{_python_type(c_type[4:])}]"
    if c_type.startswith("map_"):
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


def _article(c_type: str) -> str:
    """Return the Python type of c_type with its indefinite article."""
    name = _python_type(c_type)
    return f"{'an' if name[0] in 'aeiou' else 'a'} {name}"


def _literal_slots(container_type: str) -> tuple[str | None, str | None]:
    """Return the (key, element) C types a literal of `container_type` holds; the key is None for a list or set."""
    if found := _str_map(container_type):
        return "char*", found[1]
    if container_type in _INSTANCE_MAP_VALUES:
        return "int", _INSTANCE_MAP_VALUES[container_type]
    if container_type.startswith("map_"):
        _, key, value = container_type.split("_", 2)
        return {"str": "char*"}.get(key, key), {"str": "char*"}.get(value, value)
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


_CONSUMERS = frozenset({"sum", "min", "max", "sorted"})


def _refuse_generator_contexts(tree: ast.Module) -> None:
    """Refuse a generator expression that is not the one argument of sum, min, max or sorted.

    C builds a list in its place. Those four consume every element, so the list gives Python's result;
    len(), truth, printing and short-circuiting any() and all() would not.
    """
    consumed = {
        id(node.args[0])
        for node in ast.walk(tree)
        if isinstance(node, ast.Call)
        and isinstance(node.func, ast.Name)
        and node.func.id in _CONSUMERS
        and len(node.args) == 1
        and not node.keywords
    }
    for node in ast.walk(tree):
        if isinstance(node, ast.GeneratorExp) and id(node) not in consumed:
            raise UnsupportedFeatureError(
                f"Generator expression {ast.unparse(node)} is only supported as the argument of "
                "sum(), min(), max() or sorted(); use a list comprehension",
                SourceLocation.from_ast_node(node),
            )


_VIEW_METHODS = frozenset({"keys", "values", "items"})


def _hoist_loop_calls(tree: ast.Module) -> None:
    """Bind a call a `for` loop iterates over to a name first, so the loop and the alias check see a variable.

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
                if (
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


class _DeleteItems(ast.NodeTransformer):
    """Rewrite `del c[k]` as `c.pop(k)`, whose effects, aliasing and ownership are already modelled."""

    def visit_Delete(self, node: ast.Delete) -> list[ast.stmt]:
        pops: list[ast.stmt] = []
        for target in node.targets:
            if not isinstance(target, ast.Subscript) or isinstance(target.slice, ast.Slice):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(node)} is not supported: del takes a list or dict element",
                    SourceLocation.from_ast_node(node),
                )
            pop = ast.Call(ast.Attribute(target.value, "pop", ast.Load()), [target.slice], [])
            pop.is_delete = True  # type: ignore[attr-defined]
            pops.append(ast.fix_missing_locations(ast.copy_location(ast.Expr(pop), node)))
        return pops


class _Unquote(ast.NodeTransformer):
    """Replace a quoted annotation, or a quoted part of one, by the expression it quotes."""

    def visit_Constant(self, node: ast.Constant) -> ast.expr:
        if not isinstance(node.value, str):
            return node
        quoted = ast.parse(node.value, mode="eval").body
        return ast.copy_location(quoted, node)


def _unquote_annotations(tree: ast.Module) -> None:
    """Unquote every annotation: `list["Node"]` was read as list[int]."""
    for node in ast.walk(tree):
        if isinstance(node, (ast.arg, ast.AnnAssign)) and node.annotation is not None:
            node.annotation = _Unquote().visit(node.annotation)
        elif isinstance(node, ast.FunctionDef) and node.returns is not None:
            node.returns = _Unquote().visit(node.returns)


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

    def renamed(name: str) -> str:
        reserved = (name in _C_KEYWORDS and name not in _PYTHON_TYPE_KEYWORDS) or name in library
        return f"__mgen_kw_{name}" if reserved else name

    top_level = {id(stmt) for stmt in tree.body}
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
        elif isinstance(node, ast.Attribute) and node.attr in _C_KEYWORDS:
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
                raise UnsupportedFeatureError(f"{ast.unparse(node)} is not supported in a module constant")
        elif isinstance(node.op, (ast.Pow, ast.LShift)) and isinstance(right, int) and right > 64:
            raise UnsupportedFeatureError(f"{ast.unparse(node)} needs more than 64 bits")
        try:
            value = _FOLD_BINARY[type(node.op)](left, right)
        except (ArithmeticError, ValueError) as error:
            raise UnsupportedFeatureError(f"{ast.unparse(node)} raises {type(error).__name__}") from error
    else:
        raise UnsupportedFeatureError(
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
    return f'"{escape_string_for_c_family(value)}"'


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
_TYPE_ONLY_MODULES = frozenset({"typing", "dataclasses", "__future__", "abc", "collections.abc", "math"})
_OS_PATH_PREDICATES = frozenset({"os.path.exists", "os.path.isfile", "os.path.isdir"})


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
    """Whether a converter type label names a list, set or dict."""
    return c_type.startswith(("vec_", "set_", "map_")) or _str_map(c_type) is not None


def _shows_as_container(c_type: str) -> bool:
    """Whether print() shows a value of this type with a container's repr."""
    return _is_container_type(c_type) or c_type == "multigen_string_array_t*"


def _vec_row(vec_type: str) -> str | None:
    """Return the row type of a nested list type such as vec_vec_int, else None."""
    return vec_type[4:] if vec_type.startswith("vec_vec_") else None


def _branches(expr: ast.IfExp | ast.BoolOp) -> list[ast.expr]:
    """The operands an `and`/`or` or conditional expression may yield."""
    return [expr.body, expr.orelse] if isinstance(expr, ast.IfExp) else list(expr.values)


def _builds_container(expr: ast.expr) -> bool:
    """Whether a container-typed `expr` yields a value rather than a variable: a call, literal, comprehension or slice."""
    return isinstance(expr, (ast.Call, ast.List, ast.ListComp, ast.SetComp, ast.DictComp)) or (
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

_MAP_SUFFIX = {"int": "int", "double": "double", "char*": "str"}
_BOOL_CONTAINER_REFUSAL = "containers of bool are not supported: C stores a bool as an int, which prints 1, not True"


# dict[str, V] uses the runtime's string-keyed map template, held by pointer: (prefix, value C type).
_STR_MAPS = {"map_str_int": ("multigen_str_int_map", "int"), "map_str_double": ("multigen_str_double_map", "double")}


def _str_map(c_type: str | None) -> tuple[str, str] | None:
    """Return (runtime prefix, value C type) of a str-keyed dict, named as map_str_V or as its pointer type."""
    for name, (prefix, value) in _STR_MAPS.items():
        if c_type in (name, f"{prefix}_t*"):
            return prefix, value
    return None


def _refuse_unsupported_map(c_type: str) -> None:
    """Refuse a map the runtime does not implement: str keys need int or float values, as do other keys."""
    if c_type.startswith(("vec_", "set_", "map_")) and "bool" in c_type.split("_"):
        raise UnsupportedFeatureError(_BOOL_CONTAINER_REFUSAL)
    if c_type.startswith("map_str_") and c_type not in _STR_MAPS:
        value = c_type.removeprefix("map_str_")
        raise UnsupportedFeatureError(f"dict[str, {_PY_NAME.get(value, value)}] is not supported")
    parts = c_type[4:].split("_") if c_type.startswith("map_") and not c_type.startswith("map_str_") else []
    if len(parts) == 2 and parts[1] not in ("int", "double"):
        key, value = (_PY_NAME.get(p, p) for p in parts)
        raise UnsupportedFeatureError(f"dict[{key}, {value}] is not supported")


_PY_NAME = {"double": "float", "str": "str", "char*": "str"}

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
_VEC_OF_ELEMENT = {"int": "vec_int", "double": "vec_double", "char*": "vec_cstr"}
_VEC_OF_ROW = {"vec_int": "vec_vec_int", "vec_double": "vec_vec_double"}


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
    return {
        name
        for name, path in first_binding.items()
        if path and any(use[: len(path)] != path for use in occurrences.get(name, []))
    }


def _outliving_loop_targets(function: ast.FunctionDef) -> set[str]:
    """Collect for-loop targets that a read outside their loop can observe.

    Python leaves a for target bound after the loop; C scopes a for's declaration to the loop.
    A read observes the loop's binding if it follows the loop, before an unconditional rebinding
    in the loop's own block, or if it sits in an enclosing loop. A read inside another loop over
    the same name sees that loop's binding instead.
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

    def end(node: ast.AST) -> tuple[int, int]:
        return (getattr(node, "end_lineno", 0) or 0, getattr(node, "end_col_offset", 0) or 0)

    outliving = set()
    for loop in loops:
        for name in targets(loop):
            covered = {id(n) for other in loops if name in targets(other) for n in ast.walk(other)}
            # A comprehension's targets are local to it.
            covered |= {
                id(n) for comp in comprehensions if name in _comprehension_targets(comp) for n in ast.walk(comp)
            }
            enclosing = {id(n) for outer in ancestors[id(loop)] for n in ast.walk(outer)}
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
                (1 << 30, 0),
            )
            for n in ast.walk(function):
                if not (isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Load)) or id(n) in covered:
                    continue
                if id(n) in enclosing or end(loop) < (n.lineno, n.col_offset) < rebound:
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
_RELEASE = "mgen_temps_release(__mgen_scope.mark);"


RECEIVER = "\0receiver"  # Marks a method that mutates its receiver; no Python name can equal it.


def _root_name(expr: ast.expr) -> str | None:
    """Return the variable an attribute or subscript chain starts from."""
    while isinstance(expr, (ast.Attribute, ast.Subscript)):
        expr = expr.value
    return expr.id if isinstance(expr, ast.Name) else None


def _owned_str_names(function: ast.FunctionDef, outliving: set[str]) -> set[str]:
    """Name the locals that must own their text if they are str.

    Two kinds need not: a name only ever bound to literals, and a loop target over a local container
    the loop body never names, whose elements stay put until the next iteration.
    """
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
        name for name, ids in stores.items() if not (ids <= literals or (ids <= borrowed and name not in outliving))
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


def _callable_defs(module: ast.Module) -> dict[str, tuple[ast.FunctionDef, list[str]]]:
    """Map each function and method, by C name, to its definition and its parameters after any receiver."""
    callables: dict[str, tuple[ast.FunctionDef, list[str]]] = {}
    for stmt in module.body:
        if isinstance(stmt, ast.FunctionDef):
            callables[stmt.name] = (stmt, [a.arg for a in stmt.args.args])
        elif isinstance(stmt, ast.ClassDef):
            for method in stmt.body:
                if isinstance(method, ast.FunctionDef) and method.args.args:
                    c_name = f"{stmt.name}_new" if method.name == "__init__" else f"{stmt.name}_{method.name}"
                    callables[c_name] = (method, [a.arg for a in method.args.args[1:]])
    return callables


def _mutated_struct_params(module: ast.Module, structs: set[str]) -> dict[str, set[str]]:
    """Map each function and method, by C name, to the struct parameters it may mutate.

    A method's receiver is included as "self". A struct parameter counts when the callable
    stores through it (`p.x = v`, `p.items[i] = v`), resizes a container field of it
    (`p.items.append(v)`), calls a method that mutates its receiver on it or on one of its
    fields, or passes it, or a container field of it, on to a parameter that counts.
    """
    callables = _callable_defs(module)
    methods: dict[str, list[str]] = {}
    struct_params: dict[str, set[str]] = {}
    for c_name, (func, names) in callables.items():
        if len(func.args.args) > len(names):
            methods.setdefault(func.name, []).append(c_name)
            struct_params[c_name] = {func.args.args[0].arg}
        else:
            struct_params[c_name] = set()
    renamed: list[ast.stmt] = []
    for c_name, (func, _) in callables.items():
        alias = copy.copy(func)
        alias.name = c_name
        renamed.append(alias)
    containers = find_in_place_mutated_params(ast.Module(body=renamed, type_ignores=[]), augmented_mutates=True)
    for c_name, (func, names) in callables.items():
        struct_params[c_name] |= {
            a.arg
            for a in func.args.args
            if a.arg in names and isinstance(a.annotation, ast.Name) and a.annotation.id in structs
        }
    mutated: dict[str, set[str]] = {c_name: set() for c_name in callables}
    for c_name, (func, _) in callables.items():
        for node in ast.walk(func):
            targets: list[ast.expr] = []
            if isinstance(node, ast.Assign):
                targets = node.targets
            elif isinstance(node, (ast.AugAssign, ast.AnnAssign)):
                targets = [node.target]
            for target in targets:
                root = _root_name(target) if isinstance(target, (ast.Attribute, ast.Subscript)) else None
                if root in struct_params[c_name]:
                    mutated[c_name].add(root)
            if (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in MUTATING_METHODS
                and isinstance(node.func.value, (ast.Attribute, ast.Subscript))
                and (root := _root_name(node.func.value)) in struct_params[c_name]
            ):
                mutated[c_name].add(root)
    changed = True
    while changed:
        changed = False
        for c_name, (func, _) in callables.items():
            own = struct_params[c_name]
            for node in ast.walk(func):
                if not isinstance(node, ast.Call):
                    continue
                reached: list[tuple[str, int, ast.expr]] = []
                if isinstance(node.func, ast.Name):
                    callee = f"{node.func.id}_new" if node.func.id in structs else node.func.id
                    if callee in callables:
                        reached = [(callee, index, arg) for index, arg in enumerate(node.args)]
                elif isinstance(node.func, ast.Attribute):
                    for callee in methods.get(node.func.attr, []):
                        reached.append((callee, -1, node.func.value))
                        reached.extend((callee, index, arg) for index, arg in enumerate(node.args))
                for callee, index, arg in reached:
                    func_params = callables[callee][0].args.args
                    if index < 0:
                        param: str | None = func_params[0].arg
                        root = _root_name(arg)
                    else:
                        params = callables[callee][1]
                        param = params[index] if index < len(params) else None
                        root = _root_name(arg)
                        if not isinstance(arg, ast.Name) and param not in containers.get(callee, set()):
                            continue  # A field passed to a parameter the callee does not resize.
                    changes = param in mutated[callee] or param in containers.get(callee, set())
                    if changes and root in own and root not in mutated[c_name]:
                        mutated[c_name].add(root)
                        changed = True
    for c_name, (func, names) in callables.items():
        if len(func.args.args) > len(names) and func.args.args[0].arg in mutated[c_name]:
            mutated[c_name].add(RECEIVER)
    return mutated


_SCALAR_ANNOTATIONS = frozenset({"int", "float", "bool", "str"})


def _is_scalar_annotation(function: ast.FunctionDef, name: str) -> bool:
    """Report whether a parameter is annotated int, float, bool or str, which C passes by value safely."""
    for arg in function.args.args:
        if arg.arg == name:
            return isinstance(arg.annotation, ast.Name) and arg.annotation.id in _SCALAR_ANNOTATIONS
    return False


def _refuse_mutated_and_rebound(function: ast.FunctionDef, containers: set[str]) -> None:
    """Refuse a container parameter the function both mutates and rebinds.

    The caller sees the mutations made before the rebinding and not those after; neither a copy
    nor an alias gives that.
    """
    rebound: set[str] = set()
    mutated: set[str] = set()
    for node in ast.walk(function):
        if isinstance(node, (ast.Assign, ast.AnnAssign, ast.AugAssign)):
            for target in node.targets if isinstance(node, ast.Assign) else [node.target]:
                if isinstance(target, ast.Name):
                    (mutated if isinstance(node, ast.AugAssign) else rebound).add(target.id)
                elif isinstance(target, (ast.Subscript, ast.Attribute)) and isinstance(target.value, ast.Name):
                    mutated.add(target.value.id)
        elif (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and isinstance(node.func.value, ast.Name)
        ):
            name = node.func.value.id
            if node.func.attr in MUTATING_METHODS:
                mutated.add(name)
    for name in sorted(containers & mutated & rebound):
        raise UnsupportedFeatureError(f"'{function.name}' mutates its parameter '{name}' and also rebinds it")


def _alias_ref_params(lines: list[str], names: set[str]) -> list[str]:
    """Make each by-pointer parameter `xs` read and write the caller's object as `(*xs__ref)`.

    A copy would lose the caller's update when an exception leaves the function, and a
    reallocating push would free the buffer the caller still holds.
    """
    if not names:
        return lines
    alternatives = "|".join(sorted(names))
    pattern = re.compile(rf'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|(\.|->)?\b({alternatives})\b')

    def alias(match: re.Match[str]) -> str:
        if match.group(2) is None or match.group(1):
            return match.group(0)
        return f"(*{match.group(2)}__ref)"

    return [pattern.sub(alias, line) for line in lines]


def _refuse_rebound_ref_params(function: ast.FunctionDef, names: set[str]) -> None:
    """Refuse a by-pointer parameter that a loop, comprehension, with or except also binds."""
    for node in ast.walk(function):
        bound = node.id if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store) else None
        if isinstance(node, ast.ExceptHandler):
            bound = node.name
        if bound in names and not any(
            isinstance(parent, ast.AugAssign) and parent.target is node for parent in ast.walk(function)
        ):
            raise UnsupportedFeatureError(
                f"'{function.name}' mutates its parameter '{bound}' and also binds that name; use another name"
            )


_LOCAL_DECLARATION = re.compile(r"^(\s*)([A-Za-z_]\w*\*?) (\w+)(?: = .*)?;$")


def _escape_struct_locals(lines: list[str], function: ast.FunctionDef) -> list[str]:
    """Keep non-scalar locals of a function with try in memory across longjmp.

    Covers every such local, not only those the try body names: `f(xs)` may
    change `xs` through a by-pointer parameter.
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
            "list": "vec_int",  # Default, will be specialized
            "dict": "map_str_int",  # Default, will be specialized
            "set": "set_int",  # Default, will be specialized
        }
        # Exception type mapping for try/except handling
        self.exception_map = {
            "Exception": "MGEN_ERROR_GENERIC",
            "ValueError": "MGEN_ERROR_VALUE",
            "TypeError": "MGEN_ERROR_TYPE",
            "RuntimeError": "MGEN_ERROR_RUNTIME",
            "IndexError": "MGEN_ERROR_INDEX",
            "KeyError": "MGEN_ERROR_KEY",
            "ZeroDivisionError": "MGEN_ERROR_ZERO_DIVISION",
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
        # Enclosing loops, innermost last, and the number of enclosing MGEN_TRY blocks.
        self._loops: list[_Loop] = []
        self._capture_depth = 0
        self._caught_names: dict[str, str] = {}  # `as` names of the enclosing except blocks, with their locals
        self._handlers: list[str] = []  # caught-exception locals of the enclosing except blocks, innermost last
        self._open_files: dict[str, str] = {}  # with-bound handle name -> mode
        self._math_modules: set[str] = set()  # names bound to the math module
        self._stdlib_modules: set[str] = set()  # names bound to other standard-library modules
        self._module_classes: set[str] = set()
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
        self.function_return_types: dict[str, str] = {}
        # function -> container params it mutates in place (copied in, written back)
        self.mutated_params: dict[str, set[str]] = {}
        self._in_constructor = False  # A return in __init__ yields the struct being built.
        self._return_object = "return obj;"
        self._module_constants: dict[str, str] = {}  # name -> type label, seen by every function
        # function -> per-position param name when passed by pointer, else None
        self._ref_param_names: dict[str, list[str | None]] = {}
        self._param_types: dict[str, list[str]] = {}  # free function -> C type of each parameter

        # String method converter (extracted for maintainability)
        self._string_converter = CStringMethodConverter()

        # Counter-based temp variable naming (replaces timestamp-based naming)
        # Maps prefix -> counter for generating sequential names like i0, i1, result0, etc.
        self._temp_var_counters: dict[str, int] = {}
        # Per-function: locals to declare at function scope, and their declarations.
        self._hoist: set[str] = set()
        self._struct_ref_params: dict[str, set[str]] = {}
        self._callable_params: dict[str, list[str]] = {}
        self._capturing: set[str] = set()
        self._owned_strs: set[str] = set()  # locals that own their text if they are str
        self._borrowed_targets: set[str] = set()  # targets of the comprehensions being converted
        self._allocates = re.compile("")
        self._ownership = OwnershipAnalysis(ast.Module([], []))
        self._owners: dict[str, set[str]] = {}  # by kind of ownership, the locals that own what they name
        self._fresh_holds: dict[str, ast.expr] = {}  # temporaries holding a new object no one owns, with its source
        self._effects = EffectAnalysis(ast.Module(body=[], type_ignores=[]))
        self._changes = self._effects  # The same without output: what may change an object.
        self._hoisted_decls: list[str] = []
        # Hoisted names declared so far, with their C type; for targets that are read after their loop.
        self._hoist_declared: dict[str, str] = {}
        self._outliving_targets: set[str] = set()

    def convert_code(self, source_code: str) -> str:
        """Convert Python source code to C code."""
        try:
            tree = ast.parse(source_code)
            _refuse_generator_contexts(tree)
            _unquote_annotations(tree)
            tree = _DeleteItems().visit(tree)
            tree = normalize_ast(tree)
            _rename_c_keywords(tree)
            _hoist_loop_calls(tree)
            return self._convert_module(tree)
        except (UnsupportedFeatureError, TypeMappingError):
            # Re-raise our specific exceptions without wrapping
            raise
        except Exception as e:
            raise UnsupportedFeatureError(f"Failed to convert Python code: {e}") from e

    def _convert_module(self, node: ast.Module) -> str:
        """Convert a Python module to C code."""
        parts = []

        # NEW: Phase 0 - Enhanced type inference (multi-pass analysis)
        self.inferred_types = self.type_engine.analyze_module(node)
        self.mutated_params = find_in_place_mutated_params(node, augmented_mutates=True)
        self._effects = EffectAnalysis(node)
        self._changes = EffectAnalysis(node, output=False)
        self._ownership = OwnershipAnalysis(node)
        self._module_functions = [stmt for stmt in node.body if isinstance(stmt, ast.FunctionDef)]

        # Get inference statistics for debugging
        self.type_engine.get_inference_statistics()
        # Debug: Could log stats here if needed

        # Check for comprehensions to enable STC support
        self.uses_comprehensions = self._uses_comprehensions(node)

        # First pass: check for string methods to populate includes_needed
        self._detect_string_methods(node)

        # First pass: detect asserts for include generation
        self.uses_asserts = self._detect_asserts(node)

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
        # A NamedTuple is immutable, so a copy cannot diverge from Python's shared object; it stays a value.
        self._shared_classes = {cls.name for cls in classes if not self._is_namedtuple(cls)}
        self.type_mapping.update({name: f"{name}*" for name in self._shared_classes})
        self._hold_shared_classes()
        self._map_instance_containers(node)
        struct_defs = {}
        for cls in classes:
            with _located(cls):
                struct_defs[cls.name] = self._register_class(cls)
        # Forward typedefs go in the header block, before containers of instance pointers.
        typedefs = [f"typedef struct {cls.name} {cls.name};" for cls in classes]
        self._callable_params = {c_name: names for c_name, (_, names) in _callable_defs(node).items()}
        self._struct_ref_params = _mutated_struct_params(
            node, {name for name, info in self.defined_structs.items() if not info.get("is_namedtuple")}
        )
        self._capturing = self._capturing_callables(node)
        parts.extend(self._ordered_structs(struct_defs))
        drops_at = len(parts)
        prototypes = []
        for stmt in node.body:
            with _located(stmt):
                if isinstance(stmt, ast.FunctionDef):
                    signature, return_type, params = self._function_signature(stmt)
                    self.function_return_types[stmt.name] = return_type
                    self._ref_param_names[stmt.name] = [name if is_ref else None for _, name, is_ref in params]
                    self._param_types[stmt.name] = [c_type for c_type, _, _ in params]
                    prototypes.append(f"{signature};")
                elif isinstance(stmt, ast.ClassDef):
                    prototypes.extend(self._class_prototypes(stmt))
        if prototypes:
            parts.extend([*prototypes, ""])
        str_functions = [name for name, c_type in self.function_return_types.items() if c_type == "char*"]
        allocators = "|".join([*_ALLOCATORS, "mgen_temp_str", "mgen_str_copy", "mgen_temps_hold", *str_functions])
        self._allocates = re.compile(rf"\b(?:{allocators})\(")
        constants = self._module_constant_declarations(node)
        if constants:
            parts.extend([*constants, ""])

        # Convert functions and classes
        for stmt in node.body:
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

        if not any(isinstance(stmt, ast.FunctionDef) and stmt.name == "main" for stmt in node.body):
            parts.append(self._generate_main_function())

        self._record_used_containers()
        containers: list[str] = []
        if self._uses_containers(node) or self.uses_comprehensions or self.container_variables or self._used_containers:
            if container_mode == "generated":
                containers = [*self._generate_inline_containers(), ""]
            else:
                containers = [*self._generate_container_declarations(), ""]
        # A map's value type is settled only once its uses are converted, so its header comes last.
        code = "\n".join(parts + containers)
        str_maps = sorted(prefix for prefix, _ in _STR_MAPS.values() if f"{prefix}_" in code)
        header = [f'#include "{prefix}.h"' for prefix in str_maps if prefix not in _INSTANCE_STR_MAPS]
        header += typedefs
        for prefix in str_maps:
            if prefix in _INSTANCE_STR_MAPS:
                value = next(v for p, v in _STR_MAPS.values() if p == prefix)
                header += [
                    f"#define MGEN_STR_MAP_T {prefix}",
                    f"#define MGEN_STR_MAP_V {value}",
                    '#include "multigen_str_map.h"',
                ]
        drops, struct_drops = self._drop_definitions(code)
        header += drops[0]
        containers += drops[1]
        parts[drops_at:drops_at] = struct_drops
        parts[declarations_at:declarations_at] = header + containers

        return _widen_python_int("\n".join(parts))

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
                        "only constants bound once, definitions and imports are"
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
                if method_name in ["upper", "lower", "strip", "find", "replace", "split"]:
                    # For pre-scan, we're more liberal - assume any call to these methods is a string method
                    self.includes_needed.add('#include "multigen_string_ops.h"')
                    break  # Only need to add it once

        for child in ast.walk(node):
            if isinstance(child, ast.JoinedStr):
                self.includes_needed.add('#include "multigen_string_ops.h"')
                self.includes_needed.add("#include <string.h>")
                break

    def _detect_asserts(self, node: ast.AST) -> bool:
        """Check if module uses assert statements.

        Args:
            node: AST node to scan

        Returns:
            True if assert statements are found
        """
        for child in ast.walk(node):
            if isinstance(child, ast.Assert):
                return True
        return False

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

        # Add assert.h if asserts are used
        if hasattr(self, "uses_asserts") and self.uses_asserts:
            includes.append("#include <assert.h>")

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
            for c_type in [*(t.c_type for t in self.inferred_types.values()), *self.variable_context.values()]
            if c_type.startswith(("vec_", "map_", "set_"))
        } | self._used_containers
        for c_type in c_types_used:
            _refuse_unsupported_map(c_type)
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
                declarations.extend(
                    [
                        f"#define i_type {c_type}",
                        # keypro: the list owns its strings, so clone copies them and drop frees them.
                        "#define i_keypro cstr" if c_type == "vec_cstr" else f"#define i_key {element_type}",
                        '#include "stc/vec.h"',
                        "#undef i_type",
                        "#undef i_key",
                        "",
                    ]
                )
            elif c_type.startswith("map_"):
                # Parse key and value types from "map_key_val" format
                parts = c_type[4:].split("_", 1)  # Remove "map_" and split
                if len(parts) == 2:
                    key_type, val_type = parts
                    val_type = _INSTANCE_MAP_VALUES.get(c_type, val_type)
                    # Handle special case of string keys - use vanilla C implementation
                    if key_type == "str":
                        # Skip - will use multigen_str_int_map_t* directly, no STC needed
                        # The type mapping and includes are handled elsewhere
                        pass
                    else:
                        # Insertion-ordered, as Python dicts are; the hmap maps each key to its entry.
                        declarations.extend(
                            [
                                f"#define i_type {c_type}_index",
                                f"#define i_key {key_type}",
                                "#define i_val intptr_t",
                                *_DOUBLE_KEY_HASH.get(key_type, []),
                                '#include "stc/hmap.h"',
                                f"#define MGEN_ODICT_T {c_type}",
                                f"#define MGEN_ODICT_K {key_type}",
                                f"#define MGEN_ODICT_V {val_type}",
                                '#include "multigen_odict.h"',
                                "",
                            ]
                        )
            elif c_type == "set_str":
                # keypro: the set owns cstr keys and looks them up by const char*.
                declarations += ["#define i_type set_str", "#define i_keypro cstr", '#include "stc/hset.h"', ""]
            elif c_type.startswith("set_"):
                # Extract element type
                element_type = c_type[4:]  # Remove "set_"
                declarations.extend(
                    [
                        f"#define i_type {c_type}",
                        f"#define i_key {element_type}",
                        *_DOUBLE_KEY_HASH.get(element_type, []),
                        '#include "stc/hset.h"',
                        "#undef i_type",
                        "#undef i_key",
                        "",
                    ]
                )

        return declarations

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
        self._ref_param_names[node.name] = [name if is_ref else None for _, name, is_ref in params]
        refs = {name for _, name, is_ref in params if is_ref}
        _refuse_rebound_ref_params(node, refs)
        self._refuse_mutated_and_rebound_params(node, [(c_type, name) for c_type, name, _ in params])
        try_assigned = _names_assigned_in_try(node)
        for c_type, name, _ in params:
            self.variable_context[name] = c_type
        gen_vec_type = return_type
        if is_generator:
            self._current_gen_vec_type = gen_vec_type

        # Convert function body
        body_lines: list[str] = []

        # For generators, inject accumulator at start
        if is_generator:
            body_lines.append(f"{gen_vec_type} __mgen_result = {gen_vec_type}_init();")

        declarations_at = len(body_lines)
        for stmt in node.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines[declarations_at:declarations_at] = self._scope_lines(
            [(c_type, name) for c_type, name, _ in params], body_lines
        )

        body_lines = [_qualify_try_assigned(line, try_assigned) for line in body_lines]
        body_lines = _alias_ref_params(_escape_struct_locals(body_lines, node), refs)
        refuse_aliasing(node, self)

        # For generators, add return at end
        if is_generator:
            body_lines.append("return __mgen_result;")

        # Format function
        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)

        self.current_function = None
        self.current_function_ast = None
        if is_generator:
            self._current_gen_vec_type = ""
        return f"{signature} {{\n{body}\n}}"

    def _rebinds_str_param(self, node: ast.FunctionDef, c_type: str, name: str) -> bool:
        """Report whether a function rebinds a str parameter, which then becomes a local with its own copy."""
        return c_type == "char*" and any(
            isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Store) for n in ast.walk(node)
        )

    def _scope_lines(self, params: list[tuple[str, str]], body: list[str]) -> list[str]:
        """Return a function's first lines: its scope if it makes temporaries, owned parameters, hoisted locals."""
        lines = []
        for c_type, name in params:
            if self.current_function_ast and self._rebinds_str_param(self.current_function_ast, c_type, name):
                lines += [f"char* {name} = multigen_strdup({name}__arg);", f"MGEN_OWN({name}, mgen_str_drop);"]
        lines += self._hoisted_decls
        if any("__mgen_scope" in line for line in body):
            lines.insert(0, "MGEN_SCOPE;")
        return lines

    def _set_str(self, slot: str, value: str) -> str:
        """Return a statement storing a str in a slot that owns its text."""
        return f"mgen_str_set(&{slot}, {value}, __mgen_scope.mark);"

    def _declare_str(self, name: str, value: str | None) -> str:
        """Return the declaration of a str local that owns its text."""
        first = f"mgen_str_own({value}, __mgen_scope.mark)" if value is not None else "NULL"
        return f"char* {name} = {first};\nMGEN_OWN({name}, mgen_str_drop);"

    def _drop_definitions(self, code: str) -> tuple[tuple[list[str], list[str]], list[str]]:
        """Define the functions `code` frees with: for runtime maps, for containers, and those that need the structs."""
        maps: list[str] = []
        flat: list[str] = []
        structs: list[str] = []
        prototypes: list[str] = []
        prefixes = {prefix for prefix, _ in _STR_MAPS.values()}
        pending, seen = [code], {"multigen_string_array_drop_object"}
        while pending:
            for name, kind in sorted(set(re.findall(r"\b(\w+)_drop_(object|rows|members)\b", pending.pop()))):
                if (function := f"{name}_drop_{kind}") in seen:
                    continue
                seen.add(function)
                if name in prefixes:
                    maps.append(f"MGEN_DROP_MAP({name})")
                elif kind == "object" and name not in self.defined_structs:
                    flat.append(f"MGEN_DROP_VALUE({name})")
                else:
                    prototypes.append(f"static void {function}(void* object);")
                    structs.append(self._drop_elements(name, kind) if kind != "object" else self._drop_struct(name))
                    pending.append(structs[-1])
        return (maps, flat), [*prototypes, *structs, ""] if structs else []

    def _drop_elements(self, c_type: str, kind: str) -> str:
        """Define the function that frees a list and the rows or instances in it."""
        element = _vec_row(c_type) if kind == "rows" else _ELEMENT_OF_CONTAINER[c_type].rstrip("*")
        return (
            f"static void {c_type}_drop_{kind}(void* object) {{\n"
            f"    {c_type}* list = ({c_type}*)object;\n"
            f"    for (size_t i = 0; i < (size_t){c_type}_size(list); i++) {element}_drop_object(&list->data[i]);\n"
            f"    {c_type}_drop(list);\n}}"
        )

    def _drop_struct(self, class_name: str) -> str:
        """Define the function that frees an instance and the fields that own what they hold."""
        lines = []
        for field, c_type in self.defined_structs[class_name]["instance_vars"].items():
            if c_type == "char*":
                lines.append(f"free(obj->{field});")
            elif drop := self._field_drop(field, c_type):
                lines.append(f"{drop}(&obj->{field});")
        body = "".join(f"    {line}\n" for line in ["if (!obj) return;", *lines, "free(obj);"])
        return (
            f"static void {class_name}_drop_object(void* object) {{\n"
            f"    {class_name}* obj = *({class_name}**)object;\n{body}}}"
        )

    def _ownership_kinds(self, c_type: str) -> list[tuple[str, str]]:
        """Return the (kind of ownership, function that frees it) a type allows, the most thorough first."""
        if found := _str_map(c_type):
            return [("flat", f"{found[0]}_drop_object")]
        if c_type == "multigen_string_array_t*":
            return [("flat", "multigen_string_array_drop_object")]
        if c_type.endswith("*"):
            return [("instance", f"{c_type[:-1]}_drop_object")] if c_type[:-1] in self._shared_classes else []
        if not c_type.startswith(("vec_", "map_", "set_")):
            return []
        flat = [("flat", f"{c_type}_drop_object")]
        if c_type.startswith("vec_") and c_type.endswith("_ptr"):
            return [("members", f"{c_type}_drop_members"), *flat]
        return [("rows", f"{c_type}_drop_rows"), *flat] if _vec_row(c_type) else flat

    def _field_drop(self, attr: str, c_type: str) -> str | None:
        """Return the function that frees what a field owns, or None if something else may hold it."""
        return next((d for kind, d in self._ownership_kinds(c_type) if self._ownership.owns_field(attr, kind)), None)

    def _local_drop(self, name: str) -> str | None:
        """Return the function that frees what a local owns, or None if something else may hold it."""
        kinds = self._ownership_kinds(self.variable_context.get(name, ""))
        return next((drop for kind, drop in kinds if name in self._owners.get(kind, ())), None)

    def _own(self, name: str) -> str | None:
        """Return the statement that frees a local's container or instance with its scope, if the local owns it."""
        drop = self._local_drop(name)
        return f"MGEN_OWN({name}, {drop});" if drop else None

    def _with_owner(self, name: str, declaration: list[str]) -> str:
        """Join a container's declaration and the statements that fill it, registering its owner between them."""
        owner = self._own(name)
        return "\n".join([declaration[0], owner, *declaration[1:]] if owner else declaration)

    def _replace_container(self, name: str, value: str) -> str:
        """Return a statement rebinding a container or instance local; an owner frees the old one."""
        c_type = self.variable_context[name]
        found = _str_map(c_type)
        decl_type = f"{found[0]}_t*" if found else c_type
        if value == "{0}":
            value = f"{found[0]}_new()" if found else f"({c_type}){{0}}"
        if (drop := self._local_drop(name)) is None:
            return f"{name} = {value};"
        new = self._generate_temp_var_name("new")
        return f"{{ {decl_type} {new} = {value}; {drop}(&{name}); {name} = {new}; }}"

    def _is_fresh(self, expr: ast.expr, kind: str) -> bool:
        """Report whether an expression builds an object that no local, field or element holds."""
        if isinstance(expr, ast.Name):
            return expr.id in self._fresh_holds and self._is_fresh(self._fresh_holds[expr.id], kind)
        return self._ownership.is_fresh(expr, kind)

    def _borrow(
        self, expr: ast.expr, code: str, c_type: str | None = None, call: ast.Call | None = None, index: int = 0
    ) -> str:
        """Return an operand that its user only reads; a new object is freed with the statement.

        With `call`, the user is a function that may keep its argument at `index`, which then stays.
        """
        if not any(self._is_fresh(expr, kind) for kind in KINDS):
            return code
        c_type = c_type or self._value_type(expr)
        drop = next(
            (
                drop
                for kind, drop in self._ownership_kinds(c_type)
                if self._is_fresh(expr, kind) and not (call and self._ownership.keeps(call, index, kind))
            ),
            None,
        )
        if drop is None or code == "{0}":
            return code
        found = _str_map(c_type)
        decl_type = f"{found[0]}_t*" if found else c_type
        held = self._generate_temp_var_name("held")
        return f"({{ {decl_type}* {held} = mgen_temps_hold(sizeof *{held}, {drop}); *{held} = {code}; *{held}; }})"

    def _borrow_as(self, expr: ast.expr, code: str, c_type: str, call: ast.Call, index: int) -> str:
        """Borrow a call's argument, already coerced to c_type; coercing a split() result builds a new list."""
        if c_type == "vec_cstr" and self._value_type(expr) == "multigen_string_array_t*":
            expr = ast.List([], ast.Load())
        return self._borrow(expr, code, c_type, call, index)

    def _owns_str(self, name: str) -> bool:
        """Report whether a local is a str that owns its text."""
        return name in self._owned_strs and self.variable_context.get(name) == "char*"

    def _annotation_c_type(self, annotation: ast.expr | None) -> str:
        """Return the C type of a parameter or return annotation; a missing one is int."""
        py_type = self._get_type_annotation(annotation) if annotation else "int"
        c_type = self.type_mapping.get(py_type) or self.type_engine._map_python_to_c_type(py_type)
        # The runtime's string-keyed map is held by pointer.
        return f"{found[0]}_t*" if (found := _str_map(c_type)) else c_type

    def _function_signature(self, node: ast.FunctionDef) -> tuple[str, str, list[tuple[str, str, bool]]]:
        """Return a free function's C signature, return type, and (c_type, name, by_pointer) params."""
        # Build parameter list
        params: list[tuple[str, str, bool]] = []
        declared: list[str] = []
        try_assigned = _names_assigned_in_try(node)
        for arg in node.args.args:
            c_type = self._annotation_c_type(arg.annotation)
            # Check if this parameter is detected as a nested container
            if arg.arg in self.nested_containers and c_type == "vec_int":
                c_type = "vec_vec_int"

            is_ref = self._is_ref_param(node.name, arg.arg, c_type)
            params.append((c_type, arg.arg, is_ref))
            if is_ref:
                # Containers are structs passed by value; growth in the callee
                # would be lost. Copy in, and write back before every return.
                declared.append(f"{c_type}* {arg.arg}__ref")
            else:
                qualifier = "volatile " if arg.arg in try_assigned and c_type in _VOLATILE_SCALARS else ""
                if self._rebinds_str_param(node, c_type, arg.arg):
                    declared.append(f"char* {arg.arg}__arg")
                else:
                    declared.append(f"{qualifier}{c_type} {arg.arg}")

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

        params_str = ", ".join(declared) if declared else "void"
        return f"{return_type} {node.name}({params_str})", return_type, params

    def _record_used_containers(self) -> None:
        """Add the container types of the current function's locals to the module's declarations."""
        self._used_containers.update(
            c_type for c_type in self.variable_context.values() if c_type.startswith(("vec_", "map_", "set_"))
        )

    def _enter_function_scope(self, node: ast.FunctionDef) -> None:
        """Reset name state: a local of one function must not type or declare a name in another."""
        self._record_used_containers()
        # A name the function binds is local throughout it, so the module constant is hidden.
        bound = {n.id for n in ast.walk(node) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)}
        bound |= {a.arg for a in ast.walk(node.args) if isinstance(a, ast.arg)}
        self.variable_context = {k: v for k, v in self._module_constants.items() if k not in bound}
        self._temp_var_counters = {}
        self.inferred_types = EnhancedTypeInferenceEngine().analyze_module(ast.Module(body=[node], type_ignores=[]))
        self._hold_shared_classes()
        self._outliving_targets = _outliving_loop_targets(node)
        self._hoist = _names_needing_hoist(node) | self._outliving_targets
        self._hoisted_decls = []
        self._hoist_declared = {}
        self._owned_strs = _owned_str_names(node, self._outliving_targets)
        self._owners = {kind: self._ownership.owners(node, kind) for kind in KINDS}
        self._fresh_holds = {}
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
            decl_type = f"{found[0]}_t*" if (found := _str_map(c_type)) else c_type
            empty = "NULL" if decl_type.endswith("*") else "{0}"
            self._hoisted_decls.append(f"{decl_type} {name} = {empty};")
            if owner := self._own(name):
                self._hoisted_decls.append(owner)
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
        return self._assign_hoisted_container(name, c_type, declaration)

    def _assign_hoisted_container(self, name: str, c_type: str, declaration: str) -> str:
        """Turn the first line of a container's declaration into an assignment to its hoisted local."""
        if name not in self._hoist_declared:
            self._declare_hoisted(name, c_type, "")
        decl_type = f"{found[0]}_t*" if (found := _str_map(c_type)) else c_type
        first, _, rest = declaration.partition("\n")
        prefix = f"{decl_type} {name} = "
        if not first.startswith(prefix):
            raise UnsupportedFeatureError(f"'{name}' is first assigned inside a block and used outside it")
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
            code = self._convert_statement_at(stmt)
        leaves = isinstance(stmt, (ast.Return, ast.Raise, ast.Break, ast.Continue))
        yields = isinstance(stmt, ast.Expr) and isinstance(stmt.value, (ast.Yield, ast.YieldFrom))
        if leaves or yields or not self._allocates.search(code):
            return code
        return f"{code}\n{_RELEASE}"

    def _convert_statement_at(self, stmt: ast.stmt) -> str:
        self._refuse_bool_elements(stmt)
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
        return f"{gen_vec_type}_push(&__mgen_result, {value});"

    def _convert_yield_from(self, node: ast.YieldFrom) -> str:
        """Convert yield from to extend accumulator with iterable."""
        gen_vec_type = getattr(self, "_current_gen_vec_type", "vec_int")
        # Handle range() specially - generate a counting loop
        if isinstance(node.value, ast.Call) and isinstance(node.value.func, ast.Name):
            if node.value.func.id == "range":
                prelude, header = self._range_loop("__mgen_yf", node.value, set())
                push = f"{gen_vec_type}_push(&__mgen_result, __mgen_yf);"
                return f"{{ {' '.join(prelude)} {header} {{ {push} }} }}"
        # For function calls and variables, loop over and push each element
        expr = self._convert_expression(node.value)
        return (
            f"{{ {gen_vec_type} __mgen_tmp = {expr}; "
            f"for (int __mgen_yf = 0; __mgen_yf < {gen_vec_type}_size(&__mgen_tmp); __mgen_yf++) {{ "
            f"{gen_vec_type}_push(&__mgen_result, {gen_vec_type}_get(&__mgen_tmp, __mgen_yf)); }} }}"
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
            # The type checker allows only `return` or `return None` in __init__.
            return f"{{ {leaving} {self._return_object} }}" if leaving else self._return_object
        if stmt.value is None:
            return f"{{ {leaving} return; }}" if leaving else "return;"

        ret_type = self.function_return_types.get(self.current_function or "", "int")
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
        elif isinstance(stmt.value, ast.Name) and self._local_drop(stmt.value.id) and not value_expr.startswith("("):
            moved = self._generate_temp_var_name("moved")
            empty = "NULL" if ret_type.endswith("*") else f"({ret_type}){{0}}"
            value_expr = f"({{ {ret_type} {moved} = {value_expr}; {value_expr} = {empty}; {moved}; }})"
        elif self._allocates.search(value_expr):
            value_expr = f"({{ (void)__mgen_scope; {value_expr}; }})"
        if leaving:
            # Evaluate the result first: it may raise, and it may read the parameters.
            return f"{{ {ret_type} __mgen_ret = {value_expr}; {leaving} return __mgen_ret; }}"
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
            if c_type is None and named[-1] not in self._shared_classes:
                with _located(node if isinstance(node, ast.stmt) else annotation):
                    raise UnsupportedFeatureError(
                        f"{ast.unparse(annotation)} holds the NamedTuple '{named[-1]}'; containers of NamedTuples "
                        "are not supported, use a class or dataclass"
                    )
            if c_type is None:
                with _located(node if isinstance(node, ast.stmt) else annotation):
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
        if element not in self._shared_classes:
            return None
        _register_instance_containers(element)
        if kind == "list" and len(names) == 1:
            return f"vec_{element}_ptr"
        if kind == "dict" and len(names) == 2 and names[0] in ("int", "str"):
            return f"map_{names[0]}_{element}_ptr"
        return None

    def _path_c_type(self, path: Path) -> str | None:
        """Return the C type of the value a path names in the current function, if known."""
        c_type = self.variable_context.get(path[0])
        for step in path[1:]:
            if c_type is None:
                return None
            if step == ELEMENT:
                c_type = _subscript_type(c_type) or (_vec_row(c_type) if c_type.startswith("vec_") else None)
            else:
                struct = self.defined_structs.get(c_type.rstrip("*"))
                c_type = struct["attributes"].get(step) if struct else None
        return c_type

    def alias_kind(self, path: Path) -> str | None:
        """Return "vec", "map" or "set" for a path whose value C copies but Python shares, else None."""
        c_type = self._path_c_type(path)
        if c_type is None or c_type in _VOLATILE_SCALARS:
            return None
        if c_type.rstrip("*") in self.defined_structs:
            # A shared class is held by pointer, as Python holds it; a NamedTuple cannot change.
            return None
        if c_type.endswith("*") or _str_map(c_type):
            return None  # The runtime's str-keyed maps and string arrays are already shared by pointer.
        for prefix, kind in (("vec_", "vec"), ("map_", "map"), ("set_", "set")):
            if c_type.startswith(prefix):
                return kind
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

    def instance_fields(self, path: Path) -> list[Path]:
        """Return the paths of the container fields an instance path reaches, through nested instances too."""
        found: list[Path] = []
        pending, seen = [path], set()
        while pending:
            current = pending.pop()
            struct = (self._path_c_type(current) or "").rstrip("*")
            if struct not in self.defined_structs or struct in seen:
                continue
            seen.add(struct)
            for field in self.defined_structs[struct]["attributes"]:
                pending.append((*current, field))
                if self.alias_kind((*current, field)):
                    found.append((*current, field))
        return found

    def instance_split(self, path: Path) -> tuple[str, Path] | None:
        """Return (class, rest) for the deepest shared instance on a path, as ("B", ("items",)) for a.items."""
        for end in range(len(path) - 1, 0, -1):
            c_type = self._path_c_type(path[:end]) or ""
            if c_type.endswith("*") and c_type[:-1] in self._shared_classes:
                return c_type[:-1], path[end:]
        return None

    def class_reaches(self, outer: str, inner: str) -> bool:
        """Report whether an instance of `outer` is, or reaches through its fields, an instance of `inner`."""
        pending, seen = [outer], set()
        while pending:
            current = pending.pop()
            if current == inner:
                return True
            if current in seen or current not in self.defined_structs:
                continue
            seen.add(current)
            for c_type in self.defined_structs[current]["attributes"].values():
                held = c_type.rstrip("*")
                element = (_subscript_type(c_type) or "").rstrip("*")
                pending.extend(name for name in (held, element) if name in self._shared_classes)
        return False

    def instance_class(self, path: Path) -> str | None:
        """Return the shared class a path holds a pointer to, else None."""
        c_type = self._path_c_type(path) or ""
        return c_type[:-1] if c_type.endswith("*") and c_type[:-1] in self._shared_classes else None

    def changed_instances(self, call: ast.Call) -> set[int]:
        """Return the positions of instance arguments a call may change; -1 is the receiver."""
        changed = set()
        if isinstance(call.func, ast.Attribute) and self._holds_struct(call.func.value) and self.mutates_receiver(call):
            changed.add(-1)
        c_name = self._callee_c_name(call)
        if c_name in self._callable_params:
            names = self._callable_params[c_name]
            mutated = self._struct_ref_params.get(c_name, set())
            changed |= {i for i, name in enumerate(names) if name in mutated}
        return changed

    def mutates_receiver(self, call: ast.Call) -> bool:
        """Report whether a method call may mutate its receiver; an unresolved method may."""
        if not isinstance(call.func, ast.Attribute):
            return False
        c_name = self._callee_c_name(call)
        if c_name is None or c_name not in self._struct_ref_params:
            return True
        return RECEIVER in self._struct_ref_params[c_name]

    def mutating_positions(self, call: ast.Call) -> set[int]:
        """Return the argument positions a call's callee takes by pointer to mutate."""
        c_name = self._callee_c_name(call)
        names = self._ref_param_names.get(c_name, []) if c_name else []
        return {index for index, name in enumerate(names) if name is not None}

    def call_captures(self, call: ast.Call) -> bool:
        """Report whether a call may return or store one of its arguments or its receiver."""
        if isinstance(call.func, ast.Name) and (info := self.defined_structs.get(call.func.id)) is not None:
            if info.get("is_dataclass") or info.get("is_namedtuple"):
                # The generated constructor copies each argument into a field.
                return any(
                    t.rstrip("*") in self.defined_structs or t.startswith(("vec_", "map_", "set_"))
                    for t in info["instance_vars"].values()
                )
        c_name = self._callee_c_name(call)
        return c_name is not None and c_name in self._capturing

    def _capturing_callables(self, module: ast.Module) -> set[str]:
        """Return the C names of functions and methods that return or store a parameter, or part of one."""
        callables: list[tuple[str, ast.FunctionDef, list[ast.arg], str]] = []
        for stmt in module.body:
            if isinstance(stmt, ast.FunctionDef):
                callables.append((stmt.name, stmt, stmt.args.args, ""))
            elif isinstance(stmt, ast.ClassDef):
                for method in self._extract_methods(stmt):
                    callables.append((self._method_c_name(stmt.name, method), method, method.args.args, stmt.name))
        capturing = set()
        for c_name, func, args, owner in callables:
            shared = {a.arg for a in args} | {
                t.id
                for node in ast.walk(func)
                if isinstance(node, ast.For)
                for t in [node.target]
                if isinstance(t, ast.Name)
            }
            for node in ast.walk(func):
                if isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
                    targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                    if any(isinstance(t, ast.Name) for t in targets) and path_of(node.value) is not None:
                        shared |= {t.id for t in targets if isinstance(t, ast.Name)}
            for node in ast.walk(func):
                values: list[ast.expr] = []
                if isinstance(node, ast.Return) and node.value is not None:
                    values = [node.value]
                elif isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
                    targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                    if any(isinstance(t, (ast.Attribute, ast.Subscript)) for t in targets):
                        values = [node.value]
                elif (
                    isinstance(node, ast.Call)
                    and isinstance(node.func, ast.Attribute)
                    and node.func.attr in ("append", "insert", "add")
                ):
                    values = list(node.args[-1:])
                for value in values:
                    for source in [value, *getattr(value, "elts", [])]:
                        path = path_of(source)
                        if (
                            path is not None
                            and path[0] in shared
                            and not _is_scalar_annotation(func, path[0])
                            and not self._stores_no_header(func, owner, path)
                        ):
                            capturing.add(c_name)
        return capturing

    def _stores_no_header(self, func: ast.FunctionDef, owner: str, path: Path) -> bool:
        """Report whether a parameter path holds a scalar or an instance pointer, which a copy cannot split.

        The type is followed from the parameter's annotation (or the method's class for `self`) through fields;
        an unknown type is treated as a container.
        """
        params = {a.arg: a for a in func.args.args}
        if path[0] == "self" and owner and func.args.args and func.args.args[0].arg == "self":
            c_type = f"{owner}*"
        elif path[0] in params and params[path[0]].annotation is not None:
            c_type = self._annotation_c_type(params[path[0]].annotation)
        else:
            return False
        for step in path[1:]:
            if step == ELEMENT:
                c_type = _subscript_type(c_type) or ""
            elif (cls := c_type.rstrip("*")) in self.defined_structs:
                c_type = self.defined_structs[cls]["attributes"].get(step, "")
            else:
                return False
        return c_type in _SCALAR_TYPES or (c_type.endswith("*") and c_type[:-1] in self._shared_classes)

    def _is_ref_param(self, func: str, param: str, c_type: str) -> bool:
        """Report whether a container parameter is mutated in place and so passed by pointer."""
        is_container = c_type.startswith(("vec_", "map_", "set_")) and not c_type.endswith("*")
        return is_container and param in self.mutated_params.get(func, set())

    def _refuse_mutated_and_rebound_params(self, function: ast.FunctionDef, params: list[tuple[str, str]]) -> None:
        """Apply _refuse_mutated_and_rebound to a callable's (c_type, name) parameters."""
        containers = {n for t, n in params if t.startswith(("vec_", "map_", "set_")) and not t.endswith("*")}
        # A class instance is a pointer: rebinding the parameter leaves the caller's object, as in Python.
        _refuse_mutated_and_rebound(function, containers)

    def _convert_subscript_store(self, stmt: ast.Assign, target: ast.Subscript) -> str:
        """Convert `d[k] = v`, `xs[i] = v` or `m[i][j] = v`."""
        index = self._convert_expression(target.slice)
        value_expr = self._convert_expression(stmt.value)

        # Check if this is a nested subscript (e.g., result[i][j] = value)
        if isinstance(target.value, ast.Subscript):
            # Nested subscript assignment
            inner_index = self._convert_expression(target.value.slice)
            if isinstance(target.value.value, (ast.Name, ast.Attribute)):
                var_name = self._convert_expression(target.value.value)
                c_type = self._held_type(target.value.value)

                if c_type == "vec_vec_int":
                    # Both indices are checked and may be negative, as in Python.
                    row = f"vec_vec_int_at(&{var_name}, multigen_index({inner_index}, vec_vec_int_size(&{var_name})))"
                    return (
                        f"{{ vec_int* __mgen_row = (vec_int*){row}; "
                        f"__mgen_row->data[multigen_store_index({index}, vec_int_size(__mgen_row))] = {value_expr}; }}"
                    )
                else:
                    # Variable not properly typed as nested container
                    raise UnsupportedFeatureError(
                        f"2D subscript assignment requires variable '{ast.unparse(target.value.value)}' to be vec_vec_int, got: {c_type}"
                    )
            else:
                raise UnsupportedFeatureError("Nested subscript assignment only supported for simple variables")

        # Single subscript assignment
        obj = self._convert_expression(target.value)

        # Determine container type
        if isinstance(target.value, (ast.Name, ast.Attribute)):
            c_type = self._held_type(target.value)

            if c_type:
                self._refuse_mistyped(stmt.value, _literal_slots(c_type)[1] or "")
                if c_type.startswith("map_"):
                    self._refuse_mistyped(target.slice, _literal_slots(c_type)[0] or "")
                if found := _str_map(c_type):
                    return f"{found[0]}_insert({obj}, {index}, {value_expr});"
                elif c_type.startswith("map_"):
                    # d[k] = v replaces the value of an existing key.
                    return f"{c_type}_insert_or_assign(&{obj}, {index}, {value_expr});"
                elif c_type.startswith("vec_"):
                    # The index is checked and may be negative, as in Python.
                    slot = f"{obj}.data[multigen_store_index({index}, {c_type}_size(&{obj}))]"
                    if c_type in _CSTR_CONTAINERS:
                        return f"cstr_assign(&{slot}, {value_expr});"
                    return f"{slot} = {value_expr};"

        raise UnsupportedFeatureError("Subscript assignment not supported for this container type")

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
                if self._ownership_kinds(self.variable_context[var_name]):
                    return self._replace_container(var_name, value_expr)
                return f"{var_name} = {value_expr};"
            else:
                # New variable - infer type. A constructor call or a typed field names its type outright.
                value_type = self._known_type(stmt.value) or ""
                if value_type.rstrip("*") in self.defined_structs or (
                    isinstance(stmt.value, ast.Attribute) and self._attribute_type(stmt.value)
                ):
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
                if found := _str_map(inferred_type):
                    # String-keyed maps are the runtime's map, held by pointer; only `{}` builds a new one.
                    fresh = value_expr == "{0}"
                    declaration = f"{found[0]}_t* {var_name} = {f'{found[0]}_new()' if fresh else value_expr};"
                else:
                    declaration = f"{inferred_type} {var_name} = {value_expr};"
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

            # Check if the value expression has a more specific type than the annotation
            # (e.g., words: list = text.split() should be multigen_string_array_t*, not vec_int)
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
                if value_type == "multigen_string_array_t*" and ast.unparse(stmt.annotation) == "list[str]":
                    c_type = "vec_cstr"  # As a list[str] parameter or return holds it; converted below.
                elif value_type in ["multigen_string_array_t*", "char*"] and type_annotation == "list":
                    c_type = value_type
                elif value_type.startswith(("map_", "vec_", "set_", "multigen_")) and value_type != "vec_int":
                    # Use specific STC type or multigen custom type if not the generic default
                    c_type = value_type
                if c_type and isinstance(stmt.value, _LITERALS):
                    # The literal branches below build a string-keyed map from its map_str_ name.
                    c_type = _canonical_type(c_type)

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
                    # Special case for map_str_int: use pointer type
                    if found := _str_map(c_type):
                        # Empty dict initialization
                        if value_expr == "{0}" or "Dict" in value_expr:
                            return f"{found[0]}_t* {var_name} = {found[0]}_new();{owner}"
                        else:
                            return f"{found[0]}_t* {var_name} = {value_expr};{owner}"
                    if self._owns_str(var_name):
                        return self._declare_str(var_name, value_expr)
                    return f"{c_type} {var_name} = {value_expr};{owner}"
            else:
                # Declaration without initialization
                if found := _str_map(c_type):
                    return f"{found[0]}_t* {var_name} = NULL;"
                if self._owns_str(var_name):
                    return self._declare_str(var_name, None)
                return f"{c_type} {var_name};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute annotation supported")

    def _assign_field(self, target: ast.Attribute, value: ast.expr, c_type: str) -> str:
        """Assign `obj.field = value`; a container literal is built in a temporary first."""
        if isinstance(value, _LITERALS):
            self._refuse_mistyped(value, c_type)
        field = self._member(target.value, self._convert_expression(target.value), target.attr)
        temp = self._generate_temp_var_name("field")
        drop = self._field_drop(target.attr, c_type)
        if (built := self._literal_init(c_type, temp, value)) is not None:
            free = [f"{drop}(&{field});"] if drop else []
            return "\n".join(["{", *(f"    {line}" for line in [*built, *free, f"{field} = {temp};"]), "}"])
        value_expr = self._convert_expression(value)
        if not isinstance(value, _LITERALS):
            self._refuse_mistyped(value, c_type)
        if value_expr == "{0}":
            # set(): `{0}` initializes, but is not an expression to assign.
            found = _str_map(c_type)
            value_expr = f"{found[0]}_new()" if found else f"({c_type}){{0}}"
        if c_type == "char*":
            return self._set_str(field, value_expr)
        if drop:
            return f"{{ __typeof__({field}) {temp} = {value_expr}; {drop}(&{field}); {field} = {temp}; }}"
        return f"{field} = {value_expr};"

    def _literal_init(self, c_type: str, var_name: str, value: ast.expr) -> list[str] | None:
        """Return statements declaring `var_name` from a list, dict or set literal, else None."""
        if isinstance(value, ast.List) and c_type.startswith("vec_"):
            statements = [f"{c_type} {var_name} = {{0}};"]
            for element in value.elts:
                element_code = self._convert_expression(element)
                # vec_cstr holds STC cstr: a literal is wrapped, any other str is copied.
                if c_type == "vec_cstr":
                    literal = isinstance(element, ast.Constant)
                    element_code = f"cstr_lit({element_code})" if literal else f"cstr_from({element_code})"
                elif isinstance(element, ast.List) and not element.elts and (row := _vec_row(c_type)):
                    # An empty row: `{0}` initializes, but is not an expression to push.
                    element_code = f"({row}){{0}}"
                statements.append(f"{c_type}_push(&{var_name}, {element_code});")
            return statements
        if isinstance(value, ast.Dict) and (found := _str_map(c_type)):
            prefix = found[0]
            statements = [f"{prefix}_t* {var_name} = {prefix}_new();"]
            for key, item in zip(value.keys, value.values):
                if key is not None:
                    binds, (key, item) = self._bind_in_order([key, item])
                    key_code, value_code = self._convert_expression(key), self._convert_expression(item)
                    insert = f"{prefix}_insert({var_name}, {key_code}, {value_code});"
                    statements.append(f"{{ {' '.join(binds)} {insert} }}" if binds else insert)
            return statements
        if isinstance(value, ast.Dict) and c_type.startswith("map_"):
            statements = [f"{c_type} {var_name} = {{0}};"]
            for key, item in zip(value.keys, value.values):
                if key is not None:
                    binds, (key, item) = self._bind_in_order([key, item])
                    key_code, value_code = self._convert_expression(key), self._convert_expression(item)
                    insert = f"{c_type}_insert_or_assign(&{var_name}, {key_code}, {value_code});"
                    statements.append(f"{{ {' '.join(binds)} {insert} }}" if binds else insert)
            return statements
        if isinstance(value, ast.Set) and c_type.startswith("set_"):
            statements = [f"{c_type} {var_name} = {{0}};"]
            for element in value.elts:
                statements.append(f"{self._set_add(c_type, var_name, self._convert_expression(element))};")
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
            if target_type == "char*" or _is_container_type(target_type):
                lvalue = self._convert_expression(loaded)
                if not isinstance(stmt.op, ast.Add):
                    raise UnsupportedFeatureError(f"{ast.unparse(stmt)} is not supported on a {target_type}")
                if target_type == "char*":
                    return self._set_str(
                        lvalue, f"multigen_str_concat({lvalue}, {self._convert_expression(stmt.value)})"
                    )
                # A clone of the right side first: `xs += xs` would read storage the pushes reallocate.
                return f"{self._list_extend(lvalue, target_type, stmt.value)};"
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
        place = self._pin(target, steps)
        old = self._hold(place, steps)
        value = ast.copy_location(ast.BinOp(old, stmt.op, stmt.value), stmt)
        with self._naming_operands([target], [old]):
            store = self._convert_assignment(ast.copy_location(ast.Assign([place], value), stmt))
        return f"{{ {' '.join(steps)} {store} }}"

    def _augment_subscript(self, stmt: ast.AugAssign, target: ast.Subscript) -> str:
        """Convert `t[k] op= v` to a store of `old op v`, with `old = t[k]` read before `v`, as Python does."""
        shown = ast.unparse(stmt)

        # C evaluates the container and key twice: to read, and to store after the value.
        if _may_have_effects(target):
            raise UnsupportedFeatureError(f"{shown}: bind the container and key to variables first")
        plain = isinstance(target.value, ast.Name) and isinstance(target.slice, (ast.Name, ast.Constant))
        if not plain and _may_have_effects(stmt.value):
            # The call could change a field or row the target names, which Python read before it.
            raise UnsupportedFeatureError(f"{shown}: bind the right side to a variable first")
        load = ast.copy_location(ast.Subscript(target.value, target.slice, ast.Load()), target)
        c_type = self._subscript_c_type(load) or ""
        if not c_type or _is_container_type(c_type):
            raise UnsupportedFeatureError(f"{shown} is not supported on a {_python_type(c_type) or 'value'} element")
        old = self._generate_temp_var_name("old")
        value = ast.copy_location(ast.BinOp(ast.Name(old, ast.Load()), stmt.op, stmt.value), stmt)
        store = ast.copy_location(ast.Assign([target], value), stmt)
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
        if (ordered := self._convert_in_order(expr)) is not None:
            return ordered
        if isinstance(expr, ast.Constant):
            return self._convert_constant(expr)
        elif isinstance(expr, ast.Name):
            math_name = self._math_name(expr)
            if expr.id in self._caught_names:
                return f"mgen_caught_text(&{self._caught_names[expr.id]})"
            return self._math_constant(math_name) if math_name else expr.id
        elif isinstance(expr, ast.BinOp):
            return self._convert_binary_op(expr)
        elif isinstance(expr, ast.UnaryOp):
            return self._convert_unary_op(expr)
        elif isinstance(expr, ast.Compare):
            return self._convert_compare(expr)
        elif isinstance(expr, ast.BoolOp):
            return self._convert_boolop(expr)
        elif isinstance(expr, ast.IfExp):
            return self._convert_if_exp(expr)
        elif isinstance(expr, ast.Call):
            return self._convert_call(expr)
        elif isinstance(expr, ast.Attribute):
            return self._convert_attribute(expr)
        elif isinstance(expr, ast.Subscript):
            return self._convert_subscript(expr)
        elif isinstance(expr, ast.ListComp):
            return self._convert_list_comprehension(expr)
        elif isinstance(expr, ast.DictComp):
            return self._convert_dict_comprehension(expr)
        elif isinstance(expr, ast.SetComp):
            return self._convert_set_comprehension(expr)
        elif isinstance(expr, ast.List):
            return self._convert_list_literal(expr)
        elif isinstance(expr, ast.Dict):
            return self._convert_dict_literal(expr)
        elif isinstance(expr, ast.Set):
            return self._convert_set_literal(expr)
        elif isinstance(expr, ast.JoinedStr):
            return self._convert_f_string(expr)
        else:
            # A comment where a value belongs produces C that does not compile,
            # and the pipeline reported success for it. Refuse instead.
            raise UnsupportedFeatureError(f"Unsupported expression {type(expr).__name__}")

    def _convert_in_order(self, expr: ast.expr) -> str | None:
        """Convert an expression whose operands must run left to right, or return None if any order will do.

        C leaves the order of operands and call arguments unspecified: gcc runs arguments right to left on
        x86-64, clang left to right. Operands are bound to temporaries, which then stand for them in `expr`.
        """
        fields = self._unordered_operands(expr)
        nodes = [node for node, _ in fields]
        binds, bound = self._bind_in_order(nodes)
        if not binds:
            return None
        ordered = copy.copy(expr)
        for (_, replace), node in zip(fields, bound):
            replace(ordered, node)
        with self._naming_operands(nodes, bound):
            return f"({{ {' '.join(binds)} {self._convert_expression(ordered)}; }})"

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
            if isinstance(func, ast.Attribute) and not self._names_library(func) and not self._stable(func.value):

                def replace_receiver(new: Any, node: ast.expr) -> None:
                    new.func = copy.copy(new.func)
                    new.func.value = node

                operands.insert(0, (func.value, replace_receiver))
            return operands
        return []

    def _names_library(self, func: ast.Attribute) -> bool:
        """Report whether a call's attribute names a math, standard-library or file function."""
        return (
            self._math_name(func) is not None
            or self._stdlib_attribute(func) is not None
            or (isinstance(func.value, ast.Name) and func.value.id in self._open_files)
        )

    def _stable(self, expr: ast.expr) -> bool:
        """Report whether a container receiver has one address however its call's arguments run."""
        return isinstance(expr, ast.Name) or (
            isinstance(expr, ast.Attribute)
            and isinstance(expr.value, ast.Name)
            and _is_container_type(self._held_type(expr))
        )

    def _has_effects(self, expr: ast.expr) -> bool:
        """Report whether evaluating expr may print, change an object or call something that does."""
        return self._effects.in_expression(expr, self._is_string_type)

    def _is_container_place(self, expr: ast.expr) -> bool:
        """Report whether expr names a stored list, dict or set, which Python passes by reference."""
        if isinstance(expr, ast.Subscript) and isinstance(expr.slice, ast.Slice):
            return False
        return isinstance(expr, (ast.Name, ast.Attribute, ast.Subscript)) and _is_container_type(self._held_type(expr))

    def _bind_in_order(self, nodes: list[ast.expr], always: bool = False) -> tuple[list[str], list[ast.expr]]:
        """Return declarations that evaluate `nodes` in order, and the nodes to use after them.

        A node that no other's effects reach stays as it is. A stored container stays too, since Python reads
        it by reference, but the effects in its path are bound. `always` binds even a lone node with effects.
        """
        effects = [self._has_effects(node) for node in nodes]
        if not any(effects):
            return [], nodes
        last = max(index for index, found in enumerate(effects) if found)

        def fixed(node: ast.expr) -> bool:
            # No call can rebind a scalar or instance local.
            return (
                isinstance(node, ast.Constant)
                or _empty_call(node)
                or (isinstance(node, ast.Name) and not self._is_container_place(node))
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
            self._refuse_moving_place(node, nodes[index + 1 :])
            if not fixed(node):
                bound[index] = self._pin(node, binds) if self._is_container_place(node) else self._hold(node, binds)
        return binds, bound

    def _refuse_moving_place(self, node: ast.expr, later: list[ast.expr]) -> None:
        """Refuse a stored container that an operand run after it may replace or move: C would read another."""
        if not any(self._changes.in_expression(operand, self._is_string_type) for operand in later):
            return
        place = node
        while isinstance(place, ast.Attribute) and not self._ownership.is_rebound(place.attr):
            place = place.value
        if self._is_container_place(node) and not isinstance(place, ast.Name):
            raise UnsupportedFeatureError(
                f"{ast.unparse(node)} is read before an operand that may replace it: bind it to a variable first"
            )

    def _hold(self, node: ast.expr, binds: list[str]) -> ast.expr:
        """Append a declaration holding node's value to `binds`; return the temporary's name node."""
        c_type = self._value_type(node)
        if not c_type or c_type == "void":
            raise UnsupportedFeatureError(
                f"{ast.unparse(node)} must run before the operands after it: bind it to a variable first"
            )
        code = self._convert_expression(node)
        name = self._generate_temp_var_name("val")
        code = self._keep_str(node, code)
        binds.append(f"__auto_type {name} = {code};")
        self.variable_context[name] = c_type
        if any(self._is_fresh(node, kind) for kind, _ in self._ownership_kinds(c_type)):
            self._fresh_holds[name] = node
        return ast.copy_location(ast.Name(name, ast.Load()), node)

    def _keep_str(self, node: ast.expr, code: str) -> str:
        """Return a str operand's value as a temporary, so an operand run after it cannot free it."""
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
                or (isinstance(node, ast.Name) and node.id in self._borrowed_targets)
            )
            else code
            for node, code in zip(call.args, args)
        ]

    def _pin(self, place: ast.expr, binds: list[str]) -> ast.expr:
        """Bind the effects in the path to a stored value, in order; return the path without them."""
        if isinstance(place, ast.Name) or not self._has_effects(place):
            return place
        if isinstance(place, ast.Attribute):
            pinned: ast.expr = ast.Attribute(self._pin(place.value, binds), place.attr, place.ctx)
        elif isinstance(place, ast.Subscript) and not isinstance(place.slice, ast.Slice):
            value = self._pin(place.value, binds)
            index = self._hold(place.slice, binds) if self._has_effects(place.slice) else place.slice
            pinned = ast.Subscript(value, index, place.ctx)
        else:
            return self._hold(place, binds)
        return ast.copy_location(pinned, place)

    @contextmanager
    def _naming_operands(self, nodes: list[ast.expr], bound: list[ast.expr]) -> Iterator[None]:
        """Make a refusal name the user's operands, not the temporaries that stand for them."""
        try:
            yield
        except UnsupportedFeatureError as error:
            message = str(error)
            for node, name in zip(nodes, bound):
                if node is not name and isinstance(name, ast.Name):
                    message = re.sub(rf"\b{name.id}\b", lambda _, node=node: ast.unparse(node), message)  # type: ignore[misc]
            if message == str(error):
                raise
            raise UnsupportedFeatureError(message) from error

    def _store_in_order(self, stmt: ast.Assign, target: ast.Attribute | ast.Subscript) -> str | None:
        """Convert a store whose value, object and index must run in that order; None if any order will do."""
        value, place = stmt.value, target.value
        if not (self._has_effects(value) or self._has_effects(target)):
            return None
        steps: list[str] = []
        if isinstance(place, ast.Name) and not (isinstance(target, ast.Subscript) and self._has_effects(target.slice)):
            # The address of a field, or of a dict whose key is fixed, does not depend on the value.
            held = self._held_type(place)
            is_map = held.startswith("map_") or bool(_str_map(held))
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
            return f'"{escape_string_for_c_family(expr.value)}"'
        elif isinstance(expr.value, bool):
            return "true" if expr.value else "false"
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
            # str * int is valid Python, but not translated: refused here, as the constraint check refuses literals.
            allowed = isinstance(expr.op, ast.Add) and left == right == "char*"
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
        self._refuse_operand_types(expr)
        left = self._convert_expression(expr.left)
        right = self._convert_expression(expr.right)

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
            if not (isinstance(expr.op, ast.Add) and c_type.startswith("vec_")):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported: only list + list of one type is")
            result = self._generate_temp_var_name("concat")
            # Element by element: vec_cstr_clone copies each cstr's handle, not its buffer.
            extend = f"{self._list_extend(result, c_type, expr.left)}; {self._list_extend(result, c_type, expr.right)}"
            return f"({{ {c_type} {result} = {{0}}; {extend}; {result}; }})"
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

    def _is_int_operation(self, left: ast.expr, right: ast.expr) -> bool:
        """Report whether both operands are C ints (bool promotes to int)."""
        return self._is_int_expr(left) and self._is_int_expr(right)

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
        if isinstance(expr.value, (ast.Name, ast.Attribute, ast.Subscript)):
            container = self._held_type(expr.value)
        elif isinstance(expr.value, ast.Call):
            container = self._known_type(expr.value) or ""
        else:
            return None
        if found := _str_map(container):
            return found[1]
        if container in ("multigen_string_array_t*", "char*"):
            return "char*"
        if container and container.startswith("vec_"):
            element = container[4:]
            return _ELEMENT_OF_CONTAINER.get(container) or (element if element.startswith("vec_") else None)
        if container in _INSTANCE_MAP_VALUES:
            return _INSTANCE_MAP_VALUES[container]
        if container and container.startswith("map_"):
            value = container.rsplit("_", 1)[1]
            return {"int": "int", "double": "double", "str": "char*"}.get(value)
        return None

    def _is_float_operation(self, left: ast.expr, right: ast.expr) -> bool:
        """Report whether a numeric operation is done in double: one double operand suffices."""
        return self._is_float_expr(left) or self._is_float_expr(right)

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

    def _refuse_bool_elements(self, stmt: ast.stmt) -> None:
        """Refuse a bool stored in a container: containers hold it as an int, which prints 1, not True."""
        stored: list[ast.expr] = []
        for node in ast.walk(stmt):
            if isinstance(node, (ast.List, ast.Set)):
                stored.extend(node.elts)
            elif isinstance(node, (ast.ListComp, ast.SetComp)):
                stored.append(node.elt)
            elif isinstance(node, ast.DictComp):
                stored.extend([node.key, node.value])
            elif isinstance(node, ast.Dict):
                stored.extend(k for k in node.keys if k is not None)
                stored.extend(node.values)
            elif isinstance(node, (ast.Assign, ast.AnnAssign)):
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                for target in targets:
                    if isinstance(target, ast.Subscript) and node.value is not None:
                        stored.extend([target.slice, node.value])
            elif (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in ("append", "add", "insert")
                and node.args
                and not self._holds_struct(node.func.value)
            ):
                stored.append(node.args[-1])
        if any(self._known_type(e) == "bool" for e in stored):
            raise UnsupportedFeatureError(_BOOL_CONTAINER_REFUSAL)

    def _holds_struct(self, expr: ast.expr) -> bool:
        """Report whether an expression is a class instance, whose methods are the program's own."""
        if isinstance(expr, ast.Attribute):
            return (self._attribute_type(expr) or "").rstrip("*") in self.defined_structs
        return self._struct_of(expr) is not None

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
                raise UnsupportedFeatureError(f"math.{name}() of a {_PY_NAME.get(arg_type, arg_type)} is not supported")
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
        if obj.startswith("*"):
            obj = f"({obj})"  # `*vec_at(...)->x` would dereference the field, not the element.
        return f"{obj}->{attr}" if pointer else f"{obj}.{attr}"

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
            # A call returning a shared instance yields its pointer; a NamedTuple value has no lvalue.
            c_type = self._known_type(expr) or ""
            if not c_type.endswith("*"):
                return None
        else:
            return None
        c_type = c_type.rstrip("*")
        return c_type if c_type in self.defined_structs else None

    def _held_type(self, expr: ast.expr) -> str:
        """Return the C type a local, a field or a nested element holds, else ''."""
        if isinstance(expr, ast.Name):
            return self._local_type(expr.id) or ""
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) or ""
        if isinstance(expr, ast.Subscript):
            return self._subscript_c_type(expr) or ""
        return ""

    def _attribute_type(self, expr: ast.Attribute) -> str | None:
        """Return the C type of `obj.field` for a local of known struct type, else None."""
        class_name = self._struct_of(expr.value)
        return self.defined_structs[class_name]["attributes"].get(expr.attr) if class_name else None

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
        """Convert a value to the representation `c_type` expects: a split() result where a list[str] is."""
        self._refuse_mistyped(expr, c_type)
        if c_type == "vec_cstr" and self._value_type(expr) == "multigen_string_array_t*":
            held, result = self._generate_temp_var_name("split"), self._generate_temp_var_name("strs")
            c_expr = self._borrow(expr, c_expr, "multigen_string_array_t*")
            return (
                f"({{ multigen_string_array_t* {held} = {c_expr}; vec_cstr {result} = {{0}}; "
                f"for (size_t __mgen_k = 0; __mgen_k < {held}->count; __mgen_k++) "
                f"vec_cstr_push(&{result}, cstr_from({held}->strings[__mgen_k])); {result}; }})"
            )
        return c_expr

    def _refuse_mistyped(self, expr: ast.expr, c_type: str) -> None:
        """Refuse a value stored in a slot of another type: CPython keeps the value's type, so it prints differently."""
        slot = _canonical_type(c_type)
        if slot in _SCALAR_TYPES:
            held = _canonical_type(self._value_type(expr))
            if held in _SCALAR_TYPES and held != slot:
                advice = self._bare_hint(slot) or f"convert it with {_python_type(slot).split('[')[0]}()"
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)} is {_article(held)} where {_article(slot)} is declared; {advice}"
                )
            return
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
            if _is_container_type(held) and held != slot and (held, slot) not in _CONVERTED_CONTAINERS:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)} is {_article(held)} where {_article(slot)} is declared"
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
        """Return a linear search of a list variable, with the needle evaluated once."""
        element = _ELEMENT_OF_CONTAINER.get(c_type, c_type[4:])
        found, held = self._generate_temp_var_name("found"), self._generate_temp_var_name("needle")
        if c_type in _CSTR_CONTAINERS:
            match, decl = f"strcmp(cstr_str(&{container}.data[__mgen_k]), {held}) == 0", f"const char* {held}"
        elif element in ("int", "double", "bool"):
            match, decl = f"{container}.data[__mgen_k] == {held}", f"{element} {held}"
        else:
            raise UnsupportedFeatureError(f"'in' on a {c_type} is not supported")
        return (
            f"({{ {decl} = {needle}; bool {found} = false; "
            f"for (size_t __mgen_k = 0; __mgen_k < {c_type}_size(&{container}); __mgen_k++) "
            f"if ({match}) {{ {found} = true; break; }} {found}; }})"
        )

    def _compare_structs(self, expr: ast.Compare, struct: str) -> str:
        """Compare two dataclass or NamedTuple values field by field, as their generated __eq__ does."""
        name = struct.rstrip("*")
        info = self.defined_structs.get(name, {})
        op = expr.ops[0]
        other = self._value_type(expr.comparators[0])
        identity = isinstance(op, (ast.Is, ast.IsNot))
        if not isinstance(op, (ast.Eq, ast.NotEq, ast.Is, ast.IsNot)) or other != struct:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
        left, right = self._convert_expression(expr.left), self._convert_expression(expr.comparators[0])
        if identity or not (info.get("is_dataclass") or info.get("is_namedtuple")):
            # Python compares plain instances, and `is` compares any, by identity: the shared pointer.
            if not struct.endswith("*"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares '{name}' values by identity")
            return f"(({left}) {'==' if isinstance(op, (ast.Eq, ast.Is)) else '!='} ({right}))"
        a, b = self._generate_temp_var_name("lhs"), self._generate_temp_var_name("rhs")
        dot = "->" if struct.endswith("*") else "."
        tests = []
        for field, c_type in info["instance_vars"].items():
            if c_type in ("char*", "const char*"):
                tests.append(f"strcmp({a}{dot}{field}, {b}{dot}{field}) == 0")
            elif c_type in ("int", "bool", "double"):
                tests.append(f"{a}{dot}{field} == {b}{dot}{field}")
            else:
                raise UnsupportedFeatureError(f"Comparing '{name}' values with a {c_type} field is not supported")
        equal = " && ".join(tests) or "1"
        result = f"({equal})" if isinstance(op, ast.Eq) else f"!({equal})"
        left, right = self._borrow(expr.left, left, struct), self._borrow(expr.comparators[0], right, struct)
        return f"({{ {struct} {a} = {left}; {struct} {b} = {right}; {result}; }})"

    def _lists_equal(self, expr: ast.Compare) -> str | None:
        """Convert == or != of two lists of one scalar type, or None if the operands are something else."""
        sides = [expr.left, expr.comparators[0]]
        empty = [isinstance(side, ast.List) and not side.elts for side in sides]
        if all(empty):
            return None
        types = {self._value_type(side) for side, is_empty in zip(sides, empty) if not is_empty}
        types = {"vec_cstr" if t == "multigen_string_array_t*" else t for t in types}
        c_type = types.pop()
        if types or c_type not in ("vec_int", "vec_double", "vec_cstr"):
            return None
        self._used_containers.add(c_type)
        a, b, at, result = (self._generate_temp_var_name(name) for name in ("lhs", "rhs", "at", "equal"))
        binds = "".join(
            f"{c_type} {name} = {'{0}' if is_empty else self._borrow(side, self._coerce(side, self._convert_expression(side), c_type), c_type)}; "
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

    def _convert_compare(self, expr: ast.Compare) -> str:
        """Convert comparison operations."""
        if len(expr.ops) != 1 or len(expr.comparators) != 1:
            raise UnsupportedFeatureError("Only simple comparisons supported")
        if isinstance(expr.ops[0], (ast.Eq, ast.NotEq)) and (equal := self._lists_equal(expr)) is not None:
            return equal
        kinds = {_canonical_type(self._value_type(e)) for e in (expr.left, expr.comparators[0])}
        if not isinstance(expr.ops[0], (ast.In, ast.NotIn)) and any(_is_container_type(k) for k in kinds):
            # C compared the structs: invalid for == and meaningless for <.
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares containers, which is not supported")
        if not isinstance(expr.ops[0], (ast.In, ast.NotIn)) and "char*" in kinds and kinds - {"char*"} & _SCALAR_TYPES:
            # == is False and < raises TypeError in Python; C compared a pointer with a number.
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} compares a str with a number")
        struct = self._value_type(expr.left)
        other = self._value_type(expr.comparators[0])
        if struct.rstrip("*") in self.defined_structs or other.rstrip("*") in self.defined_structs:
            return self._compare_structs(expr, struct)

        # Handle 'in' and 'not in' operators for membership testing
        if isinstance(expr.ops[0], (ast.In, ast.NotIn)):
            left = self._convert_expression(expr.left)
            right_expr = expr.comparators[0]
            right = self._convert_expression(right_expr)
            is_not_in = isinstance(expr.ops[0], ast.NotIn)

            # Determine container type from variable context
            if isinstance(right_expr, (ast.Name, ast.Attribute)):
                c_type = self._held_type(right_expr)

                if c_type:
                    result = None
                    if c_type in ["str", "char*", "const char*"] or "char*" in c_type:
                        # String membership: use strstr()
                        # Need to add string.h if not already present
                        self.includes_needed.add("#include <string.h>")
                        result = f"(strstr({right}, {left}) != NULL)"
                    elif found := _str_map(c_type):
                        result = f"{found[0]}_contains({right}, {left})"
                    elif c_type.startswith("map_"):
                        # STC dictionary membership: check if key exists
                        result = f"{c_type}_contains(&{right}, {left})"
                    elif c_type.startswith("set_"):
                        # Set membership
                        result = f"{c_type}_contains(&{right}, {left})"
                    elif c_type.startswith("vec_"):
                        result = self._list_contains(c_type, right, left)

                    if result:
                        if is_not_in:
                            return f"(!{result})"
                        else:
                            return result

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
            return f"(strcmp({left}, {right}) {test} 0)"

        # Use standard operator mapping from converter_utils
        op = get_standard_comparison_operator(expr.ops[0])
        if op is None:
            raise UnsupportedFeatureError(f"Unsupported comparison: {type(expr.ops[0])}")
        return f"({left} {op} {right})"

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
        if c_type not in ("int", "double", "char*"):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is only supported on int, float, bool or str")
        result = self._convert_expression(expr.values[-1])
        for value in reversed(expr.values[:-1]):
            held = self._generate_temp_var_name("boolop")
            test = self._truth_of(held, c_type, value)
            chosen = f"{held} : ({result})" if op == "||" else f"({result}) : {held}"
            result = f"({{ {c_type} {held} = {self._convert_expression(value)}; {test} ? {chosen}; }})"
        return result

    def _list_extend(self, target: str, c_type: str, source: ast.expr) -> str:
        """Append a clone of every element of `source` to the list lvalue `target`.

        The source is copied first (vec_clone, then each cstr cloned on push), so `xs += xs` is safe.
        """
        if isinstance(source, ast.List) and not source.elts:
            return "(void)0"
        given = self._value_type(source)
        if not c_type.startswith("vec_") or (given != c_type and (given, c_type) not in _CONVERTED_CONTAINERS):
            raise UnsupportedFeatureError(f"Extending a {c_type} with {ast.unparse(source)} is not supported")
        code = self._coerce(source, self._convert_expression(source), c_type)
        held = self._generate_temp_var_name("extend")
        shared = ast.Call(
            ast.Attribute(source, "extend", ast.Load()), [source], []
        )  # The elements stay with the target.
        element = f"{held}.data[__mgen_k]"
        if c_type in _CSTR_CONTAINERS:
            element = f"cstr_clone({element})"
        return (
            f"({{ {c_type} {held} = {c_type}_clone({self._borrow(source, code, c_type, shared)}); "
            f"for (long long __mgen_k = 0; __mgen_k < (long long){c_type}_size(&{held}); __mgen_k++) "
            f"{c_type}_push(&{target}, {element}); {c_type}_drop(&{held}); }})"
        )

    def _value_type(self, expr: ast.expr) -> str:
        """Return the converter's type label for an expression's value."""
        if isinstance(expr, ast.BinOp) and _is_container_type(left := self._value_type(expr.left)):
            return left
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
        if len(types) != 1:
            # Which type the result has would depend on the values, as with min(1, 2.5).
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} may yield {' or '.join(sorted(types))}; the operands must share one type"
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
        c_expr = self._borrow(expr, c_expr, c_type)
        if c_type in ("int", "bool"):
            return c_expr
        if c_type == "double":
            return f"(({c_expr}) != 0.0)"
        if c_type in ("char*", "const char*"):
            return f"(({c_expr})[0] != '\\0')"
        if found := _str_map(c_type):
            return f"({found[0]}_size({c_expr}) != 0)"
        if c_type.startswith(("vec_", "set_", "map_")) and not c_type.endswith("*"):
            if isinstance(expr, ast.Name):
                return f"({c_type}_size(&{c_expr}) != 0)"
            held = self._generate_temp_var_name("truth")
            return f"({{ {c_type} {held} = {c_expr}; {c_type}_size(&{held}) != 0; }})"
        raise UnsupportedFeatureError(f"The truth value of {ast.unparse(expr)} is not supported")

    def _convert_if_exp(self, expr: ast.IfExp) -> str:
        """Convert `a if test else b`; both branches must have one type."""
        self._branch_type(expr, [expr.body, expr.orelse])
        body, orelse = self._convert_expression(expr.body), self._convert_expression(expr.orelse)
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
            args = [self._convert_expression(arg) for arg in expr.args]
            if func_name in self.function_return_types or func_name in self.defined_structs:
                args = self._copy_borrowed(expr, args)

            # Check if this is a class instantiation
            if func_name in self.defined_structs:
                struct_info = self.defined_structs[func_name]
                fields = struct_info.get("is_dataclass") or struct_info.get("is_namedtuple")
                slots = (
                    list(struct_info.get("instance_vars", {}).values())
                    if fields
                    else self._param_types.get(f"{func_name}_new", [])
                )
                for value, slot in zip(expr.args, slots):
                    self._refuse_mistyped(value, slot)
                # Check if it's a dataclass
                if struct_info.get("is_dataclass"):
                    # Dataclass instantiation: ClassName() -> make_ClassName()
                    args_str = ", ".join(args)
                    return f"make_{func_name}({args_str})"
                elif struct_info.get("is_namedtuple"):
                    # NamedTuple instantiation: ClassName() -> (ClassName){...}
                    # Use C99 compound literal syntax. Copies share each str, so none of them can free it.
                    args = [
                        f"multigen_strdup({code})" if slot == "char*" and not isinstance(node, ast.Constant) else code
                        for node, code, slot in zip(expr.args, args, slots)
                    ]
                    args_str = ", ".join(args)
                    return f"({func_name}){{{args_str}}}"
                else:
                    # Regular class instantiation: ClassName() -> ClassName_new()
                    self._ref_args(f"{func_name}_new", expr.args, args)
                    args_str = ", ".join(args)
                    return f"{func_name}_new({args_str})"

            elif func_name == "set" and len(args) == 0:
                return "{0}"

            # Handle type cast built-ins (but not bool - it uses runtime)
            elif func_name in ["float", "int", "str"]:
                return self._convert_type_cast(func_name, expr.args)

            # Handle built-in functions with runtime support
            elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                return f"multigen_abs_float({args[0]})"

            elif func_name in ("min", "max", "sum"):
                return self._convert_reduction(func_name, expr, args)

            elif func_name == "chr" and func_name not in self.function_return_types:
                arg = expr.args[0] if len(expr.args) == 1 and not expr.keywords else None
                if arg is None or self._is_float_expr(arg) or self._is_string_type(arg):
                    raise UnsupportedFeatureError("chr() takes one int argument")
                return f"multigen_chr({args[0]})"

            elif func_name in ("ord", "round", "sorted") and func_name not in self.function_return_types:
                return self._convert_ord_round_sorted(func_name, expr, args)

            elif func_name in ["len", "bool", "abs", "any", "all", "print"] and self.use_runtime:
                # Pass original AST args to print for type detection
                if func_name == "print":
                    return self._convert_print_call(expr.args, args, expr.keywords)
                if func_name == "bool" and len(expr.args) == 1:
                    held = _canonical_type(self._value_type(expr.args[0]))
                    if held not in ("int", "bool"):
                        return self._truth_of(args[0], held, expr.args[0])
                if func_name == "len" and len(expr.args) == 1 and self._is_string_type(expr.args[0]):
                    # Any str expression, not only a typed local; Python counts code points.
                    return f"multigen_str_len({args[0]})"
                if func_name == "len" and len(expr.args) == 1 and _builds_container(expr.args[0]):
                    return self._len_of_call(expr.args[0], args[0])
                if (
                    func_name == "len"
                    and len(expr.args) == 1
                    and isinstance(expr.args[0], ast.Subscript)
                    and (element := self._subscript_c_type(expr.args[0])) is not None
                    and element.startswith(("vec_", "map_", "set_"))
                ):
                    return f"{element}_size(&{args[0]})"
                return self._convert_builtin_with_runtime(func_name, args, expr.args)
            else:
                # Emitting an unhandled builtin as a C call linked a different function, or none.
                if func_name in _UNHANDLED_BUILTINS and func_name not in self.function_return_types:
                    raise UnsupportedFeatureError(f"Built-in {func_name}() is not supported")
                for index, c_type in enumerate(self._param_types.get(func_name, [])[: len(expr.args)]):
                    args[index] = self._coerce(expr.args[index], args[index], c_type)
                    args[index] = self._borrow_as(expr.args[index], args[index], c_type, expr, index)
                self._ref_args(func_name, expr.args, args)
                args_str = ", ".join(args)
                return f"{func_name}({args_str})"

        elif isinstance(expr.func, ast.Attribute):
            # Method call: obj.method() -> ClassName_method(&obj)
            return self._convert_method_call(expr)

        else:
            raise UnsupportedFeatureError("Only simple function calls and method calls supported")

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

        # Map Python types to C types
        if cast_type in ("int", "float") and self._is_string_type(args[0]):
            # A C cast of a char* converts the pointer, not the text.
            if cast_type == "float":
                raise UnsupportedFeatureError("float() of a str is not supported")
            return f"multigen_str_to_int({arg})"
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

    def _convert_ord_round_sorted(self, func_name: str, expr: ast.Call, args: list[str]) -> str:
        """Convert ord(str), round(number) and sorted() of a list[int] or list[float] local.

        Raises:
            UnsupportedFeatureError: For other argument types, keywords, or round's ndigits.
        """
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
        if vec_type not in ("vec_int", "vec_double", "vec_cstr"):
            raise UnsupportedFeatureError("sorted() is only supported on a list[int], list[float] or list[str]")
        result = self._generate_temp_var_name("sorted")
        sort = self._sort_code(result, vec_type, self._reverse_flag(expr))
        return f"({{ {bind}{vec_type} {result} = {vec_type}_clone({source}); {sort} {result}; }})"

    def _len_of_call(self, call: ast.expr, c_call: str) -> str:
        """Return len() of a call's or slice's result: a container returned by value is held in a temporary."""
        c_type = self._value_type(call)
        c_call = self._borrow(call, c_call, c_type)
        if found := _str_map(c_type):
            return f"{found[0]}_size({c_call})"
        if c_type == "multigen_string_array_t*":
            return f"multigen_string_array_size({c_call})"
        if c_type.startswith(("vec_", "set_", "map_")) and not c_type.endswith("*"):
            result = self._generate_temp_var_name("len")
            return f"({{ {c_type} {result} = {c_call}; {c_type}_size(&{result}); }})"
        raise UnsupportedFeatureError(f"len() of {ast.unparse(call)} is not supported")

    def _convert_builtin_with_runtime(self, func_name: str, args: list[str], nodes: list[ast.expr]) -> str:
        """Convert built-in functions using MultiGen runtime."""
        if func_name == "len":
            # For STC containers, call size function directly
            container_name = args[0]
            container_type = self._held_type(nodes[0]) if nodes else None

            # Use the appropriate size function based on container type
            # Check for multigen custom types first (before generic STC types)
            # Helper: determine address-of prefix based on whether container_name
            # is already a pointer expression (e.g., from subscript access)
            # A name or field is an lvalue, even when reached through an element: `(*vec_P_ptr_at(...))->v`.
            lvalue = bool(nodes) and isinstance(nodes[0], (ast.Name, ast.Attribute))
            addr = "&" if lvalue or "(" not in container_name else ""

            if found := _str_map(container_type):
                return f"{found[0]}_size({container_name})"
            elif container_type and container_type.startswith("map_"):
                # STC map types
                return f"{container_type}_size({addr}{container_name})"
            elif container_type and container_type.startswith("set_"):
                return f"{container_type}_size({addr}{container_name})"
            elif container_type and container_type.startswith("vec_"):
                return f"{container_type}_size({addr}{container_name})"
            elif container_type and "multigen_string_array" in container_type:
                return f"multigen_string_array_size({container_name})"
            elif container_type and container_type in ("char*", "const char*", "string"):
                # Python counts code points, not UTF-8 bytes.
                return f"multigen_str_len({container_name})"
            raise UnsupportedFeatureError(f"len() of {ast.unparse(nodes[0])} is not supported: its type is unknown")
        elif func_name == "bool":
            return f"multigen_bool_int({args[0]})"
        elif func_name == "abs":
            return f"multigen_abs_int({args[0]})"
        else:
            return f"{func_name}({', '.join(args)})"

    _REDUCTION_ELEMENTS = {"vec_int": "int", "vec_double": "double"}

    def _reduction_type(self, func_name: str, expr: ast.Call) -> str | None:
        """Return the C type min/max/sum yields for this call, or None if it is not translated."""
        args = expr.args
        if expr.keywords or not args or (func_name == "sum" and len(args) != 1):
            return None
        if len(args) == 1:
            return self._REDUCTION_ELEMENTS.get(self._list_arg(args[0], "")[0])
        # Python returns the winning argument itself, so int and float operands cannot share a C type.
        if any(self._is_bool_expr(arg) for arg in args):
            return None
        if all(self._is_int_expr(arg) for arg in args):
            return "int"
        if all(self._is_float_expr(arg) for arg in args):
            return "double"
        return None

    def _convert_reduction(self, func_name: str, expr: ast.Call, args: list[str]) -> str:
        """Lower min/max over scalars or a list variable, and sum over a list variable."""
        c_type = self._reduction_type(func_name, expr)
        if c_type is None:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} is not supported: {func_name}() takes a list[int] or list[float]"
                + ("" if func_name == "sum" else ", or two or more int or float arguments of one type")
            )
        result = self._generate_temp_var_name(func_name)
        compare = "<" if func_name == "min" else ">"
        if len(args) > 1:
            value = self._generate_temp_var_name("arg")
            steps = "".join(
                f" {value} = {arg}; if ({value} {compare} {result}) {result} = {value};" for arg in args[1:]
            )
            return f"({{ {c_type} {result} = {args[0]}; {c_type} {value};{steps} {result}; }})"
        vec_type, container, bind = self._list_arg(expr.args[0], args[0])
        index = self._generate_temp_var_name("idx")
        size = f"{vec_type}_size(&{container})"
        item = f"*{vec_type}_at(&{container}, {index})"
        if func_name == "sum" and c_type == "double":
            return f"({{ {bind}multigen_sum_float_array({container}.data, {size}); }})"
        if func_name == "sum":
            step = f"multigen_add_int({result}, {item})"
            return (
                f"({{ {bind}{c_type} {result} = 0; for (size_t {index} = 0; {index} < {size}; {index}++) "
                f"{result} = {step}; {result}; }})"
            )
        return (
            f'({{ {bind}if ({size} == 0) mgen_throw(MGEN_ERROR_VALUE, "{func_name}() iterable argument is empty"); '
            f"{c_type} {result} = *{vec_type}_at(&{container}, 0); "
            f"for (size_t {index} = 1; {index} < {size}; {index}++) "
            f"if ({item} {compare} {result}) {result} = {item}; {result}; }})"
        )

    def _convert_print_call(
        self, ast_args: list[ast.expr], converted_args: list[str], keywords: list[ast.keyword]
    ) -> str:
        """Convert print() to printf(): one format per argument, joined by `sep` and ended by `end`."""
        separator: tuple[str, list[str]] = (" ", [])
        ending: tuple[str, list[str]] = ("\\n", [])
        named: list[tuple[ast.keyword, tuple[str, list[str]]]] = []
        for keyword in keywords:
            if keyword.arg not in ("sep", "end"):
                raise UnsupportedFeatureError(f"print({keyword.arg}=...) is not supported")
            given = keyword.value
            piece: tuple[str, list[str]]
            if isinstance(given, ast.Constant) and given.value is None:
                continue
            if isinstance(given, ast.Constant) and isinstance(given.value, str):
                piece = (escape_string_for_c_family(given.value).replace("%", "%%"), [])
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
        if not ordered and not any(_shows_as_container(c_type) for c_type in held):
            specs = [self._print_format(arg, c_arg) for arg, c_arg in zip(ast_args, converted_args)]
            return self._printf(specs, separator, ending)
        # Python evaluates every argument before it formats any: a later argument may change a list.
        steps: list[str] = []
        builds: list[str] = []
        specs = []
        for index, (arg, c_arg, c_type) in enumerate(zip(ast_args, converted_args, held)):
            self._refuse_moving_place(arg, [*ast_args[index + 1 :], *(k.value for k in keywords)])
            bound = self._generate_temp_var_name("arg")
            if not _shows_as_container(c_type):
                steps.append(f"__auto_type {bound} = {self._keep_str(arg, c_arg)};")
                specs.append(self._print_format(arg, bound))
                continue
            if self._is_container_place(arg) and not isinstance(arg, ast.Subscript):
                # The repr is built after the later arguments run, so read the variable or field then.
                steps.append(f"__typeof__({c_arg})* {bound} = &{c_arg};")
                value = f"(*{bound})"
            else:
                c_arg = self._borrow(arg, c_arg, self._value_type(arg))
                steps.append(f"__auto_type {bound} = {c_arg};")
                value = bound
            text = self._generate_temp_var_name("repr")
            specs.append(("%s", text))
            builds.append(f"char* {text} = {self._container_repr(arg, self._value_type(arg), value)};")
        for keyword, piece in named:
            if not isinstance(keyword.value, ast.Constant):
                bound = self._generate_temp_var_name(keyword.arg or "arg")
                steps.append(f"__auto_type {bound} = {piece[1][0]};")
                piece[1][:] = [bound]
        return f"({{ {' '.join(steps + builds)} {self._printf(specs, separator, ending)}; }})"

    @staticmethod
    def _printf(specs: list[tuple[str, str]], separator: tuple[str, list[str]], ending: tuple[str, list[str]]) -> str:
        """Join print()'s formatted arguments with `sep` and end them with `end`."""
        formats = separator[0].join(fmt for fmt, _ in specs) + ending[0]
        values: list[str] = []
        for index, (_, c_value) in enumerate(specs):
            values.extend([*(separator[1] if index else []), c_value])
        values.extend(ending[1])
        return f'printf("{formats}"{"".join(f", {v}" for v in values)})'

    def _container_repr(self, arg: ast.expr, c_type: str, value: str) -> str:
        """Return a C expression for Python's repr() of a container value, as a temporary."""
        sb = self._generate_temp_var_name("sb")
        self.includes_needed.add('#include "multigen_string_ops.h"')
        return f"({{ multigen_sb_t {sb} = {{0}}; {self._append_repr(arg, c_type, value, sb)} multigen_sb_finish(&{sb}); }})"

    def _append_repr(self, arg: ast.expr, c_type: str, value: str, sb: str) -> str:
        """Return C statements that append Python's repr() of a value of c_type to the builder sb."""
        if c_type == "int":
            return f"multigen_sb_int(&{sb}, (long long)({value}));"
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
        if c_type == "multigen_string_array_t*":
            size, element = f"multigen_string_array_size({value})", "char*"
            item = f"multigen_string_array_get({value}, {index})"
        elif c_type.startswith("vec_") and element:
            size = f"{c_type}_size(&{value})"
            at = f"{c_type}_at(&{value}, {index})"
            item = f"(*{at})" if element.startswith("vec_") else _element_read(c_type, at)
        elif types := self._dict_entry_types(c_type):
            header, key_read, value_read = self._map_iteration(c_type, value)
            first = self._generate_temp_var_name("first")
            return (
                f'multigen_sb_puts(&{sb}, "{{"); bool {first} = true; {header} {{ '
                f'if (!{first}) multigen_sb_puts(&{sb}, ", "); {first} = false; '
                f'{self._append_repr(arg, types[0], key_read, sb)} multigen_sb_puts(&{sb}, ": "); '
                f'{self._append_repr(arg, types[1], value_read, sb)} }} multigen_sb_puts(&{sb}, "}}");'
            )
        elif c_type.endswith("*") and c_type[:-1] in self.defined_structs:
            raise UnsupportedFeatureError(
                f"print() of {ast.unparse(arg)} is not supported: it holds instances of '{c_type[:-1]}', "
                + (
                    "and a dataclass repr is not translated"
                    if self.defined_structs[c_type[:-1]].get("is_dataclass")
                    else "which Python prints by address"
                )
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

    def _ref_args(self, c_name: str, given: list[ast.expr], args: list[str]) -> None:
        """Pass the address of each argument the callee mutates in place."""
        for index, name in enumerate(self._ref_param_names.get(c_name, [])):
            if name is None or index >= len(given):
                continue
            arg = given[index]
            if not isinstance(arg, ast.Name) and not (isinstance(arg, ast.Attribute) and self._attribute_type(arg)):
                raise UnsupportedFeatureError(
                    f"'{c_name}' mutates argument {index + 1}; pass a variable or field, not an expression"
                )
            # `self` and other struct pointers are passed as they are.
            if not self._held_type(arg).endswith("*"):
                args[index] = f"&{args[index]}"

    def _convert_method_call(self, expr: ast.Call) -> str:
        """Convert method calls: obj.method(args) -> ClassName_method(&obj, args)."""
        if not isinstance(expr.func, ast.Attribute):
            raise UnsupportedFeatureError("Expected attribute access for method call")

        obj_expr = expr.func.value
        method_name = expr.func.attr

        if (math_name := self._math_name(expr.func)) is not None:
            return self._convert_math_call(math_name, expr)
        if (dotted := self._stdlib_attribute(expr.func)) is not None:
            return self._convert_stdlib_call(dotted, expr)

        if isinstance(obj_expr, ast.Name) and obj_expr.id in self._open_files:
            return self._convert_file_method(obj_expr.id, method_name, expr)

        # Convert the object and arguments
        obj = self._convert_expression(obj_expr)
        args = [self._convert_expression(arg) for arg in expr.args]

        # Check if this is a string method call
        if self._is_string_type(obj_expr) and method_name == "join":
            return self._convert_str_join(obj, expr)
        if self._is_string_type(obj_expr):
            for arg in expr.args:
                if method_name in ("startswith", "endswith", "count") and not self._is_string_type(arg):
                    raise UnsupportedFeatureError(f"str.{method_name}() takes one str argument here")
            return self._convert_string_method(obj, method_name, args)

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
            obj = self._borrow(obj_expr, obj, f"{class_name}*", expr, -1)
            params = self._param_types.get(f"{class_name}_{method_name}", [])
            args = self._copy_borrowed(expr, args)
            args = [
                self._borrow_as(expr.args[i], self._coerce(expr.args[i], code, params[i]), params[i], expr, i)
                for i, code in enumerate(args[: len(params)])
            ] + args[len(params) :]
            self._ref_args(f"{class_name}_{method_name}", expr.args, args)
            args_str = ", ".join([obj if is_pointer else f"&{obj}"] + args)
            return f"{class_name}_{method_name}({args_str})"
        else:
            held = self._held_type(obj_expr)
            if held.startswith("map_") or _str_map(held):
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
            and self._local_type(expr.value.id) in ("vec_cstr", "multigen_string_array_t*")
        ):
            return True
        if isinstance(expr, ast.Subscript) and self._is_string_type(expr.value):
            return True
        if isinstance(expr, ast.Subscript) and self._subscript_c_type(expr) == "char*":
            return True
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Add):
            return self._is_string_type(expr.left) or self._is_string_type(expr.right)
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) and expr.func.id in ("str", "chr"):
            return expr.func.id == "str" or "chr" not in self.function_return_types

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
            string_returning_methods = {"upper", "lower", "strip", "replace", "lstrip", "rstrip", "join"}
            if method_name in string_returning_methods:
                # Check if the object being called on is a string
                return self._is_string_type(expr.func.value)
            if method_name == "pop" and self._held_type(expr.func.value) == "vec_cstr":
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
        """Convert sep.join(xs) for a list[str] or a split() result."""
        source = expr.args[0] if len(expr.args) == 1 and not expr.keywords else None
        c_type = self._value_type(source) if source is not None else ""
        if source is None or c_type not in ("vec_cstr", "multigen_string_array_t*"):
            raise UnsupportedFeatureError("str.join() takes one list[str] here")
        held = self._generate_temp_var_name("join")
        items = self._generate_temp_var_name("items")
        read = self._borrow(source, self._convert_expression(source), c_type)
        if c_type == "multigen_string_array_t*":
            return (
                f"({{ multigen_string_array_t* {held} = {read}; "
                f"multigen_str_join({sep}, (const char* const*){held}->strings, {held}->count); }})"
            )
        return (
            f"({{ vec_cstr {held} = {read}; size_t __mgen_n = vec_cstr_size(&{held}); "
            f"const char** {items} = malloc((__mgen_n ? __mgen_n : 1) * sizeof *{items}); "
            f"for (size_t __mgen_k = 0; __mgen_k < __mgen_n; __mgen_k++) {items}[__mgen_k] = cstr_str(&{held}.data[__mgen_k]); "
            f"char* __mgen_joined = multigen_str_join({sep}, {items}, __mgen_n); free({items}); __mgen_joined; }})"
        )

    def _convert_string_method(self, obj: str, method_name: str, args: list[str]) -> str:
        """Convert string method calls to appropriate C code.

        Delegates to CStringMethodConverter for the actual conversion.
        """
        result = self._string_converter.convert_string_method(obj, method_name, args)
        # Merge includes needed by string converter
        self.includes_needed.update(self._string_converter.includes_needed)
        return result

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

            # vec_int_push(&data, value)
            return f"{vec_type}_push(&{obj}, {arg_str})"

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
            if args or vec_type == "vec_cstr":
                message = "list assignment" if getattr(call, "is_delete", False) else "pop"
                return self._list_pop(obj, vec_type, args[0] if args else None, value, message)
            return (
                f'({{ if ({vec_type}_size(&{obj}) == 0) MGEN_RAISE(MGEN_ERROR_INDEX, "pop from empty list"); '
                f"__typeof__(*{vec_type}_back(&{obj})) {value} = *{vec_type}_back(&{obj}); "
                f"{vec_type}_pop(&{obj}); {value}; }})"
            )

        elif method_name == "clear":
            if args:
                raise UnsupportedFeatureError("list.clear() takes no arguments")
            return f"{vec_type}_clear(&{obj})"

        elif method_name == "insert" and len(args) == 2:
            self._refuse_mistyped(ast_args[0], "int")
            self._refuse_mistyped(ast_args[1], _literal_slots(vec_type)[1] or "")
            at, item, xs = (self._generate_temp_var_name(name) for name in ("at", "item", "list"))
            value = f"cstr_from({args[1]})" if vec_type == "vec_cstr" else args[1]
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
        if c_type in ("vec_int", "vec_double"):
            return f"{element} == {value}"
        raise UnsupportedFeatureError(f"Comparing the elements of a {_python_type(c_type) or c_type} is not supported")

    def _list_search(self, obj: str, vec_type: str, method: str, needle: str) -> str:
        """Convert xs.index(v), xs.count(v) or xs.remove(v), comparing from the start as Python does."""
        held, at, total = (self._generate_temp_var_name(name) for name in ("needle", "at", "total"))
        element = "const char*" if vec_type == "vec_cstr" else _ELEMENT_OF_CONTAINER[vec_type]
        equal = self._element_equals(vec_type, f"{obj}.data[{at}]", held)
        size = f"(long long){vec_type}_size(&{obj})"
        start = f"({{ {element} {held} = {needle}; long long {at} = 0; "
        if method == "count":
            return f"{start}long long {total} = 0; for (; {at} < {size}; {at}++) if ({equal}) {total}++; {total}; }})"
        search = f"{start}while ({at} < {size} && !({equal})) {at}++; "
        if method == "index":
            return f'{search}if ({at} == {size}) mgen_throw(MGEN_ERROR_VALUE, "value is not in list"); {at}; }})'
        missing = f'if ({at} == {size}) MGEN_RAISE(MGEN_ERROR_VALUE, "list.remove(x): x not in list");'
        return f"{search}{missing} {self._close_gap(obj, vec_type, at)} }})"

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
        """Return the C value of sort's and sorted's reverse=, the one keyword they take here."""
        if not call.keywords:
            return "false"
        if (
            len(call.keywords) > 1
            or call.keywords[0].arg != "reverse"
            or not self._is_bool_expr(call.keywords[0].value)
        ):
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: only reverse= with a bool is supported")
        return self._convert_expression(call.keywords[0].value)

    def _sort_code(self, target: str, vec_type: str, reverse: str) -> str:
        """Return a statement that sorts a list lvalue in place."""
        if vec_type not in ("vec_int", "vec_double", "vec_cstr"):
            raise UnsupportedFeatureError(
                f"Sorting a {_python_type(vec_type) or vec_type} is not supported; only list[int], list[float] or list[str]"
            )
        compare = (
            "mgen_compare_cstr" if vec_type == "vec_cstr" else f"multigen_qsort_cmp_{_ELEMENT_OF_CONTAINER[vec_type]}"
        )
        return (
            f"multigen_stable_sort({target}.data, (size_t){vec_type}_size(&{target}), sizeof *{target}.data, "
            f"{compare}, {reverse});"
        )

    def _sort_list(self, call: ast.Call, obj: str, vec_type: str) -> str:
        """Convert xs.sort() or xs.sort(reverse=...)."""
        if call.args:
            raise UnsupportedFeatureError(f"{ast.unparse(call)}: sort() takes no positional arguments")
        return f"({{ {self._sort_code(obj, vec_type, self._reverse_flag(call))} }})"

    def _is_set_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a set type."""
        # Check if it's a set literal
        if isinstance(expr, ast.Set):
            return True

        return self._held_type(expr).startswith("set_")

    @staticmethod
    def _set_add(set_type: str, obj: str, value: str) -> str:
        """Add to a set; set_str copies the char* into a cstr it owns."""
        return f"{set_type}_{'emplace' if set_type == 'set_str' else 'insert'}(&{obj}, {value})"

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
            key = self._generate_temp_var_name("key")
            return (
                f"({{ __auto_type {key} = {args[0]}; "
                f"if ({set_type}_erase(&{obj}, {key}) == 0) multigen_missing_key({key}); }})"
            )

        elif method_name == "discard":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.discard() requires exactly one argument")
            return f"{set_type}_erase(&{obj}, {args[0]})"

        elif method_name == "clear":
            if args:
                raise UnsupportedFeatureError("set.clear() takes no arguments")
            return f"{set_type}_clear(&{obj})"

        else:
            raise UnsupportedFeatureError(f"Unsupported set method: {method_name}")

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
            if any(isinstance(n, ast.Name) and n.id == "bool" for n in ast.walk(annotation.slice)):
                raise UnsupportedFeatureError(_BOOL_CONTAINER_REFUSAL, SourceLocation.from_ast_node(annotation))
            return ast.unparse(annotation)
        raise UnsupportedFeatureError(f"The annotation {ast.unparse(annotation)} is not supported")

    def _infer_dict_type_from_usage(self, var_name: str) -> str | None:
        """Infer dict type by scanning forward for subscript assignments.

        For example: data[i] = i * 3 -> infer map_int_int
        """
        if not self.current_function_ast:
            return None

        # Scan the current function's body for subscript assignments (including nested)
        for node in ast.walk(self.current_function_ast):
            if isinstance(node, ast.Assign):
                # Check if this is a subscript assignment: var[key] = value
                if len(node.targets) == 1 and isinstance(node.targets[0], ast.Subscript):
                    subscript = node.targets[0]
                    # Check if this is assigning to our variable
                    if isinstance(subscript.value, ast.Name) and subscript.value.id == var_name:
                        # Infer key and value types
                        key_type = self._infer_expression_type(subscript.slice)
                        value_type = self._infer_expression_type(node.value)

                        # Map to STC types
                        key_c_type = _MAP_SUFFIX.get(key_type, "int")
                        val_c_type = _MAP_SUFFIX.get(value_type, "int")

                        return f"map_{key_c_type}_{val_c_type}"
            # Also check for AugAssign (+=, -=, etc.) which might reveal the value type
            elif isinstance(node, ast.AugAssign):
                if isinstance(node.target, ast.Subscript):
                    subscript = node.target
                    if isinstance(subscript.value, ast.Name) and subscript.value.id == var_name:
                        # Infer key type from subscript
                        key_type = self._infer_expression_type(subscript.slice)
                        # For augmented assign, we can infer value type from the operation
                        value_type = self._infer_expression_type(node.value)

                        key_c_type = _MAP_SUFFIX.get(key_type, "int")
                        val_c_type = _MAP_SUFFIX.get(value_type, "int")

                        return f"map_{key_c_type}_{val_c_type}"

        return None

    def _uniform_type(self, exprs: list[ast.expr]) -> str | None:
        """Return the C type shared by every expression, or None if they differ."""
        types = {self._value_type(e) for e in exprs}
        return types.pop() if len(types) == 1 else None

    def _known_uniform_type(self, exprs: list[ast.expr]) -> str | None:
        """Return the C type shared by every expression, or None if they differ or one is unknown."""
        if not exprs or any(self._known_type(e) is None for e in exprs):
            return None
        return self._uniform_type(exprs)

    def _infer_expression_type(self, expr: ast.expr) -> str:
        """Return an expression's C type.

        Raises:
            UnsupportedFeatureError: The type cannot be determined.
        """
        if (c_type := self._known_type(expr)) is None:
            raise UnsupportedFeatureError(f"cannot determine the type of {ast.unparse(expr)}")
        return c_type

    def _known_type(self, expr: ast.expr) -> str | None:
        """Return an expression's C type, or None if it cannot be determined."""
        if isinstance(expr, ast.JoinedStr):
            return "char*"
        if isinstance(expr, ast.Constant):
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
            and isinstance(expr.value, (ast.Name, ast.Attribute))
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
        elif isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Add) and self._is_string_type(expr):
            return "char*"
        elif isinstance(expr, ast.BinOp) and _is_container_type(left := self._known_type(expr.left) or ""):
            return left
        elif isinstance(expr, (ast.BinOp, ast.UnaryOp)) and self._is_int_expr(expr):
            return "int"
        elif isinstance(expr, ast.List) and (element := self._known_uniform_type(expr.elts)):
            if vec_type := _VEC_OF_ELEMENT.get(element) or _VEC_OF_ROW.get(element):
                return vec_type
        elif isinstance(expr, ast.Set) and (element := self._known_uniform_type(expr.elts)) in _VEC_OF_ELEMENT:
            return f"set_{self._sanitize_type_name(element or '')}"
        elif (
            isinstance(expr, ast.Dict)
            and None not in expr.keys
            and (key := self._known_uniform_type([k for k in expr.keys if k is not None])) in ("int", "char*")
            and (value := self._known_uniform_type(expr.values)) in _MAP_SUFFIX
        ):
            if key == "char*":
                found = _str_map(f"map_str_{_MAP_SUFFIX[value]}")
                if found:
                    return f"{found[0]}_t*"
            else:
                return f"map_int_{_MAP_SUFFIX[value]}"
        elif isinstance(expr, ast.DictComp):
            # Same typing as the conversion, so the declared type matches the built one.
            with self._scoped_types(self._comprehension_types(expr.generators[0])):
                key_type = self._known_type(expr.key)
                value_type = self._known_type(expr.value)

            if key_type not in ("int", "char*") or value_type not in _MAP_SUFFIX:
                return None
            key_c_type = _MAP_SUFFIX[key_type]
            val_c_type = _MAP_SUFFIX[value_type]

            # For string-keyed maps, use multigen custom type (not STC)
            if key_c_type == "str" and (found := _str_map(f"map_str_{val_c_type}")):
                return f"{found[0]}_t*"
            else:
                # Use STC map types for other combinations
                return f"map_{key_c_type}_{val_c_type}"
        elif isinstance(expr, (ast.ListComp, ast.SetComp)):
            # Same element typing as the conversion, so the declared type matches the built one.
            with self._scoped_types(self._comprehension_types(expr.generators[0])):
                element_type = self._known_type(expr.elt)
            if element_type is None:
                return None
            if isinstance(expr, ast.ListComp):
                return self._comprehension_vec_type(element_type)
            return f"set_{self._sanitize_type_name(element_type)}"
        elif isinstance(expr, ast.Call):
            # Check for method calls that return specific types
            if isinstance(expr.func, ast.Attribute):
                method_name = expr.func.attr
                if (math_name := self._math_name(expr.func)) is not None:
                    return self._math_call_type(math_name)
                if self._stdlib_attribute(expr.func) in _OS_PATH_PREDICATES:
                    return "bool"
                # String method calls
                if method_name == "split":
                    return "multigen_string_array_t*"
                # String methods that return strings
                elif method_name in {"upper", "lower", "strip", "replace", "lstrip", "rstrip"}:
                    return "char*"
                elif method_name == "join" and self._is_string_type(expr.func.value):
                    return "char*"
                elif method_name in ("startswith", "endswith") and self._is_string_type(expr.func.value):
                    return "bool"
                elif method_name in ("find", "count") and self._is_string_type(expr.func.value):
                    return "int"
                elif method_name in ("index", "count") and self._is_list_type(expr.func.value):
                    return "int"
                elif view := self._view_type(expr):
                    return view
                elif (
                    method_name in ("get", "setdefault")
                    and len(expr.args) == 2
                    and (types := self._dict_entry_types(self._held_type(expr.func.value)))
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
            # Check for function calls with known return types
            elif isinstance(expr.func, ast.Name):
                func_name = expr.func.id
                # Check for type casting functions
                if func_name == "str" or (func_name == "chr" and func_name not in self.function_return_types):
                    return "char*"
                elif func_name == "int":
                    return "int"
                elif func_name == "float":
                    return "double"
                elif func_name == "bool":
                    return "bool"
                elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                    return "double"
                elif func_name in ("len", "ord", "round", "abs") and func_name not in self.function_return_types:
                    return "int"
                elif func_name in self.defined_structs:
                    return f"{func_name}*" if func_name in self._shared_classes else func_name
                elif func_name in ("min", "max", "sum"):
                    return self._reduction_type(func_name, expr)
                elif func_name == "sorted" and expr.args:
                    return self._list_arg(expr.args[0], "")[0] or None
                # Check if we know this function's return type
                elif func_name in self.function_return_types:
                    return self.function_return_types[func_name]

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
                elif_converted = self._convert_if(stmt.orelse[0])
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
        try:
            code = self._convert_while(stmt) if isinstance(stmt, ast.While) else self._convert_for(stmt)
        finally:
            self._loops.pop()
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
        (a call, or a name in `stored`) is copied first. A zero step raises ValueError.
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
        if start_node and changes(start_node) and any(self._has_effects(n) for n in (stop_node, step_node) if n):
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
            prelude, header = self._range_loop(counter, stmt.iter, stored)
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

            if container_type and self._dict_entry_types(container_type):
                return self._dict_for_loop(stmt, stmt.iter, "keys")
            if container_type and container_type.startswith("set_") and not self._order_free_set_loop(stmt):
                raise UnsupportedFeatureError(
                    f"Iterating over set {shown!r} is only supported when the result does not depend on "
                    "order: CPython's set order is not reproduced"
                )
            is_str = container_type in ("char*", "const char*")
            if not is_str and (
                not container_type or not container_type.startswith(("vec_", "set_", "multigen_string_array"))
            ):
                raise UnsupportedFeatureError(f"Cannot iterate over {shown!r} of type {container_type or 'unknown'!r}")

            # Set loop variable type BEFORE converting body (so it's available in body statements)
            if is_str or (container_type and "multigen_string_array" in container_type):
                self.variable_context[var_name] = "char*"
            else:
                # The check above admits only vec_ and set_ here. vec_int -> int; a cstr element is read as char*.
                assert container_type is not None
                self.variable_context[var_name] = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])

            body = self._loop_body(stmt.body)

            # Generate iteration code based on container type
            if is_str:
                # One code point per step, over the string the loop started with, as Python iterates.
                source, at = self._generate_temp_var_name("chars"), index_var
                rebound = not isinstance(stmt.iter, ast.Name) or any(
                    isinstance(n, ast.Name) and n.id == stmt.iter.id and isinstance(n.ctx, ast.Store)
                    for s in stmt.body
                    for n in ast.walk(s)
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
            elif container_type and "multigen_string_array" in container_type:
                # String array iteration (var_name already set above)
                result = f"for (size_t {index_var} = 0; {index_var} < multigen_string_array_size({container_name}); {index_var}++) {{\n"
                read = f"(char*)multigen_string_array_get({container_name}, {index_var})"
                result += f"    {self._bind_loop_target(var_name, 'char*', read)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            elif container_type and container_type.startswith("set_"):
                # STC set iteration using iterator (var_name already set above)
                # Extract element type from set_TYPE (e.g., set_int -> int)
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                iter_var = self._generate_temp_var_name("set_iter")
                result = f"{container_type}_iter {iter_var} = {container_type}_begin(&{container_name});\n"
                result += f"for (; {iter_var}.ref; {container_type}_next(&{iter_var})) {{\n"
                read = _element_read(container_type, f"{iter_var}.ref")
                result += f"    {self._bind_loop_target(var_name, element_type, read)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            elif container_type and container_type.startswith("vec_"):
                # STC vector iteration (var_name already set above)
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                element = _element_read(container_type, f"{container_type}_at(&{container_name}, {index_var})")
                result = f"for (size_t {index_var} = 0; {index_var} < {container_type}_size(&{container_name}); {index_var}++) {{\n"
                result += f"    {self._bind_loop_target(var_name, element_type, element)}\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            else:
                raise UnsupportedFeatureError(f"Cannot iterate over {shown!r} of type {container_type!r}")
            return result

        else:
            raise UnsupportedFeatureError("Only for loops with range() or container iteration supported")

    def _bind_loop_target(self, name: str, c_type: str, read: str) -> str:
        """Return the body line binding a for target to `read`.

        A target read after its loop lives at function scope, so the loop assigns it rather than declaring it.
        """
        if name not in self._outliving_targets:
            if self._owns_str(name):
                return self._declare_str(name, read)
            return f"{c_type} {name} = {read};"
        declared = self._hoist_declared.get(name)
        func = self.current_function_ast
        if declared is None and func is not None and name in {a.arg for a in func.args.args}:
            declared = self.variable_context.get(name)
        if declared is None:
            self._declare_hoisted(name, c_type, "")
        elif declared != c_type:
            raise UnsupportedFeatureError(f"'{name}' is bound to both {declared} and {c_type}")
        self.variable_context[name] = c_type
        return self._set_str(name, read) if self._owns_str(name) else f"{name} = {read};"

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
            for node in ast.walk(expr):
                if isinstance(node, ast.Name) and node.id in assigned:
                    return False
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
                if not isinstance(node, _PURE_NODES):
                    return False
            return True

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
        header, key_read, value_read, key_type, value_type = self._dict_loop(self._items_dict_name(stmt.iter))
        return self._loop_with_reads(stmt, header, [(key_var, key_type, key_read), (value_var, value_type, value_read)])

    def _dict_for_loop(self, stmt: ast.For, dict_name: ast.expr, method: str) -> str:
        """Convert `for x in d`, `for x in d.keys()` or `for x in d.values()`."""
        if not isinstance(stmt.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported")
        header, key_read, value_read, key_type, value_type = self._dict_loop(dict_name)
        read = (stmt.target.id, key_type, key_read) if method == "keys" else (stmt.target.id, value_type, value_read)
        return self._loop_with_reads(stmt, header, [read])

    def _loop_with_reads(self, stmt: ast.For, header: str, reads: list[tuple[str, str, str]]) -> str:
        """Emit `header` with each (name, C type, read) bound at the top of the body."""
        for name, c_type, _ in reads:
            self.variable_context[name] = c_type
        binds = [self._bind_loop_target(name, c_type, read) for name, c_type, read in reads]
        body = self._loop_body(stmt.body)

        lines = [f"{header} {{", *(f"    {bind}" for bind in binds)]
        lines += [f"    {line}" for line in body]
        return "\n".join([*lines, "}"])

    @staticmethod
    def _dict_entry_types(map_type: str) -> tuple[str, str] | None:
        """Return the (key, value) C types of a dict type whose entries can be iterated, else None."""
        if found := _str_map(map_type):
            return "char*", found[1]
        if map_type in _INSTANCE_MAP_VALUES:
            return "int", _INSTANCE_MAP_VALUES[map_type]
        parts = map_type.removesuffix("*")[4:].split("_") if map_type.startswith("map_") else []
        if len(parts) == 2 and all(p in ("int", "double", "bool") for p in parts):
            return parts[0], parts[1]
        return None

    def _view_type(self, expr: ast.expr) -> str | None:
        """Return the list type `d.keys()` or `d.values()` builds, else None."""
        if not (
            isinstance(expr, ast.Call)
            and isinstance(expr.func, ast.Attribute)
            and expr.func.attr in ("keys", "values")
            and not expr.args
            and not expr.keywords
            and (types := self._dict_entry_types(self._held_type(expr.func.value)))
        ):
            return None
        return _VEC_OF_ELEMENT.get(types[0] if expr.func.attr == "keys" else types[1])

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
        result = self._generate_temp_var_name("view")
        return f"({{ {vec_type} {result} = {{0}}; {header} {vec_type}_push(&{result}, {read}); {result}; }})"

    def _list_arg(self, arg: ast.expr, c_arg: str) -> tuple[str, str, str]:
        """Return (list type, C lvalue, declaration) for a list argument; an expression is bound to a temporary."""
        if isinstance(arg, (ast.Name, ast.Attribute)):
            return self._held_type(arg), c_arg, ""
        vec_type = self._known_type(arg) or ""
        if vec_type == "multigen_string_array_t*":
            vec_type, c_arg = "vec_cstr", self._coerce(arg, c_arg, "vec_cstr")
            self._used_containers.add(vec_type)
        if not vec_type.startswith("vec_") or vec_type.endswith("*"):
            return "", c_arg, ""
        held = self._generate_temp_var_name("list")
        return vec_type, held, f"{vec_type} {held} = {self._borrow(arg, c_arg, vec_type)}; "

    def _convert_dict_get(self, expr: ast.Call, obj: str, map_type: str, args: list[str]) -> str:
        """Convert `d.get(key, default)`; the default is evaluated whether or not the key is present, as in Python."""
        types = self._dict_entry_types(map_type)
        if types is None:
            raise UnsupportedFeatureError(f"dict.get() on a {_python_type(map_type)} is not supported")
        key_type, value_type = types
        if expr.keywords or len(expr.args) not in (1, 2):
            raise UnsupportedFeatureError("dict.get() takes a key and a default here")
        if len(expr.args) == 1:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} returns None for a missing key, which {_article(value_type)} cannot hold; "
                "pass a default"
            )
        self._refuse_mistyped(expr.args[0], key_type)
        self._refuse_mistyped(expr.args[1], value_type)
        key, default, found = (self._generate_temp_var_name(n) for n in ("key", "default", "found"))
        key_decl = "const char*" if key_type == "char*" else key_type
        if prefix := (_str_map(map_type) or ("", ""))[0]:
            lookup = f"{value_type} const* {found} = {prefix}_get({obj}, {key});"
        else:
            stc = map_type.removesuffix("*")
            ref = obj if map_type.endswith("*") else f"&{obj}"
            entry = self._generate_temp_var_name("entry")
            lookup = (
                f"const {stc}_value* {entry} = {stc}_get({ref}, {key}); "
                f"{value_type} const* {found} = {entry} ? &{entry}->second : NULL;"
            )
        return (
            f"({{ {key_decl} {key} = {args[0]}; {value_type} {default} = {args[1]}; {lookup} "
            f"{found} ? *{found} : {default}; }})"
        )

    def _dict_read(self, lookup: str, key_code: str, before: str, after: str = "") -> str:
        """Return `d[k]` as a C value: a lookup that raises KeyError for a missing key."""
        key, found = self._generate_temp_var_name("key"), self._generate_temp_var_name("found")
        return (
            f"({{ __auto_type {key} = {key_code}; __auto_type {found} = {lookup}{key}); "
            f"if (!{found}) multigen_missing_key({key}); {before}{found}{after}; }})"
        )

    def _convert_dict_change(self, expr: ast.Call, method: str, obj: str, map_type: str, args: list[str]) -> str:
        """Convert d.pop(k[, default]), d.setdefault(k, v), d.update(other), d.clear(), or `del d[k]`."""
        types = self._dict_entry_types(map_type)
        takes = {"pop": (1, 2), "setdefault": (2,), "update": (1,), "clear": (0,)}[method]
        if types is None or expr.keywords or len(args) not in takes:
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
        key_type, value_type = types
        is_str = _str_map(map_type) is not None
        prefix = (_str_map(map_type) or (map_type.removesuffix("*"), ""))[0]
        ref = obj if is_str or map_type.endswith("*") else f"&{obj}"
        insert = f"{prefix}_insert" if is_str else f"{prefix}_insert_or_assign"
        if method == "clear":
            return f"{prefix}_clear({ref})"
        if method == "update":
            other = expr.args[0]
            if _canonical_type(self._value_type(other)) != _canonical_type(map_type):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: update() takes a dict of the same type")
            if not isinstance(other, (ast.Name, ast.Attribute)):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)}: bind the argument to a name first")
            header, key_read, value_read = self._map_iteration(map_type, args[0])
            return f"({{ {header} {insert}({ref}, {key_read}, {value_read}); }})"
        self._refuse_mistyped(expr.args[0], key_type)
        for given in expr.args[1:]:
            self._refuse_mistyped(given, value_type)
        key, default, found, result = (self._generate_temp_var_name(n) for n in ("key", "default", "found", "value"))
        key_decl = "const char*" if key_type == "char*" else key_type
        steps = [f"{key_decl} {key} = {args[0]};"]
        if len(args) == 2:
            steps.append(f"{value_type} {default} = {args[1]};")
        steps.append(f"__auto_type {found} = {prefix}_get({ref}, {key});")
        read = f"*{found}" if is_str else f"{found}->second"
        if method == "setdefault":
            steps.append(f"{value_type} {result} = {found} ? {read} : {default};")
            steps.append(f"if (!{found}) {insert}({ref}, {key}, {default});")
        elif len(args) == 2:
            steps.append(f"{value_type} {result} = {found} ? {read} : {default};")
            steps.append(f"if ({found}) {prefix}_erase({ref}, {key});")
        else:
            steps.append(f"if (!{found}) multigen_missing_key({key}); {value_type} {result} = {read};")
            steps.append(f"{prefix}_erase({ref}, {key});")
        return f"({{ {' '.join(steps)} {result}; }})"

    def _dict_loop(self, node: ast.expr) -> tuple[str, str, str, str, str]:
        """Return (header, key read, value read, key type, value type) for a loop over a dict in insertion order."""
        map_type = self._held_type(node)
        types = self._dict_entry_types(map_type)
        if types is None:
            raise UnsupportedFeatureError(
                f"Cannot iterate over dict {ast.unparse(node)!r} of type {map_type or 'unknown'!r}"
            )
        return *self._map_iteration(map_type, self._convert_expression(node)), *types

    def _map_iteration(self, map_type: str, value: str) -> tuple[str, str, str]:
        """Return (header, key read, value read) for a loop in insertion order over the map lvalue `value`."""
        it = self._generate_temp_var_name("iter")
        if found := _str_map(map_type):
            prefix, ref = found[0], value
            first, second = "key", "value"
        else:
            prefix = map_type.removesuffix("*")
            ref = value if map_type.endswith("*") else f"&{value}"
            first, second = "first", "second"
        header = f"for ({prefix}_iter {it} = {prefix}_begin({ref}); {it}.ref; {prefix}_next(&{it}))"
        return header, f"{it}.ref->{first}", f"{it}.ref->{second}"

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

    def _items_comprehension_loop(self, generator: ast.comprehension) -> tuple[str, str, dict[str, str]]:
        """Return loop header, per-iteration unpacking and variable types for `k, v in d.items()`."""
        key_var, value_var = self._items_target_names(generator.target)
        dict_name = self._items_dict_name(generator.iter)
        header, key_read, value_read, key_type, value_type = self._dict_loop(dict_name)
        unpack = f"{key_type} {key_var} = {key_read};\n        {value_type} {value_var} = {value_read};\n        "
        return header, unpack, {key_var: key_type, value_var: value_type}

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
        if isinstance(stmt.value, ast.Call):
            expr = self._borrow(stmt.value, expr)
        return f"{expr};"

    def _convert_assert(self, stmt: ast.Assert) -> str:
        """Convert Python assert statement to C assert() call.

        Args:
            stmt: Python assert statement node

        Returns:
            C assert() call as string

        Example:
            assert x > 0  →  assert(x > 0);
            assert result == 1, "Test failed"  →  assert(result == 1); /* Test failed */
        """
        # Convert the test expression
        test_expr = self._truth(stmt.test)

        # Handle optional message
        if stmt.msg:
            # Convert message to string
            if isinstance(stmt.msg, ast.Constant) and isinstance(stmt.msg.value, str):
                msg = stmt.msg.value
                return f"assert({test_expr}); {_c_comment(msg)}"
            else:
                # Complex message expression or non-string - just add assert without comment
                return f"assert({test_expr});"
        else:
            return f"assert({test_expr});"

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
            if handler.type is None or is_exception or "Exception" in names:
                # Every exception this runtime raises derives from Exception.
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

        # Convert finally clause if present
        if stmt.finalbody:
            lines.append("// finally")
            for s in stmt.finalbody:
                body_line = self._convert_statement(s)
                if body_line:
                    lines.append(body_line)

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

        if isinstance(stmt.exc, ast.Call) and isinstance(stmt.exc.func, ast.Name):
            exc_type = stmt.exc.func.id
            c_exc_type = self.exception_map.get(exc_type, "MGEN_ERROR_GENERIC")

            if len(stmt.exc.args) > 1 or stmt.exc.keywords:
                raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: an exception takes one argument here")
            if stmt.exc.args:
                # Exception with message
                arg = stmt.exc.args[0]
                msg_expr = self._to_c_string_expr(self._convert_expression(arg), arg)
                if exc_type == "KeyError" and self._is_string_type(arg):
                    # str() of a KeyError is the repr of its argument.
                    sb = self._generate_temp_var_name("sb")
                    msg_expr = (
                        f"({{ multigen_sb_t {sb} = {{0}}; multigen_sb_str_repr(&{sb}, {msg_expr}); "
                        f"multigen_sb_finish(&{sb}); }})"
                    )
                return f"MGEN_RAISE({c_exc_type}, {msg_expr});"
            else:
                # Exception without message
                return f'MGEN_RAISE({c_exc_type}, "");\n'

        # Fallback for other raise patterns
        raise UnsupportedFeatureError(f"{ast.unparse(stmt)} is not supported: raise needs an exception call")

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

        lines = ["{", f'FILE* {var_name} = fopen({filename}, "{self._OPEN_MODES[mode]}");']
        # Python raises (FileNotFoundError, PermissionError, ...) where fopen returns NULL.
        lines.append(f"if ({var_name} == NULL) mgen_throw(multigen_errno_to_error(errno), strerror(errno));")
        lines.append("MGEN_TRY {")
        self._open_files[var_name] = mode
        self._unwind += [f"multigen_file_close({var_name});", "mgen_try_pop();"]
        self._capture_depth += 1
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                lines.append(f"    {converted}")
        self._capture_depth -= 1
        del self._unwind[-2:]
        del self._open_files[var_name]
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
        if dotted not in _OS_PATH_PREDICATES or len(expr.args) != 1 or expr.keywords:
            raise UnsupportedFeatureError(f"{dotted}() is not supported")
        if not self._is_string_type(expr.args[0]):
            raise UnsupportedFeatureError(f"{dotted}() takes a str here")
        self.includes_needed.add('#include "multigen_file_ops.h"')
        return f"(multigen_{predicate}({self._convert_expression(expr.args[0])}) != 0)"

    def _convert_attribute(self, expr: ast.Attribute) -> str:
        """Convert attribute access."""
        math_name = self._math_name(expr)
        if math_name:
            return self._math_constant(math_name)
        if (dotted := self._stdlib_attribute(expr)) is not None:
            raise UnsupportedFeatureError(f"{dotted} is not supported")
        obj = self._convert_expression(expr.value)
        if isinstance(expr.value, ast.Call) or (
            isinstance(expr.value, ast.Name) and expr.value.id in self._fresh_holds
        ):
            obj = self._borrow(expr.value, obj)

        return self._member(expr.value, obj, expr.attr)

    def _convert_subscript(self, expr: ast.Subscript) -> str:
        """Convert subscript access (including nested like a[i][j]) and slicing."""
        if isinstance(expr.value, (*_LITERALS, ast.Tuple)):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)} indexes a literal; bind the literal to a name first")
        # Check if this is a slice operation (e.g., list[1:3])
        if isinstance(expr.slice, ast.Slice):
            return self._convert_slice(expr)
        if isinstance(expr.value, ast.Call) and not self._is_string_type(expr.value):
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} indexes a call's result; bind the result to a name first"
            )
        # C indexing yields a char, where Python yields a one-character str.
        if self._is_string_type(expr.value):
            self.includes_needed.add('#include "multigen_string_ops.h"')
            index_code = self._convert_expression(expr.slice)
            return f"multigen_str_index({self._convert_expression(expr.value)}, {index_code})"

        # Handle both Python 3.8 (with ast.Index) and Python 3.9+ (without ast.Index)
        if hasattr(ast, "Index") and isinstance(expr.slice, ast.Index):  # Python < 3.9
            index = self._convert_expression(expr.slice.value)  # type: ignore
        else:  # Python >= 3.9
            index = self._convert_expression(expr.slice)

        # A nested subscript a[i][j]: a[i] is an lvalue of the inner vec type, read through a pointer once.
        if isinstance(expr.value, ast.Subscript):
            inner_type = self._subscript_c_type(expr.value)
            if inner_type is None or not inner_type.startswith("vec_"):
                raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported")
            inner = self._convert_subscript(expr.value)
            row = self._generate_temp_var_name("row")
            element = _element_read(
                inner_type, f"{inner_type}_at({row}, multigen_index({index}, {inner_type}_size({row})))"
            )
            return f"({{ {inner_type}* {row} = &{inner}; {element}; }})"

        # Convert object expression
        obj = self._convert_expression(expr.value)

        # Check if this is an STC container access
        if isinstance(expr.value, (ast.Name, ast.Attribute)):
            c_type = self._held_type(expr.value)

            if c_type:
                # If it's a multigen_string_array_t*, use multigen_string_array_get()
                if c_type == "multigen_string_array_t*":
                    return f"multigen_string_array_get({obj}, {index})"
                # An element of a nested vector is itself a vec: an lvalue, so methods can grow it in place.
                elif c_type == "vec_vec_int":
                    return f"(*vec_vec_int_at_mut(&{obj}, multigen_index({index}, vec_vec_int_size(&{obj}))))"
                # If it's an STC vector type, use vec_*_at() function
                elif c_type.startswith("vec_"):
                    return _element_read(c_type, f"{c_type}_at(&{obj}, multigen_index({index}, {c_type}_size(&{obj})))")
                # If it's a map type, use appropriate get function
                elif found := _str_map(c_type):
                    # A pointer value is read as `P* const*`: the instance it points to stays writable.
                    return self._dict_read(f"{found[0]}_get({obj}, ", index, "*")
                elif c_type.startswith("map_"):
                    # STC map get returns a pointer to entry, need ->second for value
                    return self._dict_read(f"{c_type}_get(&{obj}, ", index, "", "->second")

        # C's [] on a container struct does not compile, and on a pointer reads unchecked memory.
        raise UnsupportedFeatureError(f"{ast.unparse(expr)} is not supported: index a list, dict or str")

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
        c_type = self._held_type(expr.value) if isinstance(expr.value, (ast.Name, ast.Attribute)) else None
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
            return f"multigen_str_slice({obj}, {start}, {stop})"

        if not c_type or not c_type.startswith("vec_"):
            raise UnsupportedFeatureError(f"Slicing only supported for vec_* containers and strings, got {c_type}")

        slice_var = self._generate_temp_var_name("slice")
        element = f"*{c_type}_at(&{obj}, __mgen_first + __mgen_k * __mgen_step)"
        if c_type in _CSTR_CONTAINERS:
            element = f"cstr_clone({element})"  # A shallow copy shares the heap buffer a store rewrites.
        return f"""({{
        {c_type} {slice_var} = {{0}};
        long long __mgen_step = {step}, __mgen_first;
        long long __mgen_count = multigen_slice_adjust((long long){c_type}_size(&{obj}), {lo_hi}, __mgen_step, &__mgen_first);
        for (long long __mgen_k = 0; __mgen_k < __mgen_count; __mgen_k++) {{
            {c_type}_push(&{slice_var}, {element});
        }}
        {slice_var};
    }})"""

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
                    format_parts.append(escape_string_for_c_family(value.value).replace("%", "%%"))
            elif isinstance(value, ast.FormattedValue):
                expr_code = self._convert_expression(value.value)
                if ordered:
                    expr_code = self._keep_str(value.value, expr_code)
                spec = extract_format_spec(value)
                if spec:
                    format_parts.append("%s")
                    args.append(self._format_with_spec(expr_code, value.value, spec))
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

    _FORMAT_SPEC = re.compile(r"(?P<align>[<>^])?(?P<zero>0)?(?P<width>\d+)?(?:\.(?P<prec>\d+))?(?P<type>[dfxXobeE%])?")

    def _format_with_spec(self, expr_code: str, node: ast.expr, spec: str) -> str:
        """Return a C expression for Python's format(value, spec)."""
        sample: str | float | int
        if self._is_string_type(node):
            kind, sample = "str", ""
        elif self._is_float_expr(node):
            kind, sample = "float", 0.0
        elif self._is_int_expr(node) or self._is_bool_expr(node):
            # With a non-empty spec, bool formats as an int.
            kind, sample = "int", 0
        else:
            raise UnsupportedFeatureError(f"Cannot format {ast.unparse(node)}: its type is unknown")
        match = self._FORMAT_SPEC.fullmatch(spec)
        try:
            format(sample, spec)  # CPython decides which specs are valid for the type.
        except ValueError as e:
            raise UnsupportedFeatureError(f"Format spec ':{spec}' is invalid for {kind}: {e}") from e
        type_char = match["type"] if match else None
        if not match or (kind == "float" and not type_char and match["prec"]):
            raise UnsupportedFeatureError(f"Format spec ':{spec}' is not supported for {kind}")

        fill = "0" if match["zero"] else " "
        align = match["align"] or ("=" if match["zero"] and kind != "str" else "<" if kind == "str" else ">")
        width = int(match["width"] or 0)
        prec = int(match["prec"]) if match["prec"] else -1
        type_lit = f"'{type_char}'" if type_char else "0"
        if kind == "str":
            return f"multigen_pyformat_str({expr_code}, '{fill}', '{align}', {width}, {prec})"
        if kind == "int" and type_char not in ("f", "e", "E", "%"):
            cap = 72 + width
            return f"multigen_pyformat_int((long long)({expr_code}), '{fill}', '{align}', {width}, {type_lit}, (char[{cap}]){{0}}, {cap})"
        # A float spec; an int is converted first, as Python does. 'f' of 1e308 has 309 integer digits.
        cap = 340 + max(prec, 0) + width
        return f"multigen_pyformat_float((double)({expr_code}), '{fill}', '{align}', {width}, {prec}, {type_lit}, (char[{cap}]){{0}}, {cap})"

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
        if _shows_as_container(_canonical_type(c_type := self._value_type(node))):
            if isinstance(node, ast.Name):
                return self._container_repr(node, c_type, expr_code)
            held = self._generate_temp_var_name("held")
            return f"({{ __auto_type {held} = {self._borrow(node, expr_code, c_type)}; {self._container_repr(node, c_type, held)}; }})"
        raise UnsupportedFeatureError(f"Cannot format {ast.unparse(node)} as a string: its type is unknown")

    def _register_class(self, node: ast.ClassDef) -> str:
        """Record a class's fields in defined_structs and return its struct definition."""
        class_name = node.name
        for base in node.bases:
            if isinstance(base, ast.Name) and base.id in self._module_classes:
                # Inherited methods were never emitted for the subclass, and its struct does not embed the base.
                raise UnsupportedFeatureError(f"'{class_name}' inherits from '{base.id}'; inheritance is not supported")
        if (self._is_dataclass(node) or self._is_namedtuple(node)) and self._has_init(node):
            raise UnsupportedFeatureError(f"'{class_name}' defines __init__; it would replace the generated one")
        if self._is_dataclass(node) or self._is_namedtuple(node):
            fields = self._extract_dataclass_fields(node)
            self.defined_structs[class_name] = {
                "instance_vars": fields,
                "attributes": fields,
                "is_dataclass": self._is_dataclass(node),
                "is_namedtuple": self._is_namedtuple(node),
            }
        else:
            fields = self._extract_instance_variables(node)
            self.defined_structs[class_name] = {
                "instance_vars": fields,
                "attributes": fields,  # For compatibility with string method detection
                "methods": [m.name for m in self._extract_methods(node)],
            }
        for field, c_type in fields.items():
            _refuse_unsupported_map(c_type)
            if self._is_namedtuple(node) and c_type.startswith(("vec_", "map_", "set_")) and not _str_map(c_type):
                # A NamedTuple is a C value: each copy would hold its own header for one Python list.
                raise UnsupportedFeatureError(
                    f"Field '{field}' of the NamedTuple '{class_name}' is a {_python_type(c_type)}; "
                    "C copies NamedTuples, so use a class or dataclass for container fields"
                )
            if c_type.startswith(("vec_", "map_", "set_")):
                # The struct holds the container's header, so its type is declared before the struct.
                self._used_containers.add(c_type)
        return self._generate_struct_definition(class_name, fields)

    def _ordered_structs(self, struct_defs: dict[str, str]) -> list[str]:
        """Order struct definitions so a struct follows those it holds by value."""
        ordered: list[str] = []
        pending = dict(struct_defs)
        while pending:
            ready = [
                name
                for name in pending
                if not any(t in pending for t in self.defined_structs[name]["instance_vars"].values())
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
        if info.get("is_dataclass") and info["instance_vars"]:
            params = ", ".join(f"{c_type} {name}" for name, c_type in info["instance_vars"].items())
            prototypes.append(f"{node.name}* make_{node.name}({params});")
        elif not info.get("is_dataclass") and not info.get("is_namedtuple") and not self._has_init(node):
            prototypes.append(f"{node.name}* {node.name}_new(void);")
        for method in self._extract_methods(node):
            signature, return_type = self._method_signature(node.name, method)
            self.function_return_types[self._method_c_name(node.name, method)] = return_type
            c_name = self._method_c_name(node.name, method)
            self._param_types[c_name] = [t for t, _ in self._method_params(method)]
            refs = self._method_ref_params(method)
            self._ref_param_names[c_name] = [name if name in refs else None for _, name in self._method_params(method)]
            prototypes.append(f"{signature};")
        return prototypes

    def _convert_class(self, node: ast.ClassDef) -> str:
        """Convert a class's constructor and methods; its struct is emitted by _register_class."""
        info = self.defined_structs[node.name]
        parts = []
        if info.get("is_dataclass") or info.get("is_namedtuple"):
            # The generated constructor takes the fields; methods are translated as for any class.
            if info.get("is_dataclass") and info["instance_vars"]:
                parts.append(self._generate_dataclass_constructor(node.name, info["instance_vars"]))
            parts.extend(self._generate_method(node.name, m) for m in self._extract_methods(node))
            return "\n\n".join(parts)
        if not self._has_init(node):
            parts.append(
                f"{node.name}* {node.name}_new(void) {{\n    return multigen_new_instance(sizeof({node.name}));\n}}"
            )
        for method in self._extract_methods(node):
            if method.name == "__init__":
                parts.append(self._generate_constructor(node.name, method))
            else:
                parts.append(self._generate_method(node.name, method))
        return "\n\n".join(parts)

    def _has_init(self, node: ast.ClassDef) -> bool:
        return any(method.name == "__init__" for method in self._extract_methods(node))

    @staticmethod
    def _method_c_name(class_name: str, method: ast.FunctionDef) -> str:
        return f"{class_name}_new" if method.name == "__init__" else f"{class_name}_{method.name}"

    def _method_params(self, method: ast.FunctionDef) -> list[tuple[str, str]]:
        """Return (c_type, name) for a method's parameters after self."""
        return [(self._annotation_c_type(arg.annotation), arg.arg) for arg in method.args.args[1:]]

    def _method_ref_params(self, method: ast.FunctionDef) -> set[str]:
        """Names of a method's container parameters it mutates in place, which it takes by pointer."""
        probe = copy.deepcopy(method)
        probe.name = "__mgen_method"
        module = ast.Module(body=[*getattr(self, "_module_functions", []), probe], type_ignores=[])
        mutated = find_in_place_mutated_params(module, augmented_mutates=True).get(probe.name, set())
        return {
            name
            for c_type, name in self._method_params(method)
            if (name in mutated and c_type.startswith(("vec_", "map_", "set_")) and not c_type.endswith("*"))
        }

    def _method_signature(self, class_name: str, method: ast.FunctionDef) -> tuple[str, str]:
        """Return a method's (or constructor's) C signature and return type."""
        refs = self._method_ref_params(method)
        params = [
            f"{c_type}* {name}__ref"
            if name in refs
            else f"{c_type} {name}{'__arg' if self._rebinds_str_param(method, c_type, name) else ''}"
            for c_type, name in self._method_params(method)
        ]
        if method.name == "__init__":
            return f"{class_name}* {class_name}_new({', '.join(params) or 'void'})", f"{class_name}*"
        return_type = self._annotation_c_type(method.returns) if method.returns else "void"
        params_str = ", ".join([f"{class_name}* self", *params])
        return f"{return_type} {class_name}_{method.name}({params_str})", return_type

    def _extract_instance_variables(self, class_node: ast.ClassDef) -> dict[str, str]:
        """Collect the fields __init__ assigns anywhere in its body, with their C types."""
        instance_vars: dict[str, str] = {}
        for init in self._extract_methods(class_node):
            if init.name != "__init__":
                continue
            # Infer field types with the parameters in scope; their annotations type the fields copied from them.
            saved = self.variable_context
            self.variable_context = {name: c_type for c_type, name in self._method_params(init)}
            # A field read later in __init__, as in `self.n = -self.n`, has the type collected so far.
            self.variable_context["self"] = f"{class_node.name}*"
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
                            if isinstance(value, _CONTAINER_NODES):
                                raise UnsupportedFeatureError(
                                    f"Field '{target.attr}' of '{class_node.name}' holds a container; "
                                    f"annotate its type, as in self.{target.attr}: list[int] = []"
                                )
                            var_type = self._infer_expression_type(value)
                        previous = instance_vars.get(target.attr, var_type)
                        if {previous, var_type} == {"int", "double"}:
                            var_type = "double"
                        elif previous != var_type:
                            raise UnsupportedFeatureError(
                                f"Field '{target.attr}' of '{class_node.name}' is assigned both {previous} and {var_type}"
                            )
                        instance_vars[target.attr] = var_type
            finally:
                self.variable_context = saved
                del self.defined_structs[class_node.name]
        return instance_vars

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

        if instance_vars:
            for var_name, var_type in instance_vars.items():
                lines.append(f"    {var_type} {var_name};")
        else:
            # Empty struct needs at least one member in C
            lines.append("    char _dummy;  // Empty struct placeholder")

        lines.append(f"}} {class_name};")

        return "\n".join(lines)

    def _generate_constructor(self, class_name: str, init_method: ast.FunctionDef) -> str:
        """Generate the constructor: __init__ runs as a method on a zeroed local struct."""
        for node in ast.walk(init_method):
            if isinstance(node, ast.Try):
                raise UnsupportedFeatureError(f"try in __init__ of '{class_name}' is not supported")
        signature, _ = self._method_signature(class_name, init_method)
        self._enter_function_scope(init_method)
        old_function, old_ast = self.current_function, self.current_function_ast
        self.current_function, self.current_function_ast = f"{class_name}_new", init_method
        self._in_constructor = True
        # An exception in __init__ frees the instance, unless __init__ gave it to something else.
        made = ast.Call(ast.Name(class_name, ast.Load()), [], [])
        may_raise = any(isinstance(n, (ast.Raise, ast.Call, ast.Subscript, ast.BinOp)) for n in ast.walk(init_method))
        owner: list[str] = []
        self._return_object = "return obj;"
        if may_raise and self._ownership.is_fresh(made, "instance"):
            owner = [f"MGEN_OWN(obj, {class_name}_drop_object);"]
            self._return_object = "return ({ __auto_type __mgen_made = obj; obj = NULL; __mgen_made; });"
        self.variable_context["self"] = f"{class_name}*"
        for c_type, name in self._method_params(init_method):
            self.variable_context[name] = c_type

        body_lines: list[str] = []
        for stmt in init_method.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        refs = self._method_ref_params(init_method)
        _refuse_rebound_ref_params(init_method, refs)
        self._refuse_mutated_and_rebound_params(init_method, self._method_params(init_method))
        refuse_aliasing(init_method, self)
        body_lines = _alias_ref_params(
            [
                f"{class_name}* obj = multigen_new_instance(sizeof *obj);",
                f"{class_name}* self = obj;",
                *owner,
                *self._scope_lines(self._method_params(init_method), body_lines),
                *body_lines,
                self._return_object,
            ],
            refs,
        )

        self._in_constructor = False
        self.current_function, self.current_function_ast = old_function, old_ast
        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)
        return f"{signature} {{\n{body}\n}}"

    def _generate_method(self, class_name: str, method: ast.FunctionDef) -> str:
        """Generate C function for class method."""
        signature, _ = self._method_signature(class_name, method)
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
        refs = self._method_ref_params(method)
        _refuse_rebound_ref_params(method, refs)
        self._refuse_mutated_and_rebound_params(method, self._method_params(method))
        body_lines = _alias_ref_params(_escape_struct_locals(body_lines, method), refs)
        refuse_aliasing(method, self)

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

    def _is_namedtuple(self, node: ast.ClassDef) -> bool:
        """Check if class inherits from NamedTuple.

        Args:
            node: Class definition node

        Returns:
            True if class inherits from NamedTuple

        Example:
            class Point(NamedTuple):
                x: int
                y: int
        """
        for base in node.bases:
            if isinstance(base, ast.Name):
                if base.id == "NamedTuple":
                    return True
            elif isinstance(base, ast.Attribute):
                if base.attr == "NamedTuple":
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

    def _generate_dataclass_constructor(self, struct_name: str, fields: dict[str, str]) -> str:
        """Generate constructor function for dataclass.

        Args:
            struct_name: Name of the struct
            fields: Dictionary of field names to C types

        Returns:
            C constructor function as string

        Example:
            make_Point(int x, int y) { return (Point){x, y}; }
        """
        # Create parameter list
        params = [f"{c_type} {name}" for name, c_type in fields.items()]
        params_str = ", ".join(params)

        # Create field list for initialization; the instance owns its strings.
        field_names = ", ".join(f"multigen_strdup({n})" if t == "char*" else n for n, t in fields.items())

        # Generate constructor function
        constructor = f"""{struct_name}* make_{struct_name}({params_str})
{{
    {struct_name}* obj = multigen_new_instance(sizeof *obj);
    *obj = ({struct_name}){{{field_names}}};
    return obj;
}}"""

        return constructor

    def _convert_list_comprehension(self, node: ast.ListComp) -> str:
        """Convert list comprehension; `k, v in d.items()` targets are typed for the comprehension only."""
        if len(node.generators) != 1:
            raise UnsupportedFeatureError("Multiple generators in list comprehensions not yet supported")
        generator = node.generators[0]
        items_loop = self._items_comprehension_loop(generator) if isinstance(generator.target, ast.Tuple) else None
        with self._scoped_types(items_loop[2] if items_loop else self._comprehension_target_type(generator)):
            return self._list_comprehension_code(node, generator, items_loop)

    def _comprehension_vec_type(self, element_type: str) -> str:
        """Return the list type a comprehension builds; list[str] is vec_cstr, as annotations declare it."""
        if element_type.endswith("*") and element_type[:-1] in self._shared_classes:
            _register_instance_containers(element_type[:-1])
            return f"vec_{element_type[:-1]}_ptr"
        if element_type in self.defined_structs:
            # A NamedTuple is a value: vec_<NT> would be declared before its struct.
            raise UnsupportedFeatureError(f"Lists of NamedTuples ({element_type}) are not supported")
        return _VEC_OF_ELEMENT.get(element_type) or f"vec_{self._sanitize_type_name(element_type)}"

    def _comprehension_types(self, generator: ast.comprehension) -> dict[str, str]:
        """Type a comprehension's loop variables: `k, v` over `d.items()`, or one name over a container."""
        if not isinstance(generator.target, ast.Tuple):
            return self._comprehension_target_type(generator)
        key_var, value_var = self._items_target_names(generator.target)
        dict_name = self._items_dict_name(generator.iter)
        types = self._dict_entry_types(self._held_type(dict_name))
        return {key_var: types[0], value_var: types[1]} if types else {}

    def _comprehension_target_type(self, generator: ast.comprehension) -> dict[str, str]:
        """Type a comprehension's loop variable by the element type of the container it iterates.

        Raises:
            UnsupportedFeatureError: The iterated container's element type is not int or float.
        """
        if (
            isinstance(generator.target, ast.Name)
            and isinstance(generator.iter, ast.Call)
            and isinstance(generator.iter.func, ast.Name)
            and generator.iter.func.id == "range"
        ):
            return {generator.target.id: "int"}
        if not (isinstance(generator.iter, (ast.Name, ast.Attribute)) and isinstance(generator.target, ast.Name)):
            return {}
        container_type = self._held_type(generator.iter)
        element = _ELEMENT_OF_CONTAINER.get(container_type)
        if element is None:
            raise UnsupportedFeatureError(f"Comprehensions over {container_type} are not supported")
        return {generator.target.id: element}

    def _list_comprehension_code(
        self, node: ast.ListComp, generator: ast.comprehension, items_loop: tuple[str, str, dict[str, str]] | None
    ) -> str:
        """Convert list comprehension to C loop with STC list operations.

        [expr for target in iter if condition] becomes:
        vec_type result = {0};
        for (...) {
            if (condition) {
                vec_type_push(&result, expr);
            }
        }
        """
        # Generate unique temporary variable name for the result
        temp_var = self._generate_temp_var_name("comp_result")

        # Infer result element type from the expression
        result_element_type = self._infer_expression_type(node.elt)
        result_container_type = self._comprehension_vec_type(result_element_type)
        self._used_containers.add(result_container_type)

        if items_loop is not None:
            loop_code, loop_var_decl, _ = items_loop

        elif not isinstance(generator.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported in comprehensions")

        # Handle range-based iteration (most common case)
        elif (
            isinstance(generator.iter, ast.Call)
            and isinstance(generator.iter.func, ast.Name)
            and generator.iter.func.id == "range"
        ):
            # Generate range-based for loop
            loop_var = generator.target.id
            prelude, header = self._range_loop(loop_var, generator.iter, set())
            loop_code = " ".join([*prelude, header])
            loop_var_decl = None  # No separate variable declaration needed for range

        # Handle iteration over container variables (e.g., for x in numbers)
        elif isinstance(generator.iter, (ast.Name, ast.Attribute)):
            loop_code, loop_var_decl = self._vec_comprehension_loop(generator)

        else:
            raise UnsupportedFeatureError("Non-range iterables in comprehensions not yet supported")

        # Handle conditions (if any)
        condition_code = self._comprehension_condition(generator)

        # Convert the expression; vec_cstr holds STC cstr, so a str element is copied in.
        expr_str = self._convert_expression(node.elt)
        if result_container_type == "vec_cstr":
            expr_str = f"cstr_from({expr_str})"

        # Generate the comprehension code differently based on iteration type
        # Use GCC statement expression syntax ({ ... }) to allow use in initializers
        # Note: Last expression in statement expression must end with semicolon
        mark, release = self._release_each(condition_code, expr_str)
        if loop_var_decl:
            # Container iteration requires extracting the element first
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {mark}{loop_code} {{
        {loop_var_decl}{condition_code}{result_container_type}_push(&{temp_var}, {expr_str});{release}
    }}
    {temp_var};
}})"""
        else:
            # Range-based iteration is simpler
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {mark}{loop_code} {{
        {condition_code}{result_container_type}_push(&{temp_var}, {expr_str});{release}
    }}
    {temp_var};
}})"""

        return comp_code

    def _convert_dict_comprehension(self, node: ast.DictComp) -> str:
        """Convert dict comprehension; `k, v in d.items()` targets are typed for the comprehension only."""
        if len(node.generators) != 1:
            raise UnsupportedFeatureError("Multiple generators in dict comprehensions not yet supported")
        generator = node.generators[0]
        items_loop = self._items_comprehension_loop(generator) if isinstance(generator.target, ast.Tuple) else None
        with self._scoped_types(items_loop[2] if items_loop else self._comprehension_target_type(generator)):
            return self._dict_comprehension_code(node, generator, items_loop)

    def _dict_comprehension_code(
        self, node: ast.DictComp, generator: ast.comprehension, items_loop: tuple[str, str, dict[str, str]] | None
    ) -> str:
        """Convert dictionary comprehension to C loop with STC hashmap operations.

        {key_expr: value_expr for target in iter if condition} becomes:
        map_key_value result = {0};
        for (...) {
            if (condition) {
                map_key_value_insert(&result, key_expr, value_expr);
            }
        }
        """
        # Generate unique temporary variable name
        temp_var = self._generate_temp_var_name("dict_comp_result")

        # Infer key and value types
        key_type = self._infer_expression_type(node.key)
        value_type = self._infer_expression_type(node.value)
        if key_type not in ("int", "char*") or value_type not in _MAP_SUFFIX:
            raise UnsupportedFeatureError(
                f"{ast.unparse(node)} builds a dict[{_python_type(key_type)}, {_python_type(value_type)}]; "
                "dict comprehensions need int or str keys and int, float or str values"
            )

        key_sanitized = self._sanitize_type_name(key_type)
        val_sanitized = self._sanitize_type_name(value_type)

        # String-keyed maps use the runtime's map, held by pointer.
        str_map = _str_map(f"map_str_{val_sanitized}") if key_sanitized == "str" else None
        if str_map:
            result_container_type = f"{str_map[0]}_t*"
        else:
            result_container_type = f"map_{key_sanitized}_{val_sanitized}"
            self._used_containers.add(result_container_type)

        loop_var: str | None
        if items_loop is not None:
            loop_code, tuple_unpacking_code, _ = items_loop
            loop_var = None  # Signal that we're using tuple unpacking
        elif isinstance(generator.target, ast.Name):
            loop_var = generator.target.id
            tuple_unpacking_code = ""

            # Handle range-based iteration
            if (
                isinstance(generator.iter, ast.Call)
                and isinstance(generator.iter.func, ast.Name)
                and generator.iter.func.id == "range"
            ):
                prelude, header = self._range_loop(loop_var, generator.iter, set())
                loop_code = " ".join([*prelude, header])
            elif isinstance(generator.iter, (ast.Name, ast.Attribute)):
                loop_code, tuple_unpacking_code = self._vec_comprehension_loop(generator)
            else:
                raise UnsupportedFeatureError("Non-range iterables in dict comprehensions not yet supported")
        else:
            raise UnsupportedFeatureError("Only simple loop variables or 2-tuple unpacking supported in comprehensions")

        # Handle conditions (if any)
        condition_code = self._comprehension_condition(generator)

        # Convert the key and value expressions
        binds, (key, value) = self._bind_in_order([node.key, node.value])
        key_str = self._convert_expression(key)
        value_str = self._convert_expression(value)
        opening, closing = (f"{{ {' '.join(binds)} ", " }") if binds else ("", "")

        # Generate the comprehension code using GCC statement expression syntax
        # If we have tuple unpacking, insert the unpacking code in the loop body
        # The binding of the loop target: tuple unpacking, or a list element; empty for range().
        loop_body_prefix = tuple_unpacking_code
        mark, release = self._release_each(condition_code, opening, key_str, value_str)

        # Generate code based on whether we're using fallback or STC types
        if str_map:
            # Fallback type uses pointer and different API
            comp_code = f"""({{
    {result_container_type} {temp_var} = {str_map[0]}_new();
    {mark}{loop_code} {{
        {loop_body_prefix}{condition_code}{opening}{str_map[0]}_insert({temp_var}, {key_str}, {value_str});{closing}{release}
    }}
    {temp_var};
}})"""
        else:
            # STC type uses struct and STC API
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {mark}{loop_code} {{
        {loop_body_prefix}{condition_code}{opening}{result_container_type}_insert_or_assign(&{temp_var}, {key_str}, {value_str});{closing}{release}
    }}
    {temp_var};
}})"""

        return comp_code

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

    def _vec_comprehension_loop(self, generator: ast.comprehension) -> tuple[str, str]:
        """Return (loop header, binding of the target) for a comprehension over a list variable or field."""
        assert isinstance(generator.target, ast.Name)
        vec_type = self._held_type(generator.iter)
        if not vec_type.startswith("vec_"):
            raise UnsupportedFeatureError(
                f"Comprehensions over {_python_type(vec_type) or ast.unparse(generator.iter)} are not supported"
            )
        container, index = self._convert_expression(generator.iter), self._generate_temp_var_name("idx")
        loop = f"for (size_t {index} = 0; {index} < {vec_type}_size(&{container}); {index}++)"
        element = _element_read(vec_type, f"{vec_type}_at(&{container}, {index})")
        target = generator.target.id
        return loop, f"{self.variable_context[target]} {target} = {element};\n        "

    def _convert_set_comprehension(self, node: ast.SetComp) -> str:
        """Convert set comprehension to C loop with STC hset operations.

        {expr for target in iter if condition} becomes:
        set_type result = {0};
        for (...) {
            if (condition) {
                set_type_insert(&result, expr);
            }
        }
        """
        if len(node.generators) != 1:
            raise UnsupportedFeatureError("Multiple generators in set comprehensions not yet supported")
        with self._scoped_types(self._comprehension_target_type(node.generators[0])):
            return self._set_comprehension_code(node)

    def _set_comprehension_code(self, node: ast.SetComp) -> str:
        """Convert a set comprehension whose loop variable is already typed."""
        temp_var = self._generate_temp_var_name("set_comp_result")

        # Infer element type from the expression
        element_type = self._infer_expression_type(node.elt)
        result_container_type = f"set_{self._sanitize_type_name(element_type)}"
        self._used_containers.add(result_container_type)

        generator = node.generators[0]

        # Extract loop variable and iterable
        if not isinstance(generator.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported in set comprehensions")

        loop_var = generator.target.id

        # Track if we need to declare loop variable inside loop body
        loop_var_decl = None

        # Handle range-based iteration
        if (
            isinstance(generator.iter, ast.Call)
            and isinstance(generator.iter.func, ast.Name)
            and generator.iter.func.id == "range"
        ):
            prelude, header = self._range_loop(loop_var, generator.iter, set())
            loop_code = " ".join([*prelude, header])
        # Handle container iteration (for x in set/list/dict)
        elif isinstance(generator.iter, (ast.Name, ast.Attribute)):
            container_name = self._convert_expression(generator.iter)
            container_type = self._held_type(generator.iter) or None

            if container_type and container_type.startswith("set_"):
                # Iterate over set using STC iterator
                iter_var = self._generate_temp_var_name("iter")
                loop_code = f"{container_type}_iter {iter_var} = {container_type}_begin(&{container_name});\n    for (; {iter_var}.ref; {container_type}_next(&{iter_var}))"
                loop_var_decl = (
                    f"{self.variable_context[loop_var]} {loop_var} = {_element_read(container_type, f'{iter_var}.ref')}"
                )
            elif container_type and container_type.startswith("vec_"):
                index_var = self._generate_temp_var_name("idx")
                loop_code = f"for (size_t {index_var} = 0; {index_var} < {container_type}_size(&{container_name}); {index_var}++)"
                element = _element_read(container_type, f"{container_type}_at(&{container_name}, {index_var})")
                loop_var_decl = f"{self.variable_context[loop_var]} {loop_var} = {element}"
            else:
                raise UnsupportedFeatureError(f"Set comprehension over {container_type} not yet supported")
        else:
            raise UnsupportedFeatureError("Non-range iterables in set comprehensions not yet supported")

        # Handle conditions (if any)
        condition_code = self._comprehension_condition(generator)

        # Convert the expression
        expr_str = self._convert_expression(node.elt)

        # Generate the comprehension code using GCC statement expression syntax
        # If we have a loop_var_decl, add it inside the loop body
        loop_body_prefix = ""
        if loop_var_decl:
            loop_body_prefix = f"{loop_var_decl};\n        "

        mark, release = self._release_each(condition_code, expr_str)
        comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {mark}{loop_code} {{
        {loop_body_prefix}{condition_code}{self._set_add(result_container_type, temp_var, expr_str)};{release}
    }}
    {temp_var};
}})"""

        return comp_code

    def _convert_list_literal(self, expr: ast.List) -> str:
        """Convert a list literal in expression position to a statement expression that builds the vec."""
        if not expr.elts:
            return "{0}"
        held = self._uniform_type(expr.elts) or ""
        vec_type = _VEC_OF_ELEMENT.get(held) or _VEC_OF_ROW.get(held)
        if vec_type is None:
            raise UnsupportedFeatureError(
                "List literals outside an annotated assignment need int, float or str elements of one type, "
                "or lists of int or float"
            )
        self._used_containers.add(vec_type)
        result = self._generate_temp_var_name("list")
        pushes = []
        for element in expr.elts:
            code = self._convert_expression(element)
            if vec_type == "vec_cstr":
                code = f"cstr_lit({code})" if isinstance(element, ast.Constant) else f"cstr_from({code})"
            pushes.append(f"{vec_type}_push(&{result}, {code});")
        return f"({{ {vec_type} {result} = {{0}}; {' '.join(pushes)} {result}; }})"

    def _convert_dict_literal(self, expr: ast.Dict) -> str:
        """Convert an empty dict literal; a non-empty one is refused, since its elements were dropped."""
        if expr.keys:
            raise UnsupportedFeatureError("Non-empty dict literals are only supported in an annotated assignment")
        return "{0}"

    def _convert_set_literal(self, expr: ast.Set) -> str:
        """Convert an empty set literal; a non-empty one is refused, since its elements were dropped."""
        if expr.elts:
            raise UnsupportedFeatureError("Non-empty set literals are only supported in an annotated assignment")
        return "{0}"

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
