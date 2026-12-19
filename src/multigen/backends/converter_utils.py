"""Common converter utilities for reducing code duplication across backends.

This module provides utility functions and mixins that can be used by all backend
converters to reduce code duplication while maintaining language-specific flexibility.
"""

import ast
from typing import Any, Optional

# ============================================================================
# AST Normalization (Generator Expressions -> List Comprehensions)
# ============================================================================


class _GeneratorExpNormalizer(ast.NodeTransformer):
    """Rewrite GeneratorExp nodes to ListComp nodes.

    Since MGen uses eager collection, generator expressions are semantically
    equivalent to list comprehensions. This normalizer rewrites them early
    so all existing comprehension handling works unchanged.
    """

    def visit_GeneratorExp(self, node: ast.GeneratorExp) -> ast.ListComp:
        """Replace GeneratorExp with ListComp (identical structure)."""
        self.generic_visit(node)
        new_node = ast.ListComp(
            elt=node.elt,
            generators=node.generators,
        )
        return ast.copy_location(new_node, node)

    def visit_comprehension(self, node: ast.comprehension) -> ast.comprehension:
        """Merge `if a if b` into `if a and b`: Python short-circuits both the same way."""
        self.generic_visit(node)
        if len(node.ifs) > 1:
            node.ifs = [ast.copy_location(ast.BoolOp(op=ast.And(), values=node.ifs), node.ifs[0])]
        return node


def normalize_ast(tree: ast.Module) -> ast.Module:
    """Normalize AST: generator expressions become list comprehensions, and
    multiple comprehension `if` clauses become one `and`.

    Args:
        tree: Parsed AST module

    Returns:
        Transformed AST with GeneratorExp nodes replaced by ListComp
    """
    result = _GeneratorExpNormalizer().visit(tree)
    assert isinstance(result, ast.Module)
    return result


# ============================================================================
# Common AST Analysis Utilities
# ============================================================================


def is_main_guard(stmt: ast.stmt) -> bool:
    """Check if a statement is `if __name__ == "__main__":`, which the generated entry point replaces."""
    if not isinstance(stmt, ast.If) or stmt.orelse:
        return False
    test = stmt.test
    return (
        isinstance(test, ast.Compare)
        and isinstance(test.left, ast.Name)
        and test.left.id == "__name__"
        and len(test.ops) == 1
        and isinstance(test.ops[0], ast.Eq)
        and isinstance(test.comparators[0], ast.Constant)
        and test.comparators[0].value == "__main__"
    )


def synthesize_field_init(node: ast.ClassDef) -> Optional[ast.FunctionDef]:
    """Return the __init__ a dataclass or NamedTuple gets from its annotated class-body fields.

    Returns None when the class defines __init__ itself or declares no fields.
    """
    if any(isinstance(stmt, ast.FunctionDef) and stmt.name == "__init__" for stmt in node.body):
        return None
    fields = [stmt for stmt in node.body if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name)]
    if not fields:
        return None
    args = [ast.arg(arg="self")]
    body: list[ast.stmt] = []
    for field in fields:
        assert isinstance(field.target, ast.Name)
        name = field.target.id
        args.append(ast.arg(arg=name, annotation=field.annotation))
        self_attr = ast.Attribute(value=ast.Name(id="self", ctx=ast.Load()), attr=name, ctx=ast.Store())
        body.append(
            ast.AnnAssign(
                target=self_attr, annotation=field.annotation, value=ast.Name(id=name, ctx=ast.Load()), simple=0
            )
        )
    init = ast.FunctionDef(
        name="__init__",
        args=ast.arguments(posonlyargs=[], args=args, kwonlyargs=[], kw_defaults=[], defaults=[]),
        body=body,
        decorator_list=[],
        returns=ast.Constant(value=None),
    )
    setattr(init, "type_params", [])  # noqa: B010 - a field from Python 3.12; mypy targets 3.9
    return ast.fix_missing_locations(ast.copy_location(init, node))


def with_field_init(node: ast.ClassDef) -> ast.ClassDef:
    """Return the class with its dataclass/NamedTuple __init__ in place of the class-body field annotations."""
    init = synthesize_field_init(node)
    if init is None:
        return node
    body = [init, *(stmt for stmt in node.body if not isinstance(stmt, ast.AnnAssign))]
    new = ast.ClassDef(
        name=node.name, bases=node.bases, keywords=node.keywords, body=body, decorator_list=node.decorator_list
    )
    setattr(new, "type_params", getattr(node, "type_params", []))  # noqa: B010 - a field from Python 3.12
    return ast.copy_location(new, node)


def uses_comprehensions(node: ast.Module) -> bool:
    """Check if module uses any comprehensions.

    Args:
        node: AST Module node

    Returns:
        True if module contains list/dict/set comprehensions or generator expressions
    """
    for child in ast.walk(node):
        if isinstance(child, (ast.ListComp, ast.DictComp, ast.SetComp, ast.GeneratorExp)):
            return True
    return False


def uses_classes(node: ast.Module) -> bool:
    """Check if module defines any classes.

    Args:
        node: AST Module node

    Returns:
        True if module contains class definitions
    """
    for item in node.body:
        if isinstance(item, ast.ClassDef):
            return True
    return False


def uses_string_methods(node: ast.Module) -> set[str]:
    """Detect which string methods are used in the module.

    Args:
        node: AST Module node

    Returns:
        Set of string method names used (upper, lower, strip, etc.)
    """
    methods = set()
    for child in ast.walk(node):
        if isinstance(child, ast.Call) and isinstance(child.func, ast.Attribute):
            method_name = child.func.attr
            if method_name in ["upper", "lower", "strip", "find", "replace", "split"]:
                methods.add(method_name)
    return methods


def uses_builtin_functions(node: ast.Module) -> set[str]:
    """Detect which built-in functions are used in the module.

    Args:
        node: AST Module node

    Returns:
        Set of built-in function names used
    """
    builtins = set()
    for child in ast.walk(node):
        if isinstance(child, ast.Call) and isinstance(child.func, ast.Name):
            func_name = child.func.id
            if func_name in ["abs", "len", "min", "max", "sum", "bool", "str", "range", "print"]:
                builtins.add(func_name)
    return builtins


_MUTATING_METHODS = frozenset(
    {
        "append",
        "extend",
        "insert",
        "pop",
        "remove",
        "clear",
        "sort",
        "reverse",
        "add",
        "discard",
        "update",
        "setdefault",
        "popitem",
    }
)
MUTATING_METHODS = _MUTATING_METHODS


def find_in_place_mutated_params(module: ast.Module, augmented_mutates: bool = False) -> dict[str, set[str]]:
    """Map each top-level function to the parameters it mutates in place.

    A parameter counts when the function stores through it (``p[i] = v``,
    ``p[i] += v``, ``del p[i]``), calls a mutating method on it, or passes it
    to a module function that mutates that argument. A parameter the function
    also rebinds (``p = ...``) is excluded: the caller never sees that object.
    With ``augmented_mutates``, ``p += q`` counts too: on a list it extends the caller's object.
    """
    functions = {f.name: f for f in module.body if isinstance(f, ast.FunctionDef)}
    params = {name: [a.arg for a in f.args.args] for name, f in functions.items()}

    def subscript_base(target: ast.expr) -> Optional[str]:
        if isinstance(target, ast.Subscript) and isinstance(target.value, ast.Name):
            return target.value.id
        return None

    direct: dict[str, set[str]] = {}
    rebound: dict[str, set[str]] = {}
    for name, func in functions.items():
        own = set(params[name])
        hits: set[str] = set()
        rebinds: set[str] = set()
        for node in ast.walk(func):
            targets: list[ast.expr] = []
            if isinstance(node, ast.Assign):
                targets = node.targets
            elif isinstance(node, (ast.AugAssign, ast.AnnAssign)):
                targets = [node.target]
            elif isinstance(node, ast.Delete):
                targets = node.targets
            for target in targets:
                base = subscript_base(target)
                if base in own:
                    hits.add(base)
                elif isinstance(target, ast.Name) and target.id in own and isinstance(node, ast.AugAssign):
                    if augmented_mutates:
                        hits.add(target.id)
                elif isinstance(target, ast.Name) and target.id in own:
                    rebinds.add(target.id)
            if (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and isinstance(node.func.value, ast.Name)
                and node.func.value.id in own
                and node.func.attr in _MUTATING_METHODS
            ):
                hits.add(node.func.value.id)
        direct[name] = hits
        rebound[name] = rebinds

    # Propagate through calls between module functions until nothing changes.
    mutated = {name: direct[name] - rebound[name] for name in functions}
    changed = True
    while changed:
        changed = False
        for name, func in functions.items():
            for node in ast.walk(func):
                if not (isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and node.func.id in functions):
                    continue
                callee = node.func.id
                for index, arg in enumerate(node.args):
                    if (
                        isinstance(arg, ast.Name)
                        and arg.id in params[name]
                        and index < len(params[callee])
                        and params[callee][index] in mutated[callee]
                        and arg.id not in mutated[name]
                        and arg.id not in rebound[name]
                    ):
                        mutated[name].add(arg.id)
                        changed = True

    return mutated


def extract_instance_variables(class_node: ast.ClassDef) -> dict[str, Optional[ast.expr]]:
    """Extract instance variables from a class __init__ method.

    Args:
        class_node: AST ClassDef node

    Returns:
        Dictionary mapping variable names to their type annotations (or None if not annotated)
    """
    variables: dict[str, Optional[ast.expr]] = {}

    # Find __init__ method
    for item in class_node.body:
        if isinstance(item, ast.FunctionDef) and item.name == "__init__":
            # Look for self.x assignments
            for stmt in item.body:
                if isinstance(stmt, ast.Assign):
                    for target in stmt.targets:
                        if isinstance(target, ast.Attribute) and isinstance(target.value, ast.Name):
                            if target.value.id == "self":
                                variables[target.attr] = None

                elif isinstance(stmt, ast.AnnAssign):
                    if isinstance(stmt.target, ast.Attribute) and isinstance(stmt.target.value, ast.Name):
                        if stmt.target.value.id == "self":
                            var_name = stmt.target.attr
                            # Store annotation for type inference
                            variables[var_name] = stmt.annotation

    return variables


def extract_methods(class_node: ast.ClassDef) -> list[ast.FunctionDef]:
    """Extract methods from a class (excluding __init__).

    Args:
        class_node: AST ClassDef node

    Returns:
        List of FunctionDef nodes for methods
    """
    methods = []
    for item in class_node.body:
        if isinstance(item, ast.FunctionDef) and item.name != "__init__":
            methods.append(item)
    return methods


# ============================================================================
# Common Type Inference Utilities
# ============================================================================


def infer_basic_type_from_constant(value: Any) -> Optional[str]:
    """Infer Python type from constant value.

    Args:
        value: Python constant value

    Returns:
        Type name string or None if cannot infer
    """
    if isinstance(value, bool):
        return "bool"
    elif isinstance(value, int):
        return "int"
    elif isinstance(value, float):
        return "float"
    elif isinstance(value, str):
        return "str"
    elif value is None:
        return "None"
    return None


def infer_type_from_ast_node(node: ast.expr) -> Optional[str]:
    """Infer Python type from AST expression node.

    Args:
        node: AST expression node

    Returns:
        Type name string or None if cannot infer
    """
    if isinstance(node, ast.Constant):
        return infer_basic_type_from_constant(node.value)
    elif isinstance(node, ast.List):
        return "list"
    elif isinstance(node, ast.Dict):
        return "dict"
    elif isinstance(node, ast.Set):
        return "set"
    elif isinstance(node, (ast.ListComp, ast.GeneratorExp)):
        return "list"
    elif isinstance(node, ast.DictComp):
        return "dict"
    elif isinstance(node, ast.SetComp):
        return "set"
    return None


# ============================================================================
# Common Operator Mapping Utilities
# ============================================================================


# Standard operator mappings that are common across C-family languages
STANDARD_BINARY_OPERATORS = {
    ast.Add: "+",
    ast.Sub: "-",
    ast.Mult: "*",
    ast.Div: "/",
    ast.Mod: "%",
    ast.BitOr: "|",
    ast.BitXor: "^",
    ast.BitAnd: "&",
    ast.LShift: "<<",
    ast.RShift: ">>",
}

STANDARD_UNARY_OPERATORS = {
    ast.UAdd: "+",
    ast.USub: "-",
    ast.Not: "!",
    ast.Invert: "~",
}

STANDARD_COMPARISON_OPERATORS = {
    ast.Eq: "==",
    ast.NotEq: "!=",
    ast.Lt: "<",
    ast.LtE: "<=",
    ast.Gt: ">",
    ast.GtE: ">=",
}


def get_standard_binary_operator(op: ast.operator) -> Optional[str]:
    """Get standard binary operator symbol for C-family languages.

    Args:
        op: AST operator node

    Returns:
        Operator symbol or None if not standard
    """
    return STANDARD_BINARY_OPERATORS.get(type(op))


def get_standard_unary_operator(op: ast.unaryop) -> Optional[str]:
    """Get standard unary operator symbol for C-family languages.

    Args:
        op: AST unary operator node

    Returns:
        Operator symbol or None if not standard
    """
    return STANDARD_UNARY_OPERATORS.get(type(op))


def get_standard_comparison_operator(op: ast.cmpop) -> Optional[str]:
    """Get standard comparison operator symbol for C-family languages.

    Args:
        op: AST comparison operator node

    Returns:
        Operator symbol or None if not standard
    """
    return STANDARD_COMPARISON_OPERATORS.get(type(op))


# ============================================================================
# Common String Utilities
# ============================================================================


_SHARED_ESCAPES = {
    "\\": "\\\\",
    '"': '\\"',
    "\n": "\\n",
    "\r": "\\r",
    "\t": "\\t",
}


def _is_control(ch: str) -> bool:
    """Report whether a character must never appear raw inside a string literal."""
    return ord(ch) < 0x20 or ord(ch) == 0x7F


def escape_string_for_c_family(s: str) -> str:
    r"""Escape a string for a C/C++/Go string literal body.

    Control characters use three-digit octal rather than ``\\x``: hex escapes are
    greedy in C, so ``"\\x0"`` followed by ``"a"`` would silently merge into one
    character.

    Args:
        s: Raw Python string value

    Returns:
        Escaped body, without the surrounding quotes
    """
    out: list[str] = []
    for ch in s:
        escaped = _SHARED_ESCAPES.get(ch)
        if escaped is not None:
            out.append(escaped)
        elif _is_control(ch):
            out.append(f"\\{ord(ch):03o}")
        else:
            out.append(ch)
    return "".join(out)


def escape_string_for_rust(s: str) -> str:
    r"""Escape a string for a Rust string literal body.

    Rust has no octal escapes and restricts ``\\x`` to ASCII, so control
    characters use the unambiguous ``\\u{..}`` form.

    Args:
        s: Raw Python string value

    Returns:
        Escaped body, without the surrounding quotes
    """
    out: list[str] = []
    for ch in s:
        escaped = _SHARED_ESCAPES.get(ch)
        if escaped is not None:
            out.append(escaped)
        elif _is_control(ch):
            out.append(f"\\u{{{ord(ch):x}}}")
        else:
            out.append(ch)
    return "".join(out)


def escape_string_for_haskell(s: str) -> str:
    r"""Escape a string for a Haskell string literal body.

    Haskell numeric escapes are decimal and variable length, so a ``\\&``
    separator is needed whenever a digit follows one - otherwise ``\\1`` followed
    by ``2`` reads as character 12.

    Args:
        s: Raw Python string value

    Returns:
        Escaped body, without the surrounding quotes
    """
    out: list[str] = []
    after_numeric = False
    for ch in s:
        escaped = _SHARED_ESCAPES.get(ch)
        if escaped is not None:
            out.append(escaped)
            after_numeric = False
        elif _is_control(ch):
            out.append(f"\\{ord(ch)}")
            after_numeric = True
        else:
            if after_numeric and ch.isdigit():
                out.append("\\&")
            out.append(ch)
            after_numeric = False
    return "".join(out)


def escape_string_for_ocaml(s: str) -> str:
    """Escape a string for an OCaml string literal body.

    OCaml decimal escapes are exactly three digits, so no separator is needed.

    Args:
        s: Raw Python string value

    Returns:
        Escaped body, without the surrounding quotes
    """
    out: list[str] = []
    for ch in s:
        escaped = _SHARED_ESCAPES.get(ch)
        if escaped is not None:
            out.append(escaped)
        elif _is_control(ch):
            out.append(f"\\{ord(ch):03d}")
        else:
            out.append(ch)
    return "".join(out)


def to_snake_case(camel_str: str) -> str:
    """Convert CamelCase or mixedCase to snake_case.

    Args:
        camel_str: CamelCase or mixedCase string

    Returns:
        snake_case string
    """
    import re

    # Insert underscore before uppercase letters
    result = re.sub("(.)([A-Z][a-z]+)", r"\1_\2", camel_str)
    result = re.sub("([a-z0-9])([A-Z])", r"\1_\2", result)
    return result.lower()


def to_camel_case(snake_str: str) -> str:
    """Convert snake_case to CamelCase.

    Args:
        snake_str: snake_case string

    Returns:
        CamelCase string
    """
    components = snake_str.split("_")
    return "".join(word.capitalize() for word in components)


def to_mixed_case(snake_str: str) -> str:
    """Convert snake_case to mixedCase (camelCase with lowercase first letter).

    Args:
        snake_str: snake_case string

    Returns:
        mixedCase string
    """
    if not snake_str:
        return snake_str

    components = snake_str.split("_")
    if len(components) == 1:
        return snake_str.lower()

    return components[0].lower() + "".join(word.capitalize() for word in components[1:])


# ============================================================================
# Common Default Value Utilities
# ============================================================================


# Default values for common types across languages
COMMON_DEFAULT_VALUES = {
    "int": "0",
    "float": "0.0",
    "bool": "false",
    "str": '""',
}


def get_numeric_default(type_name: str) -> Optional[str]:
    """Get default value for numeric types.

    Args:
        type_name: Type name

    Returns:
        Default value or None if not numeric
    """
    if "int" in type_name.lower():
        return "0"
    elif "float" in type_name.lower() or "double" in type_name.lower():
        return "0.0"
    return None


# ============================================================================
# Common Augmented Assignment Operator Mapping
# ============================================================================


AUGMENTED_ASSIGNMENT_OPERATORS = {
    ast.Add: "+=",
    ast.Sub: "-=",
    ast.Mult: "*=",
    ast.Div: "/=",
    ast.Mod: "%=",
    ast.BitOr: "|=",
    ast.BitXor: "^=",
    ast.BitAnd: "&=",
    ast.LShift: "<<=",
    ast.RShift: ">>=",
}


def get_augmented_assignment_operator(op: ast.operator) -> Optional[str]:
    """Get augmented assignment operator symbol.

    Args:
        op: AST operator node

    Returns:
        Augmented assignment operator (+=, -=, etc.) or None
    """
    return AUGMENTED_ASSIGNMENT_OPERATORS.get(type(op))


# ============================================================================
# F-String Format Spec Utilities
# ============================================================================


def extract_format_spec(node: ast.FormattedValue) -> Optional[str]:
    """Extract the format specification string from a FormattedValue node.

    Args:
        node: AST FormattedValue node (from f-string)

    Returns:
        Format spec string (e.g., ".2f", "d", "x") or None if no spec
    """
    if node.format_spec is None:
        return None
    if not isinstance(node.format_spec, ast.JoinedStr):
        return None
    parts: list[str] = []
    for value in node.format_spec.values:
        if isinstance(value, ast.Constant) and isinstance(value.value, str):
            parts.append(value.value)
        else:
            return None  # Dynamic format spec not supported
    return "".join(parts) if parts else None


def format_spec_to_printf(spec: str) -> str:
    """Convert Python format spec to C printf-style format string.

    Args:
        spec: Python format spec (e.g., ".2f", "d", "x", ".4e")

    Returns:
        Printf-style format string (e.g., "%.2f", "%d", "%x", "%.4e")
    """
    if not spec:
        return "%s"
    # Python format specs map fairly directly to printf
    # .2f -> %.2f, d -> %d, x -> %x, .4e -> %.4e, etc.
    return f"%{spec}"
