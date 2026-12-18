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
import re
from collections.abc import Iterator
from contextlib import contextmanager
from typing import Any

from ..converter_utils import (
    escape_string_for_c_family,
    extract_format_spec,
    find_in_place_mutated_params,
    get_augmented_assignment_operator,
    get_standard_binary_operator,
    get_standard_comparison_operator,
    get_standard_unary_operator,
    normalize_ast,
)
from ..errors import TypeMappingError, UnsupportedFeatureError
from ..preferences import BackendPreferences, CPreferences
from .container_codegen import ContainerCodeGenerator
from .containers import CContainerSystem
from .enhanced_type_inference import EnhancedTypeInferenceEngine, InferredType, TypeConfidence
from .ext.stc.nested_containers import NestedContainerManager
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
    """Return the C type of `c[i]` for a list or a non-string-keyed map, else None."""
    if container_type.startswith("map_") and not container_type.startswith("map_str_"):
        return {"int": "int", "double": "double"}.get(container_type.rsplit("_", 1)[1])
    return _ELEMENT_OF_CONTAINER.get(container_type) if container_type.startswith("vec_") else None


# C11 keywords, plus C23 keywords and the stdbool.h macros. A Python name spelled like one is
# renamed; int, float and bool are refused when bound, since they also name Python types.
_C_KEYWORDS = frozenset(
    "auto break case char const continue default do double else enum extern float for goto if inline int long "
    "register restrict return short signed sizeof static struct switch typedef union unsigned void volatile while "
    "alignas alignof bool constexpr false nullptr static_assert thread_local true typeof typeof_unqual".split()
)
_PYTHON_TYPE_KEYWORDS = frozenset({"int", "float", "bool"})


def _rename_c_keywords(tree: ast.Module) -> None:
    """Rename identifiers that are C keywords, so `long = 3` does not emit `long long long = 3`.

    Raises:
        UnsupportedFeatureError: The program binds int, float or bool.
    """
    bound: list[str] = []
    for node in ast.walk(tree):
        if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
            bound.append(node.id)
        elif isinstance(node, ast.arg):
            bound.append(node.arg)
        elif isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            bound.append(node.name)
    if shadowed := sorted(_PYTHON_TYPE_KEYWORDS.intersection(bound)):
        raise UnsupportedFeatureError(f"Binding the name {shadowed[0]!r} is not supported")

    def renamed(name: str) -> str:
        return f"__mgen_kw_{name}" if name in _C_KEYWORDS and name not in _PYTHON_TYPE_KEYWORDS else name

    for node in ast.walk(tree):
        if isinstance(node, ast.Name):
            node.id = renamed(node.id)
        elif isinstance(node, ast.arg):
            node.arg = renamed(node.arg)
        elif isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            node.name = renamed(node.name)
        elif isinstance(node, ast.Attribute):
            node.attr = renamed(node.attr)
        elif isinstance(node, ast.keyword) and node.arg:
            node.arg = renamed(node.arg)


# Builtins that reach the generic call path: a call to one there would bind to a C function of the
# same name (libc round) or to nothing. len, bool, abs, any, all and print are handled with the runtime.
_UNHANDLED_BUILTINS = frozenset(name for name in dir(builtins) if not name.startswith("_")) - {
    "len",
    "bool",
    "abs",
    "any",
    "all",
    "print",
}

_MAP_SUFFIX = {"int": "int", "double": "double", "char*": "str"}


def _refuse_unsupported_map(c_type: str) -> None:
    """Refuse a string-keyed map other than str to int, the only one the runtime implements."""
    if c_type.startswith("map_str_") and c_type != "map_str_int":
        value = c_type.removeprefix("map_str_")
        raise UnsupportedFeatureError(f"dict[str, {_PY_NAME.get(value, value)}] is not supported")


_PY_NAME = {"double": "float", "str": "str"}
_VEC_OF_ELEMENT = {"int": "vec_int", "double": "vec_double", "char*": "vec_cstr"}


def _c_comment(text: str) -> str:
    """Wrap text in a C block comment; a */ in the text would end the comment early."""
    return "/* " + text.replace("*/", "* /").replace("\n", "\n * ") + " */"


def _names_needing_hoist(function: ast.FunctionDef) -> set[str]:
    """Collect locals first bound inside a block and referenced outside it.

    Python scopes them to the function; a C declaration at the binding site
    would end with the block. A for loop declares its own target in C, so
    occurrences inside a loop over that name are not references.
    """
    first_binding: dict[str, tuple[int, ...]] = {}
    occurrences: dict[str, list[tuple[int, ...]]] = {}

    def visit_expressions(node: ast.AST, path: tuple[int, ...], loop_names: frozenset[str]) -> None:
        for inner in ast.walk(node):
            if isinstance(inner, ast.Name) and inner.id not in loop_names:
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


def _qualify_try_assigned(line: str, names: set[str]) -> str:
    """Declare a scalar local volatile if a try body assigns it."""
    match = _SCALAR_DECLARATION.match(line)
    if not match or match.group(3) not in names:
        return line
    indent, c_type, name = match.groups()
    # The pointer itself is what changes, so the qualifier follows the star.
    declared = f"{c_type} volatile" if c_type.endswith("*") else f"volatile {c_type}"
    return f"{indent}{declared} {name}{line[match.end() :]}"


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
        self._open_files: dict[str, str] = {}  # with-bound handle name -> mode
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
        self._writeback: list[str] = []
        # function -> per-position param name when passed by pointer, else None
        self._ref_param_names: dict[str, list[str | None]] = {}

        # String method converter (extracted for maintainability)
        self._string_converter = CStringMethodConverter()

        # Counter-based temp variable naming (replaces timestamp-based naming)
        # Maps prefix -> counter for generating sequential names like i0, i1, result0, etc.
        self._temp_var_counters: dict[str, int] = {}
        # Per-function: locals to declare at function scope, and their declarations.
        self._hoist: set[str] = set()
        self._hoisted_decls: list[str] = []

    def convert_code(self, source_code: str) -> str:
        """Convert Python source code to C code."""
        try:
            tree = ast.parse(source_code)
            tree = normalize_ast(tree)
            _rename_c_keywords(tree)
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
        self.mutated_params = find_in_place_mutated_params(node)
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

        # Container declarations go here, but are generated after the bodies that choose the types.
        declarations_at = len(parts)

        # Declarations come before any code, so definition order in the source does not matter:
        # forward typedefs, structs in field-dependency order, then every function's prototype.
        classes = [stmt for stmt in node.body if isinstance(stmt, ast.ClassDef)]
        struct_defs = {cls.name: self._register_class(cls) for cls in classes}
        parts.extend(f"typedef struct {cls.name} {cls.name};" for cls in classes)
        parts.extend(self._ordered_structs(struct_defs))
        prototypes = []
        for stmt in node.body:
            if isinstance(stmt, ast.FunctionDef):
                signature, return_type, params = self._function_signature(stmt)
                self.function_return_types[stmt.name] = return_type
                self._ref_param_names[stmt.name] = [name if is_ref else None for _, name, is_ref in params]
                prototypes.append(f"{signature};")
            elif isinstance(stmt, ast.ClassDef):
                prototypes.extend(self._class_prototypes(stmt))
        if prototypes:
            parts.extend([*prototypes, ""])

        # Convert functions and classes
        for stmt in node.body:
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
        if self._uses_containers(node) or self.uses_comprehensions or self.container_variables or self._used_containers:
            if container_mode == "generated":
                parts[declarations_at:declarations_at] = [*self._generate_inline_containers(), ""]
            else:
                parts[declarations_at:declarations_at] = [*self._generate_container_declarations(), ""]

        return _widen_python_int("\n".join(parts))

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
                self.includes_needed.add("#include <math.h>")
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
            self.includes_needed.add("#include <math.h>")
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
                ]
            )

            if self.container_variables or self._needs_containers():
                includes.append('#include "multigen_stc_bridge.h"')

            # Check if we need vanilla C string-to-int map (only in runtime mode)
            container_mode = self.preferences.get("container_mode", "runtime")
            if self._uses_str_int_map() and container_mode == "runtime":
                includes.append('#include "multigen_str_int_map.h"')

        # Note: STC includes are handled in _generate_container_declarations()
        # with proper defines, so we don't include them here

        # Add dynamically needed includes
        includes.extend(sorted(self.includes_needed))

        return includes

    def _uses_str_int_map(self) -> bool:
        """Check if the code uses map_str_int (vanilla C string-to-int map)."""
        # Check inferred types
        for inferred in self.inferred_types.values():
            if inferred.c_type == "map_str_int":
                return True
        # Check variable context
        for c_type in self.variable_context.values():
            if c_type == "map_str_int" or c_type == "multigen_str_int_map_t*":
                return True
        return False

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
            declarations += ["#define i_implement", '#include "stc/cstr.h"', "#undef i_implement", ""]

        # Now generate STC declarations for all unique types
        # Sort to ensure vec_int comes before vec_vec_int
        generated_types = set()
        for c_type in sorted(c_types_used, key=lambda x: (x.count("_"), x)):
            if c_type in generated_types:
                continue
            generated_types.add(c_type)

            if c_type.startswith("vec_"):
                # Extract element type
                element_type = c_type[4:]  # Remove "vec_"
                declarations.extend(
                    [
                        f"#define i_type {c_type}",
                        f"#define i_key {element_type}",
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
                    # Handle special case of string keys - use vanilla C implementation
                    if key_type == "str":
                        # Skip - will use multigen_str_int_map_t* directly, no STC needed
                        # The type mapping and includes are handled elsewhere
                        pass
                    else:
                        declarations.extend(
                            [
                                f"#define i_type {c_type}",
                                f"#define i_key {key_type}",
                                f"#define i_val {val_type}",
                                '#include "stc/hmap.h"',
                                "#undef i_type",
                                "#undef i_key",
                                "#undef i_val",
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
        ref_prologue: list[str] = []
        self._writeback = []
        self._ref_param_names[node.name] = [name if is_ref else None for _, name, is_ref in params]
        try_assigned = _names_assigned_in_try(node)
        for c_type, name, is_ref in params:
            self.variable_context[name] = c_type
            if is_ref:
                ref_prologue.append(f"{c_type} {name} = *{name}__ref;")
                self._writeback.append(f"*{name}__ref = {name};")
        gen_vec_type = return_type
        if is_generator:
            self._current_gen_vec_type = gen_vec_type

        # Convert function body
        body_lines = list(ref_prologue)

        # For generators, inject accumulator at start
        if is_generator:
            body_lines.append(f"{gen_vec_type} __mgen_result = {gen_vec_type}_init();")

        declarations_at = len(body_lines)
        for stmt in node.body:
            converted = self._convert_statement(stmt)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines[declarations_at:declarations_at] = self._hoisted_decls

        body_lines = [_qualify_try_assigned(line, try_assigned) for line in body_lines]
        body_lines = _escape_struct_locals(body_lines, node)

        # For generators, add return at end
        if is_generator:
            body_lines.append("return __mgen_result;")
        elif self._writeback and not (node.body and isinstance(node.body[-1], ast.Return)):
            body_lines.extend(self._writeback)
        self._writeback = []

        # Format function
        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)

        self.current_function = None
        self.current_function_ast = None
        if is_generator:
            self._current_gen_vec_type = ""
        return f"{signature} {{\n{body}\n}}"

    def _annotation_c_type(self, annotation: ast.expr | None) -> str:
        """Return the C type of a parameter or return annotation; a missing one is int."""
        py_type = self._get_type_annotation(annotation) if annotation else "int"
        c_type = self.type_mapping.get(py_type) or self.type_engine._map_python_to_c_type(py_type)
        # The runtime's string-keyed map is held by pointer.
        return "multigen_str_int_map_t*" if c_type == "map_str_int" else c_type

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
        self.variable_context = {}
        self._temp_var_counters = {}
        self.inferred_types = EnhancedTypeInferenceEngine().analyze_module(ast.Module(body=[node], type_ignores=[]))
        self._hoist = _names_needing_hoist(node)
        self._hoisted_decls = []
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
        if c_type not in _VOLATILE_SCALARS:
            raise UnsupportedFeatureError(
                f"'{name}' is first assigned inside a block and used outside it; only int, float, bool and str "
                f"locals are supported there, not {c_type}"
            )
        self.variable_context[name] = c_type
        self._hoisted_decls.append(f"{c_type} {name} = {'NULL' if c_type.endswith('*') else '0'};")
        return f"{name} = {value_expr};"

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
        """Convert Python statement to C code."""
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
        elif isinstance(stmt, ast.While):
            return self._convert_while(stmt)
        elif isinstance(stmt, ast.For):
            return self._convert_for(stmt)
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
            return self._convert_try(stmt)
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
        writeback = " ".join(self._writeback)
        # A leaked frame would send a later throw to this function's dead stack; an open file loses its buffer.
        pops = " ".join(reversed(self._unwind))
        # Special case: main() should always return 0 for Unix compatibility
        if self.current_function == "main":
            # If returning a value from main, just return 0 instead
            return f"{{ {pops} return 0; }}" if pops else "return 0;"

        leaving = " ".join(part for part in (pops, writeback) if part)
        if stmt.value is None:
            return f"{{ {leaving} return; }}" if leaving else "return;"

        value_expr = self._convert_expression(stmt.value)
        if leaving:
            # Evaluate the result first: it may raise, and it may read the parameters.
            ret_type = self.function_return_types.get(self.current_function or "", "int")
            return f"{{ {ret_type} __mgen_ret = {value_expr}; {leaving} return __mgen_ret; }}"
        return f"return {value_expr};"

    def _is_ref_param(self, func: str, param: str, c_type: str) -> bool:
        """Report whether a container parameter is mutated in place and so passed by pointer."""
        is_container = c_type.startswith(("vec_", "map_", "set_")) and not c_type.endswith("*")
        return is_container and param in self.mutated_params.get(func, set())

    def _convert_assignment(self, stmt: ast.Assign) -> str:
        """Convert assignment statement."""
        if len(stmt.targets) != 1:
            raise UnsupportedFeatureError("Multiple assignment targets not supported")

        target = stmt.targets[0]

        # Handle attribute assignment (e.g., self.attr = value or obj.attr = value)
        if isinstance(target, ast.Attribute):
            obj = self._convert_expression(target.value)
            attr_name = target.attr
            value_expr = self._convert_expression(stmt.value)

            return f"{self._member(target.value, obj, attr_name)} = {value_expr};"

        # Handle subscript assignment (e.g., dict[key] = value, list[i] = value, matrix[i][j] = value)
        elif isinstance(target, ast.Subscript):
            index = self._convert_expression(target.slice)
            value_expr = self._convert_expression(stmt.value)

            # Check if this is a nested subscript (e.g., result[i][j] = value)
            if isinstance(target.value, ast.Subscript):
                # Nested subscript assignment
                inner_index = self._convert_expression(target.value.slice)
                if isinstance(target.value.value, ast.Name):
                    var_name = target.value.value.id
                    c_type = None

                    # Check variable type (prioritize variable_context over inferred_types)
                    if var_name in self.variable_context:
                        c_type = self.variable_context[var_name]
                    elif var_name in self.inferred_types:
                        c_type = self.inferred_types[var_name].c_type

                    if c_type == "vec_vec_int":
                        # 2D array assignment: get pointer to inner vec, then assign to its data
                        return f"vec_vec_int_at(&{var_name}, {inner_index})->data[{index}] = {value_expr};"
                    else:
                        # Variable not properly typed as nested container
                        raise UnsupportedFeatureError(
                            f"2D subscript assignment requires variable '{var_name}' to be vec_vec_int, got: {c_type}"
                        )
                else:
                    raise UnsupportedFeatureError("Nested subscript assignment only supported for simple variables")

            # Single subscript assignment
            obj = self._convert_expression(target.value)

            # Determine container type
            if isinstance(target.value, ast.Name):
                var_name = target.value.id
                c_type = None

                # Check variable_context first (more reliable for explicit declarations)
                if var_name in self.variable_context:
                    c_type = self.variable_context[var_name]
                # Fallback to inferred types
                elif var_name in self.inferred_types:
                    c_type = self.inferred_types[var_name].c_type

                if c_type:
                    if c_type == "map_str_int":
                        # Vanilla C string map: multigen_str_int_map_insert(dict, key, value)
                        return f"multigen_str_int_map_insert({obj}, {index}, {value_expr});"
                    elif c_type.startswith("map_"):
                        # STC dictionary assignment: map_int_int_insert(&dict, key, value)
                        return f"{c_type}_insert(&{obj}, {index}, {value_expr});"
                    elif c_type.startswith("vec_"):
                        # List assignment: vec[i] = value (direct indexing)
                        return f"{obj}.data[{index}] = {value_expr};"

            raise UnsupportedFeatureError("Subscript assignment not supported for this container type")

        # Handle simple variable assignment
        elif isinstance(target, ast.Name):
            var_name = target.id
            value_expr = self._convert_expression(stmt.value)

            # Check if variable already declared (prevent shadowing)
            if var_name in self.variable_context:
                # Variable already declared - just reassign
                return f"{var_name} = {value_expr};"
            else:
                # New variable - infer type. A constructor call or a typed field names its type outright.
                value_type = self._infer_expression_type(stmt.value)
                if value_type in self.defined_structs or (
                    isinstance(stmt.value, ast.Attribute) and self._attribute_type(stmt.value)
                ):
                    inferred_type = value_type
                elif var_name in self.inferred_types:
                    inferred = self.inferred_types[var_name]
                    if inferred.confidence >= TypeConfidence.MEDIUM.value:
                        inferred_type = inferred.c_type
                    else:
                        # Fallback to basic inference
                        inferred_type = self._infer_expression_type(stmt.value)
                else:
                    inferred_type = self._infer_expression_type(stmt.value)

                if isinstance(stmt.value, ast.Dict) and not stmt.value.keys:
                    inferred_type = self._infer_dict_type_from_usage(var_name) or inferred_type
                if var_name in self._hoist:
                    return self._declare_hoisted(var_name, inferred_type, value_expr)
                _refuse_unsupported_map(inferred_type)
                self.variable_context[var_name] = inferred_type
                if inferred_type == "map_str_int":
                    # String-keyed maps are the runtime's hand-written map, held by pointer.
                    return f"multigen_str_int_map_t* {var_name} = multigen_str_int_map_new();"
                return f"{inferred_type} {var_name} = {value_expr};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute assignment supported")

    def _convert_annotated_assignment(self, stmt: ast.AnnAssign) -> str:
        """Convert annotated assignment (e.g., x: int = 5 or self.x: int = 5)."""
        # Handle attribute annotation (e.g., self.attr: type = value)
        if isinstance(stmt.target, ast.Attribute):
            obj = self._convert_expression(stmt.target.value)
            attr_name = stmt.target.attr
            type_annotation = self._get_type_annotation(stmt.annotation)
            c_type = self.type_mapping.get(type_annotation, type_annotation)

            if stmt.value:
                value_expr = self._convert_expression(stmt.value)
                return f"{self._member(stmt.target.value, obj, attr_name)} = {value_expr};"
            else:
                # Just a type annotation without assignment
                return f"/* {attr_name}: {c_type} */"

        # Handle simple variable annotation
        elif isinstance(stmt.target, ast.Name):
            var_name = stmt.target.id
            type_annotation = self._get_type_annotation(stmt.annotation)

            # Check if the value expression has a more specific type than the annotation
            # (e.g., words: list = text.split() should be multigen_string_array_t*, not vec_int)
            c_type = None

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
                inferred_dict_type = self._infer_dict_type_from_usage(var_name)
                if inferred_dict_type:
                    c_type = inferred_dict_type

            # Try enhanced type inference for empty literals if usage-based didn't work
            if not c_type and is_empty_literal and var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                # Use inferred type if confidence is at least MEDIUM
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    c_type = inferred.c_type

            # Otherwise, check value expression type
            if not c_type and stmt.value:
                value_type = self._infer_expression_type(stmt.value)
                # If the value type is more specific than a generic container, use it
                if value_type in ["multigen_string_array_t*", "char*"] and type_annotation == "list":
                    c_type = value_type
                elif value_type.startswith(("map_", "vec_", "set_", "multigen_")) and value_type != "vec_int":
                    # Use specific STC type or multigen custom type if not the generic default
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
            if var_name in self.nested_containers and type_annotation == "list":
                c_type = "vec_vec_int"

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
                if declared is None:
                    return self._declare_hoisted(var_name, c_type, value_expr)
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
                # Special handling for list/dict/set literals with STC containers
                if isinstance(stmt.value, ast.List) and c_type.startswith("vec_"):
                    # Initialize list from literal: arr: list = [1, 2, 3]
                    # Generate: vec_int arr = {0}; vec_int_push(&arr, 1); vec_int_push(&arr, 2); ...
                    statements = [f"{c_type} {var_name} = {{0}};"]
                    for element in stmt.value.elts:
                        element_code = self._convert_expression(element)
                        # For vec_cstr, wrap string literals with cstr_lit()
                        if (
                            c_type == "vec_cstr"
                            and isinstance(element, ast.Constant)
                            and isinstance(element.value, str)
                        ):
                            element_code = f"cstr_lit({element_code})"
                        statements.append(f"{c_type}_push(&{var_name}, {element_code});")
                    return "\n".join(statements)

                elif isinstance(stmt.value, ast.Dict) and c_type.startswith("map_"):
                    # Initialize dict from literal: d: dict = {"key": 1, "key2": 2}
                    if c_type == "map_str_int":
                        # Vanilla C string map
                        statements = [f"multigen_str_int_map_t* {var_name} = multigen_str_int_map_new();"]
                        for key, value in zip(stmt.value.keys, stmt.value.values):
                            if key is not None:
                                key_code = self._convert_expression(key)
                                value_code = self._convert_expression(value)
                                statements.append(f"multigen_str_int_map_insert({var_name}, {key_code}, {value_code});")
                        return "\n".join(statements)
                    else:
                        # STC dictionary
                        statements = [f"{c_type} {var_name} = {{0}};"]
                        for key, value in zip(stmt.value.keys, stmt.value.values):
                            if key is not None:
                                key_code = self._convert_expression(key)
                                value_code = self._convert_expression(value)
                                statements.append(f"{c_type}_insert(&{var_name}, {key_code}, {value_code});")
                        return "\n".join(statements)

                elif isinstance(stmt.value, ast.Set) and c_type.startswith("set_"):
                    # Initialize set from literal: s: set = {1, 2, 3}
                    statements = [f"{c_type} {var_name} = {{0}};"]
                    for element in stmt.value.elts:
                        element_code = self._convert_expression(element)
                        statements.append(f"{self._set_add(c_type, var_name, element_code)};")
                    return "\n".join(statements)

                else:
                    # Regular assignment
                    value_expr = self._convert_expression(stmt.value)
                    # Handle empty set() constructor placeholder
                    if value_expr == "/* EMPTY_SET_LITERAL */":
                        value_expr = "{0}"
                    # Special case for map_str_int: use pointer type
                    if c_type == "map_str_int":
                        # Empty dict initialization
                        if value_expr == "{0}" or "Dict" in value_expr:
                            return f"multigen_str_int_map_t* {var_name} = multigen_str_int_map_new();"
                        else:
                            return f"multigen_str_int_map_t* {var_name} = {value_expr};"
                    return f"{c_type} {var_name} = {value_expr};"
            else:
                # Declaration without initialization
                if c_type == "map_str_int":
                    return f"multigen_str_int_map_t* {var_name} = NULL;"
                return f"{c_type} {var_name};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute annotation supported")

    def _convert_augmented_assignment(self, stmt: ast.AugAssign) -> str:
        """Convert augmented assignment (+=, -=, etc.) to C syntax."""
        # Handle C-specific operators
        op_str: str
        if (
            isinstance(stmt.op, (ast.FloorDiv, ast.Mod))
            and isinstance(stmt.target, ast.Name)
            and self._is_int_operation(stmt.target, stmt.value)
        ):
            if stmt.target.id not in self.variable_context:
                raise TypeMappingError(f"Variable '{stmt.target.id}' must be declared before augmented assignment")
            call = self._int_floor_op_call(stmt.op, stmt.target.id, self._convert_expression(stmt.value))
            return f"{stmt.target.id} = {call};"
        elif (
            isinstance(stmt.op, (ast.FloorDiv, ast.Mod))
            and isinstance(stmt.target, ast.Name)
            and self._is_float_operation(stmt.target, stmt.value)
        ):
            if stmt.target.id not in self.variable_context:
                raise TypeMappingError(f"Variable '{stmt.target.id}' must be declared before augmented assignment")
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

        # Check if target is a simple variable
        if isinstance(stmt.target, ast.Name):
            var_name = stmt.target.id
            if var_name not in self.variable_context:
                raise TypeMappingError(f"Variable '{var_name}' must be declared before augmented assignment")

            value_expr = self._convert_expression(stmt.value)
            return f"{var_name} {op_str} {value_expr};"

        # Check if target is an attribute (e.g., self.attr += value or obj.attr += value)
        elif isinstance(stmt.target, ast.Attribute):
            obj = self._convert_expression(stmt.target.value)
            attr_name = stmt.target.attr
            value_expr = self._convert_expression(stmt.value)

            return f"{self._member(stmt.target.value, obj, attr_name)} {op_str} {value_expr};"

        else:
            raise UnsupportedFeatureError("Only simple variable and attribute augmented assignments supported")

    def _convert_expression(self, expr: ast.expr) -> str:
        """Convert Python expression to C expression."""
        if isinstance(expr, ast.Constant):
            return self._convert_constant(expr)
        elif isinstance(expr, ast.Name):
            return expr.id
        elif isinstance(expr, ast.BinOp):
            return self._convert_binary_op(expr)
        elif isinstance(expr, ast.UnaryOp):
            return self._convert_unary_op(expr)
        elif isinstance(expr, ast.Compare):
            return self._convert_compare(expr)
        elif isinstance(expr, ast.BoolOp):
            return self._convert_boolop(expr)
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

    def _convert_constant(self, expr: ast.Constant) -> str:
        """Convert constant values."""
        if isinstance(expr.value, str):
            return f'"{escape_string_for_c_family(expr.value)}"'
        elif isinstance(expr.value, bool):
            return "true" if expr.value else "false"
        else:
            return str(expr.value)

    def _convert_binary_op(self, expr: ast.BinOp) -> str:
        """Convert binary operations."""
        left = self._convert_expression(expr.left)
        right = self._convert_expression(expr.right)

        # Handle C-specific operators
        if isinstance(expr.op, ast.Pow):
            if self._is_int_operation(expr.left, expr.right):
                # pow() goes through double, which loses precision above 2**53.
                return f"multigen_pow_int({left}, {right})"
            # Pow requires math.h
            self.includes_needed.add("#include <math.h>")
            return f"pow({left}, {right})"
        elif isinstance(expr.op, (ast.FloorDiv, ast.Mod)) and self._is_int_operation(expr.left, expr.right):
            # C truncates toward zero; Python floors.
            return self._int_floor_op_call(expr.op, left, right)
        elif isinstance(expr.op, (ast.FloorDiv, ast.Mod)) and self._is_float_operation(expr.left, expr.right):
            return self._float_floor_op_call(expr.op, left, right)
        elif isinstance(expr.op, ast.FloorDiv):
            return f"({left} / {right})"
        elif isinstance(expr.op, ast.Div):
            # Python / is true division even on two ints.
            return f"((double){left} / {right})"
        elif isinstance(expr.op, ast.Add) and (self._is_string_type(expr.left) or self._is_string_type(expr.right)):
            # String concatenation using multigen_str_concat
            self.includes_needed.add('#include "multigen_string_ops.h"')
            return f"multigen_str_concat({left}, {right})"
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
        """Report whether an expression is an int.

        _infer_expression_type defaults unknown expressions to int. A double
        passed to the int helpers would be truncated, so recurse instead.
        """
        if isinstance(expr, ast.BinOp):
            return not isinstance(expr.op, ast.Div) and self._is_int_operation(expr.left, expr.right)
        if isinstance(expr, ast.UnaryOp):
            return self._is_int_expr(expr.operand)
        if isinstance(expr, ast.Subscript) and isinstance(expr.value, ast.Name):
            return self.variable_context.get(expr.value.id) == "vec_int"
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) in ("int", "bool")
        if isinstance(expr, (ast.Constant, ast.Name, ast.Call)):
            return self._infer_expression_type(expr) in ("int", "bool")
        return False

    def _is_float_operation(self, left: ast.expr, right: ast.expr) -> bool:
        """Report whether a numeric operation is done in double: one double operand suffices."""
        return self._is_float_expr(left) or self._is_float_expr(right)

    def _is_float_expr(self, expr: ast.expr) -> bool:
        """Report whether an expression is a double."""
        if isinstance(expr, ast.BinOp):
            return isinstance(expr.op, ast.Div) or self._is_float_operation(expr.left, expr.right)
        if isinstance(expr, ast.UnaryOp):
            return self._is_float_expr(expr.operand)
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) in ("double", "float")
        if isinstance(expr, (ast.Constant, ast.Name, ast.Call, ast.Subscript)):
            return self._infer_expression_type(expr) in ("double", "float")
        return False

    def _is_bool_expr(self, expr: ast.expr) -> bool:
        """Report whether an expression is a bool."""
        if isinstance(expr, ast.Compare) or (isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.Not)):
            return True
        if isinstance(expr, ast.BoolOp):
            return all(self._is_bool_expr(v) for v in expr.values)
        if isinstance(expr, ast.Attribute):
            return self._attribute_type(expr) == "bool"
        if isinstance(expr, (ast.Constant, ast.Name, ast.Call)):
            return self._infer_expression_type(expr) == "bool"
        return False

    def _local_type(self, name: str) -> str | None:
        """Return a local's declared C type, else the type engine's."""
        if name in self.variable_context:
            return self.variable_context[name]
        return self.inferred_types[name].c_type if name in self.inferred_types else None

    def _member(self, value: ast.expr, obj: str, attr: str) -> str:
        """Access a field with -> when the local holds a pointer to a struct (such as self), else with ."""
        pointer = (
            isinstance(value, ast.Name)
            and self._struct_of(value) is not None
            and self.variable_context[value.id].endswith("*")
        )
        return f"{obj}->{attr}" if pointer else f"{obj}.{attr}"

    def _struct_of(self, expr: ast.expr) -> str | None:
        """Return the class of a local holding a struct or a pointer to one (such as self), else None."""
        if not isinstance(expr, ast.Name):
            return None
        c_type = self.variable_context.get(expr.id, "").rstrip("*")
        return c_type if c_type in self.defined_structs else None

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
        operand = self._convert_expression(expr.operand)

        # Use standard operator mapping from converter_utils
        op = get_standard_unary_operator(expr.op)
        if op is None:
            raise UnsupportedFeatureError(f"Unsupported unary operator: {type(expr.op)}")
        return f"({op}{operand})"

    def _convert_compare(self, expr: ast.Compare) -> str:
        """Convert comparison operations."""
        if len(expr.ops) != 1 or len(expr.comparators) != 1:
            raise UnsupportedFeatureError("Only simple comparisons supported")

        # Handle 'in' and 'not in' operators for membership testing
        if isinstance(expr.ops[0], (ast.In, ast.NotIn)):
            left = self._convert_expression(expr.left)
            right_expr = expr.comparators[0]
            right = self._convert_expression(right_expr)
            is_not_in = isinstance(expr.ops[0], ast.NotIn)

            # Determine container type from variable context
            if isinstance(right_expr, ast.Name):
                var_name = right_expr.id
                c_type = None

                # Check variable_context first (more reliable for explicit declarations)
                if var_name in self.variable_context:
                    c_type = self.variable_context[var_name]
                # Fallback to inferred types
                elif var_name in self.inferred_types:
                    inferred = self.inferred_types[var_name]
                    c_type = inferred.c_type

                if c_type:
                    result = None
                    if c_type in ["str", "char*", "const char*"] or "char*" in c_type:
                        # String membership: use strstr()
                        # Need to add string.h if not already present
                        self.includes_needed.add("#include <string.h>")
                        result = f"(strstr({right}, {left}) != NULL)"
                    elif c_type == "map_str_int":
                        # Vanilla C string map
                        result = f"multigen_str_int_map_contains({right}, {left})"
                    elif c_type.startswith("map_"):
                        # STC dictionary membership: check if key exists
                        result = f"{c_type}_contains(&{right}, {left})"
                    elif c_type.startswith("set_"):
                        # Set membership
                        result = f"{c_type}_contains(&{right}, {left})"
                    elif c_type.startswith("vec_"):
                        # List membership: use linear search helper
                        # Note: STC doesn't have built-in contains for vec, need helper
                        result = f"vec_contains_{c_type}(&{right}, {left})"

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

            if isinstance(expr.ops[0], ast.Eq):
                return f"(strcmp({left}, {right}) == 0)"
            elif isinstance(expr.ops[0], ast.NotEq):
                return f"(strcmp({left}, {right}) != 0)"
            elif isinstance(expr.ops[0], ast.Lt):
                return f"(strcmp({left}, {right}) < 0)"
            elif isinstance(expr.ops[0], ast.LtE):
                return f"(strcmp({left}, {right}) <= 0)"
            elif isinstance(expr.ops[0], ast.Gt):
                return f"(strcmp({left}, {right}) > 0)"
            elif isinstance(expr.ops[0], ast.GtE):
                return f"(strcmp({left}, {right}) >= 0)"
            else:
                raise UnsupportedFeatureError(f"Unsupported string comparison: {type(expr.ops[0])}")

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

        # Convert operands and wrap each in parentheses
        operands = [f"({self._convert_expression(val)})" for val in expr.values]

        # Join with operator and wrap the whole expression
        return f"({(' ' + op + ' ').join(operands)})"

    def _convert_call(self, expr: ast.Call) -> str:
        """Convert function calls."""
        if isinstance(expr.func, ast.Name):
            func_name = expr.func.id
            args = [self._convert_expression(arg) for arg in expr.args]

            # Check if this is a class instantiation
            if func_name in self.defined_structs:
                struct_info = self.defined_structs[func_name]
                # Check if it's a dataclass
                if struct_info.get("is_dataclass"):
                    # Dataclass instantiation: ClassName() -> make_ClassName()
                    args_str = ", ".join(args)
                    return f"make_{func_name}({args_str})"
                elif struct_info.get("is_namedtuple"):
                    # NamedTuple instantiation: ClassName() -> (ClassName){...}
                    # Use C99 compound literal syntax
                    args_str = ", ".join(args)
                    return f"({func_name}){{{args_str}}}"
                else:
                    # Regular class instantiation: ClassName() -> ClassName_new()
                    args_str = ", ".join(args)
                    return f"{func_name}_new({args_str})"

            # Handle set() constructor - return placeholder that will be replaced during assignment
            elif func_name == "set" and len(args) == 0:
                # Empty set literal - return a marker that assignment handling will replace
                return "/* EMPTY_SET_LITERAL */"

            # Handle type cast built-ins (but not bool - it uses runtime)
            elif func_name in ["float", "int", "str"]:
                return self._convert_type_cast(func_name, expr.args)

            # Handle built-in functions with runtime support
            elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                return f"multigen_abs_float({args[0]})"

            elif func_name in ("min", "max", "sum"):
                return self._convert_reduction(func_name, expr, args)

            elif func_name in ("ord", "round", "sorted") and func_name not in self.function_return_types:
                return self._convert_ord_round_sorted(func_name, expr, args)

            elif func_name in ["len", "bool", "abs", "any", "all", "print"] and self.use_runtime:
                # Pass original AST args to print for type detection
                if func_name == "print":
                    return self._convert_print_call(expr.args, args)
                return self._convert_builtin_with_runtime(func_name, args)
            else:
                # Emitting an unhandled builtin as a C call linked a different function, or none.
                if func_name in _UNHANDLED_BUILTINS and func_name not in self.function_return_types:
                    raise UnsupportedFeatureError(f"Built-in {func_name}() is not supported")
                if func_name in self._ref_param_names:
                    for index, name in enumerate(self._ref_param_names[func_name]):
                        if name is None or index >= len(expr.args):
                            continue
                        if not isinstance(expr.args[index], ast.Name):
                            raise UnsupportedFeatureError(
                                f"'{func_name}' mutates argument {index + 1}; pass a variable, not an expression"
                            )
                        args[index] = f"&{args[index]}"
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
        if expr.keywords or len(expr.args) != 1:
            raise UnsupportedFeatureError(f"{func_name}() takes one positional argument here")
        arg = expr.args[0]
        if func_name == "ord":
            if not self._is_string_type(arg):
                raise UnsupportedFeatureError("ord() requires a str argument")
            return f"multigen_ord_str({args[0]})"
        if func_name == "round":
            # libc round() rounds half away from zero; Python rounds half to even.
            return f"multigen_round({args[0]})" if self._is_float_expr(arg) else f"({args[0]})"
        vec_type = self._local_type(arg.id) if isinstance(arg, ast.Name) else None
        if vec_type not in ("vec_int", "vec_double"):
            raise UnsupportedFeatureError("sorted() is only supported on a list[int] or list[float] variable")
        result = self._generate_temp_var_name("sorted")
        return (
            f"({{ {vec_type} {result} = {vec_type}_clone({args[0]}); "
            f"if ({vec_type}_size(&{result}) > 1) qsort({result}.data, (size_t){vec_type}_size(&{result}), "
            f"sizeof *{result}.data, multigen_qsort_cmp_{_ELEMENT_OF_CONTAINER[vec_type]}); {result}; }})"
        )

    def _convert_builtin_with_runtime(self, func_name: str, args: list[str]) -> str:
        """Convert built-in functions using MultiGen runtime."""
        if func_name == "len":
            # For STC containers, call size function directly
            # Determine container type from variable context
            container_name = args[0]
            container_type = None

            # Check variable_context for the container type
            if container_name in self.variable_context:
                container_type = self.variable_context[container_name]
            elif container_name in self.inferred_types:
                container_type = self.inferred_types[container_name].c_type

            # Use the appropriate size function based on container type
            # Check for multigen custom types first (before generic STC types)
            # Helper: determine address-of prefix based on whether container_name
            # is already a pointer expression (e.g., from subscript access)
            addr = "" if "(" in container_name else "&"

            if container_type == "multigen_str_int_map_t*":
                return f"multigen_str_int_map_size({container_name})"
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
                # String type - use strlen()
                self.includes_needed.add("#include <string.h>")
                return f"strlen({container_name})"
            else:
                # Default to vec_int for backward compatibility
                return f"vec_int_size({addr}{container_name})"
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
            arg = args[0]
            vec_type = self.variable_context.get(arg.id) if isinstance(arg, ast.Name) else None
            return self._REDUCTION_ELEMENTS.get(vec_type or "")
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
                f"{ast.unparse(expr)} is not supported: {func_name}() takes a list[int] or list[float] variable"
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
        container_node = expr.args[0]
        assert isinstance(container_node, ast.Name)
        vec_type = self.variable_context[container_node.id]
        container, index = args[0], self._generate_temp_var_name("idx")
        size = f"{vec_type}_size(&{container})"
        item = f"*{vec_type}_at(&{container}, {index})"
        if func_name == "sum":
            return (
                f"({{ {c_type} {result} = 0; for (size_t {index} = 0; {index} < {size}; {index}++) "
                f"{result} += {item}; {result}; }})"
            )
        return (
            f'({{ if ({size} == 0) MGEN_RAISE(MGEN_ERROR_VALUE, "{func_name}() iterable argument is empty"); '
            f"{c_type} {result} = *{vec_type}_at(&{container}, 0); "
            f"for (size_t {index} = 1; {index} < {size}; {index}++) "
            f"if ({item} {compare} {result}) {result} = {item}; {result}; }})"
        )

    def _convert_print_call(self, ast_args: list[ast.expr], converted_args: list[str]) -> str:
        """Convert print() to printf(): one format per argument, separated by spaces as Python does."""
        specs = [self._print_format(arg, c_arg) for arg, c_arg in zip(ast_args, converted_args)]
        formats = " ".join(fmt for fmt, _ in specs)
        values = "".join(f", {value}" for _, value in specs)
        return f'printf("{formats}\\n"{values})'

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
        # The cast covers size_t from len() and int-returning runtime helpers.
        return "%lld", f"(long long)({c_arg})"

    def _convert_method_call(self, expr: ast.Call) -> str:
        """Convert method calls: obj.method(args) -> ClassName_method(&obj, args)."""
        if not isinstance(expr.func, ast.Attribute):
            raise UnsupportedFeatureError("Expected attribute access for method call")

        obj_expr = expr.func.value
        method_name = expr.func.attr

        # Check if this is a module function call (e.g., math.sqrt)
        if isinstance(obj_expr, ast.Name):
            module_name = obj_expr.id
            # Handle standard library module functions
            if module_name == "math":
                # math module functions are just regular C functions from math.h
                args = [self._convert_expression(arg) for arg in expr.args]
                args_str = ", ".join(args)
                return f"{method_name}({args_str})"

        if isinstance(obj_expr, ast.Name) and obj_expr.id in self._open_files:
            return self._convert_file_method(obj_expr.id, method_name, expr)

        # Convert the object and arguments
        obj = self._convert_expression(obj_expr)
        args = [self._convert_expression(arg) for arg in expr.args]

        # Check if this is a string method call
        if self._is_string_type(obj_expr):
            return self._convert_string_method(obj, method_name, args)

        # Check if this is a list method call
        if self._is_list_type(obj_expr):
            return self._convert_list_method(obj, method_name, args, obj_expr, expr.args)

        # Check if this is a set method call
        if self._is_set_type(obj_expr):
            return self._convert_set_method(obj, method_name, args, obj_expr, expr.args)

        # Try to determine the class type from the object
        # For now, we'll use a simple heuristic - look for known class names
        class_name = self._struct_of(obj_expr)
        if class_name:
            # Methods take the struct by pointer; `self` already is one.
            is_pointer = self.variable_context.get(getattr(obj_expr, "id", ""), "").endswith("*")
            args_str = ", ".join([obj if is_pointer else f"&{obj}"] + args)
            return f"{class_name}_{method_name}({args_str})"
        else:
            if isinstance(obj_expr, ast.Name) and obj_expr.id in self._closed_files:
                raise UnsupportedFeatureError(
                    f"'{obj_expr.id}.{method_name}()' is called after its with block closed it"
                )
            # Fallback - assume it's a simple method call
            args_str = ", ".join(args)
            return f"{obj}_{method_name}({args_str})"

    def _is_string_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a string type."""
        # Check if it's a string literal
        if isinstance(expr, ast.Constant) and isinstance(expr.value, str):
            return True

        if isinstance(expr, ast.JoinedStr):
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
            and self._local_type(expr.value.id) == "vec_cstr"
        ):
            return True
        if isinstance(expr, ast.Subscript) and self._is_string_type(expr.value):
            return True
        if isinstance(expr, ast.BinOp) and isinstance(expr.op, ast.Add):
            return self._is_string_type(expr.left) or self._is_string_type(expr.right)
        if isinstance(expr, ast.Call) and isinstance(expr.func, ast.Name) and expr.func.id == "str":
            return True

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
            string_returning_methods = {"upper", "lower", "strip", "replace", "lstrip", "rstrip"}
            if method_name in string_returning_methods:
                # Check if the object being called on is a string
                return self._is_string_type(expr.func.value)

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
                        if obj_type in self.defined_structs:
                            attr_name = expr.attr
                            class_info = self.defined_structs[obj_type]
                            if attr_name in class_info.get("attributes", {}):
                                attr_type = class_info["attributes"][attr_name]
                                return attr_type in ["str", "char*"]

        return False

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

        # Check if it's a variable with list type
        if isinstance(expr, ast.Name):
            var_name = expr.id

            # NEW: Check inferred types first (Phase 1.5)
            if var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    return inferred.python_type == "list" or inferred.c_type.startswith("vec_")

            if var_name in self.variable_context:
                var_type = self.variable_context[var_name]
                return var_type.startswith("vec_") or var_type == "list"

        return False

    def _convert_list_method(
        self, obj: str, method_name: str, args: list[str], obj_expr: ast.expr, ast_args: list[ast.expr] | None = None
    ) -> str:
        """Convert list method calls to STC vector operations."""
        # Get the variable name to determine the vec type
        vec_type = "vec_int"  # Default
        if isinstance(obj_expr, ast.Name):
            var_name = obj_expr.id

            # Check variable_context first (most reliable for local vars)
            if var_name in self.variable_context:
                vec_type = self.variable_context[var_name]
            # Then check inferred types (Phase 1.5)
            elif var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    vec_type = inferred.c_type

        if method_name == "append":
            if len(args) != 1:
                raise UnsupportedFeatureError("list.append() requires exactly one argument")

            # For vec_cstr, wrap string literals with cstr_lit()
            arg_str = args[0]
            if vec_type == "vec_cstr" and ast_args and len(ast_args) == 1:
                arg_node = ast_args[0]
                if isinstance(arg_node, ast.Constant) and isinstance(arg_node.value, str):
                    # String literal - wrap with cstr_lit()
                    arg_str = f"cstr_lit({args[0]})"

            # vec_int_push(&data, value)
            return f"{vec_type}_push(&{obj}, {arg_str})"

        elif method_name == "extend":
            if len(args) != 1:
                raise UnsupportedFeatureError("list.extend() requires exactly one argument")
            # Not implemented yet - would need vec_int_append_range or similar
            raise UnsupportedFeatureError("list.extend() is not yet supported in C backend")

        elif method_name == "pop":
            # vec_int_pop(&data) - returns and removes last element
            if len(args) > 1:
                raise UnsupportedFeatureError("list.pop() takes at most one argument")
            if len(args) != 0:
                raise UnsupportedFeatureError("list.pop(index) is not yet supported in C backend")
            # Popping any other vec drops the element, so the returned copy would dangle.
            if vec_type not in ("vec_int", "vec_double"):
                raise UnsupportedFeatureError(
                    f"list.pop() is only supported on list[int] and list[float], not {vec_type}"
                )
            value = self._generate_temp_var_name("pop")
            return (
                f'({{ if ({vec_type}_size(&{obj}) == 0) MGEN_RAISE(MGEN_ERROR_INDEX, "pop from empty list"); '
                f"__typeof__(*{vec_type}_back(&{obj})) {value} = *{vec_type}_back(&{obj}); "
                f"{vec_type}_pop(&{obj}); {value}; }})"
            )

        elif method_name == "clear":
            if args:
                raise UnsupportedFeatureError("list.clear() takes no arguments")
            return f"{vec_type}_clear(&{obj})"

        else:
            raise UnsupportedFeatureError(f"Unsupported list method: {method_name}")

    def _is_set_type(self, expr: ast.expr) -> bool:
        """Check if expression represents a set type."""
        # Check if it's a set literal
        if isinstance(expr, ast.Set):
            return True

        # Check if it's a variable with set type
        if isinstance(expr, ast.Name):
            var_name = expr.id

            # Check inferred types first
            if var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    return inferred.python_type == "set" or inferred.c_type.startswith("set_")

            # Check variable context
            if var_name in self.variable_context:
                var_type = self.variable_context[var_name]
                return var_type.startswith("set_") or var_type == "set"

        return False

    @staticmethod
    def _set_add(set_type: str, obj: str, value: str) -> str:
        """Add to a set; set_str copies the char* into a cstr it owns."""
        return f"{set_type}_{'emplace' if set_type == 'set_str' else 'insert'}(&{obj}, {value})"

    def _convert_set_method(
        self, obj: str, method_name: str, args: list[str], obj_expr: ast.expr, arg_nodes: list[ast.expr]
    ) -> str:
        """Convert set method calls to STC hset operations."""
        # Get the variable name to determine the set type
        set_type = "set_int"  # Default
        if isinstance(obj_expr, ast.Name):
            var_name = obj_expr.id

            # Check variable_context first (most reliable for local vars)
            if var_name in self.variable_context:
                set_type = self.variable_context[var_name]
            # Then check inferred types
            elif var_name in self.inferred_types:
                inferred = self.inferred_types[var_name]
                if inferred.confidence >= TypeConfidence.MEDIUM.value:
                    set_type = inferred.c_type

        if method_name == "add":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.add() requires exactly one argument")
            return self._set_add(set_type, obj, args[0])

        elif method_name == "remove":
            if len(args) != 1:
                raise UnsupportedFeatureError("set.remove() requires exactly one argument")
            # Python raises KeyError for a missing element; erase returns the count removed.
            missing = f'"{escape_string_for_c_family(ast.unparse(arg_nodes[0]))}"' if arg_nodes else '""'
            return f"(({set_type}_erase(&{obj}, {args[0]}) == 0) ? (MGEN_RAISE(MGEN_ERROR_KEY, {missing}), 0) : 0)"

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
            return ast.unparse(annotation)
        else:
            return "int"  # Default fallback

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
        types = {self._infer_expression_type(e) for e in exprs}
        return types.pop() if len(types) == 1 else None

    def _infer_expression_type(self, expr: ast.expr) -> str:
        """Infer C type from Python expression."""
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
        elif isinstance(expr, ast.Attribute) and (field_type := self._attribute_type(expr)):
            return field_type
        elif isinstance(expr, ast.Name):
            # Look up variable type from context
            var_name = expr.id
            if var_name in self.variable_context:
                c_type = self.variable_context[var_name]
                # If it's a container type, return the base type
                if c_type in ["char*", "int", "double", "bool", "float"]:
                    return c_type
            # Fallback to checking inferred types
            if var_name in self.inferred_types:
                return self.inferred_types[var_name].c_type
            # Default fallback
            return "int"
        elif isinstance(expr, (ast.Compare, ast.BoolOp, ast.UnaryOp)) and self._is_bool_expr(expr):
            return "bool"
        elif isinstance(expr, ast.Subscript) and self._is_string_type(expr.value):
            return "char*"
        elif (
            isinstance(expr, ast.Subscript)
            and isinstance(expr.value, ast.Name)
            and not isinstance(expr.slice, ast.Slice)
            and (element := _subscript_type(self._local_type(expr.value.id) or ""))
        ):
            return element
        elif isinstance(expr, (ast.BinOp, ast.UnaryOp)) and self._is_float_expr(expr):
            return "double"
        elif isinstance(expr, ast.DictComp):
            # Infer dict comprehension type from key and value expressions
            key_type = self._infer_expression_type(expr.key)
            value_type = self._infer_expression_type(expr.value)

            # Map Python types to C container types
            key_c_type = "int" if key_type == "int" else "str" if key_type == "char*" else "int"
            val_c_type = "int" if value_type == "int" else "str" if value_type == "char*" else "int"

            # For string-keyed maps, use multigen custom type (not STC)
            if key_c_type == "str" and val_c_type == "int":
                return "multigen_str_int_map_t*"
            else:
                # Use STC map types for other combinations
                return f"map_{key_c_type}_{val_c_type}"
        elif isinstance(expr, (ast.ListComp, ast.SetComp)):
            # Same element typing as the conversion, so the declared type matches the built one.
            with self._scoped_types(self._comprehension_target_type(expr.generators[0])):
                element_type = self._infer_expression_type(expr.elt)
            prefix = "vec" if isinstance(expr, ast.ListComp) else "set"
            return f"{prefix}_{self._sanitize_type_name(element_type)}"
        elif isinstance(expr, ast.Call):
            # Check for method calls that return specific types
            if isinstance(expr.func, ast.Attribute):
                method_name = expr.func.attr
                # String method calls
                if method_name == "split":
                    return "multigen_string_array_t*"
                # String methods that return strings
                elif method_name in {"upper", "lower", "strip", "replace", "lstrip", "rstrip"}:
                    return "char*"
                class_name = self._struct_of(expr.func.value)
                if class_name and f"{class_name}_{method_name}" in self.function_return_types:
                    return self.function_return_types[f"{class_name}_{method_name}"]
            # Check for function calls with known return types
            elif isinstance(expr.func, ast.Name):
                func_name = expr.func.id
                # Check for type casting functions
                if func_name == "str":
                    return "char*"
                elif func_name == "int":
                    return "int"
                elif func_name == "float":
                    return "double"
                elif func_name == "bool":
                    return "bool"
                elif func_name == "abs" and len(expr.args) == 1 and self._is_float_expr(expr.args[0]):
                    return "double"
                elif func_name in self.defined_structs:
                    return func_name
                elif func_name in ("min", "max", "sum"):
                    return self._reduction_type(func_name, expr) or "int"
                elif func_name == "sorted" and expr.args and isinstance(expr.args[0], ast.Name):
                    return self._local_type(expr.args[0].id) or "int"
                # Check if we know this function's return type
                elif func_name in self.function_return_types:
                    return self.function_return_types[func_name]
                # Check for constructor calls
                elif func_name in ["list", "set"]:
                    return "vec_int"  # Default
                elif func_name == "dict":
                    return "map_str_int"  # Default

        return "int"  # Default fallback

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
        condition = self._convert_expression(stmt.test)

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

    def _convert_while(self, stmt: ast.While) -> str:
        """Convert while loop."""
        if stmt.orelse:
            raise UnsupportedFeatureError("while/else is not supported")
        condition = self._convert_expression(stmt.test)
        body = []
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                body.extend(converted.split("\n"))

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
        return prelude, f"for (int {counter} = {start}; {condition}; {counter} += {step})"

    def _convert_for(self, stmt: ast.For) -> str:
        """Convert for loop (supports range() and container iteration)."""
        if isinstance(stmt.target, ast.Tuple):
            return self._convert_for_items(stmt)
        if not isinstance(stmt.target, ast.Name):
            raise UnsupportedFeatureError("Only simple loop variables supported")
        if stmt.orelse:
            raise UnsupportedFeatureError("for/else is not supported")

        var_name = stmt.target.id

        # Handle range-based iteration
        if isinstance(stmt.iter, ast.Call) and isinstance(stmt.iter.func, ast.Name) and stmt.iter.func.id == "range":
            self.variable_context[var_name] = "int"
            body = []
            for s in stmt.body:
                converted = self._convert_statement(s)
                if converted:
                    body.extend(converted.split("\n"))

            # Python ignores rebinding of the loop variable, so a body that rebinds it gets a separate counter.
            stored = {
                node.id
                for s in stmt.body
                for node in ast.walk(s)
                if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store)
            }
            counter = self._generate_temp_var_name("k") if var_name in stored else var_name
            prelude, header = self._range_loop(counter, stmt.iter, stored)
            loop = [f"{header} {{"]
            if counter != var_name:
                loop.append(f"    int {var_name} = {counter};")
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
            and isinstance(stmt.iter.func.value, ast.Name)
        ):
            dict_name = stmt.iter.func.value.id
            method = stmt.iter.func.attr

            # Determine dict type
            dict_type = None
            if dict_name in self.variable_context:
                dict_type = self.variable_context[dict_name]
            elif dict_name in self.inferred_types:
                dict_type = self.inferred_types[dict_name].c_type

            if not dict_type or not dict_type.startswith("map_"):
                dict_type = "map_int_int"  # Default

            # Generate STC iterator loop
            iter_var = self._generate_temp_var_name("iter")

            if method == "values":
                # for value in dict.values()
                self.variable_context[var_name] = "int"  # TODO: infer value type

                body = []
                for s in stmt.body:
                    converted = self._convert_statement(s)
                    if converted:
                        body.extend(converted.split("\n"))

                result = f"{dict_type}_iter {iter_var} = {dict_type}_begin(&{dict_name});\n"
                result += f"for (; {iter_var}.ref; {dict_type}_next(&{iter_var})) {{\n"
                result += f"    int {var_name} = {iter_var}.ref->second;\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"

            elif method == "keys":
                # for key in dict.keys()
                self.variable_context[var_name] = "int"  # TODO: infer key type

                body = []
                for s in stmt.body:
                    converted = self._convert_statement(s)
                    if converted:
                        body.extend(converted.split("\n"))

                result = f"{dict_type}_iter {iter_var} = {dict_type}_begin(&{dict_name});\n"
                result += f"for (; {iter_var}.ref; {dict_type}_next(&{iter_var})) {{\n"
                result += f"    int {var_name} = {iter_var}.ref->first;\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"

            else:  # items with a single loop variable
                raise UnsupportedFeatureError("dict.items() requires 2-tuple unpacking (for k, v in ...)")

            return result

        # Handle container iteration (for x in container)
        elif isinstance(stmt.iter, ast.Name):
            container_name = stmt.iter.id
            index_var = self._generate_temp_var_name("loop_idx")

            # Determine container type
            # Prioritize variable_context over inferred_types since it reflects actual assignments
            container_type = None
            if container_name in self.variable_context:
                container_type = self.variable_context[container_name]
            elif container_name in self.inferred_types:
                container_type = self.inferred_types[container_name].c_type

            # Set loop variable type BEFORE converting body (so it's available in body statements)
            if container_type and "multigen_string_array" in container_type:
                self.variable_context[var_name] = "char*"
            elif container_type and container_type.startswith(("vec_", "set_")):
                # vec_int -> int; a cstr element is read as char*.
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                self.variable_context[var_name] = element_type
            else:
                self.variable_context[var_name] = "int"  # Default

            body = []
            for s in stmt.body:
                converted = self._convert_statement(s)
                if converted:
                    body.extend(converted.split("\n"))

            # Generate iteration code based on container type
            if container_type and "multigen_string_array" in container_type:
                # String array iteration (var_name already set above)
                result = f"for (size_t {index_var} = 0; {index_var} < multigen_string_array_size({container_name}); {index_var}++) {{\n"
                result += f"    const char* {var_name} = multigen_string_array_get({container_name}, {index_var});\n"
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
                result += f"    {element_type} {var_name} = {_element_read(container_type, f'{iter_var}.ref')};\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            elif container_type and container_type.startswith("vec_"):
                # STC vector iteration (var_name already set above)
                element_type = _ELEMENT_OF_CONTAINER.get(container_type, container_type[4:])
                element = _element_read(container_type, f"{container_type}_at(&{container_name}, {index_var})")
                result = f"for (size_t {index_var} = 0; {index_var} < {container_type}_size(&{container_name}); {index_var}++) {{\n"
                result += f"    {element_type} {var_name} = {element};\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            else:
                # Default: vec_int iteration (var_name already set above)
                result = (
                    f"for (size_t {index_var} = 0; {index_var} < vec_int_size(&{container_name}); {index_var}++) {{\n"
                )
                result += f"    int {var_name} = *vec_int_at(&{container_name}, {index_var});\n"
                for line in body:
                    result += f"    {line}\n"
                result += "}"
            return result

        else:
            raise UnsupportedFeatureError("Only for loops with range() or container iteration supported")

    def _convert_for_items(self, stmt: ast.For) -> str:
        """Convert `for k, v in d.items()` over an STC map with scalar key and value types."""
        if stmt.orelse:
            raise UnsupportedFeatureError("for-else is not supported")
        key_var, value_var = self._items_target_names(stmt.target)
        dict_name, map_type, key_type, value_type = self._dict_items_types(stmt.iter, ("int", "double", "bool"))

        # C scopes k and v to the loop body; an outer binding would keep its old value after the loop.
        func = self.current_function_ast
        if func is not None:
            outside = {id(n) for n in ast.walk(stmt)}
            bound = {a.arg for a in func.args.args}
            for node in ast.walk(func):
                if id(node) not in outside and isinstance(node, (ast.Assign, ast.AnnAssign, ast.AugAssign)):
                    targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                    bound.update(n.id for t in targets for n in ast.walk(t) if isinstance(n, ast.Name))
            clash = sorted(bound & {key_var, value_var})
            if clash:
                raise UnsupportedFeatureError(f"dict.items() loop variable {clash[0]!r} is also bound outside the loop")

        self.variable_context[key_var] = key_type
        self.variable_context[value_var] = value_type

        body = []
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                body.extend(converted.split("\n"))

        it = self._generate_temp_var_name("iter")
        result = f"for ({map_type}_iter {it} = {map_type}_begin(&{dict_name}); {it}.ref; {map_type}_next(&{it})) {{\n"
        result += f"    {key_type} {key_var} = {it}.ref->first;\n"
        result += f"    {value_type} {value_var} = {it}.ref->second;\n"
        for line in body:
            result += f"    {line}\n"
        return result + "}"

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

    def _dict_items_types(self, iter_node: ast.expr, scalars: tuple[str, ...]) -> tuple[str, str, str, str]:
        """Return (dict_name, map_type, key_type, value_type) for `name.items()` over an STC map.

        Raises UnsupportedFeatureError unless the map type is known and its key and value types are in `scalars`.
        """
        if not (
            isinstance(iter_node, ast.Call)
            and isinstance(iter_node.func, ast.Attribute)
            and iter_node.func.attr == "items"
            and isinstance(iter_node.func.value, ast.Name)
            and not iter_node.args
            and not iter_node.keywords
        ):
            raise UnsupportedFeatureError("Only simple loop variables, or two names over name.items(), supported")
        dict_name = iter_node.func.value.id
        map_type = self.variable_context.get(dict_name, "")
        if not map_type and dict_name in self.inferred_types:
            map_type = self.inferred_types[dict_name].c_type
        parts = map_type[4:].split("_") if map_type.startswith("map_") else []
        if len(parts) != 2 or parts[0] not in scalars or parts[1] not in scalars:
            raise UnsupportedFeatureError(
                f"dict.items() unpacking not supported for {dict_name!r} of type {map_type or 'unknown'!r}"
            )
        return dict_name, map_type, parts[0], parts[1]

    def _items_comprehension_loop(self, generator: ast.comprehension) -> tuple[str, str, dict[str, str]]:
        """Return loop header, per-iteration unpacking and variable types for `k, v in d.items()`.

        Only int-to-int maps: comprehension result types are inferred as int.
        """
        key_var, value_var = self._items_target_names(generator.target)
        dict_name, map_type, key_type, value_type = self._dict_items_types(generator.iter, ("int",))
        it = self._generate_temp_var_name("iter")
        header = f"for ({map_type}_iter {it} = {map_type}_begin(&{dict_name}); {it}.ref; {map_type}_next(&{it}))"
        unpack = (
            f"{key_type} {key_var} = {it}.ref->first;\n        {value_type} {value_var} = {it}.ref->second;\n        "
        )
        return header, unpack, {key_var: key_type, value_var: value_type}

    @contextmanager
    def _scoped_types(self, types: dict[str, str]) -> Iterator[None]:
        """Set variable types for a comprehension's duration, then restore the previous entries."""
        saved = {name: self.variable_context.get(name) for name in types}
        self.variable_context.update(types)
        try:
            yield
        finally:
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
        test_expr = self._convert_expression(stmt.test)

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

        # Start the try block
        lines.append("MGEN_TRY {")

        # Convert try body. A return in here leaves this frame; a handler runs without it.
        self._unwind.append("mgen_try_pop();")
        for s in stmt.body:
            body_line = self._convert_statement(s)
            if body_line:
                lines.append(f"    {body_line}")
        self._unwind.pop()

        # else clause: runs if no exception (appended to try body)
        if stmt.orelse:
            lines.append("    // else (no exception)")
            for s in stmt.orelse:
                body_line = self._convert_statement(s)
                if body_line:
                    lines.append(f"    {body_line}")

        # Convert exception handlers
        for handler in stmt.handlers:
            is_exception = isinstance(handler.type, ast.Name) and handler.type.id == "Exception"
            if handler.type is None or is_exception:
                # Every exception this runtime raises derives from Exception.
                lines.append("} MGEN_CATCH_ALL {")
            else:
                # Specific exception type
                exc_type = handler.type.id if isinstance(handler.type, ast.Name) else "Exception"
                c_exc_type = self.exception_map.get(exc_type, "MGEN_ERROR_GENERIC")
                lines.append(f"}} MGEN_CATCH({c_exc_type}) {{")

            # If handler has a variable name, get the exception message
            if handler.name:
                lines.append(f"    const char* {handler.name} = mgen_current_exception_message();")
                lines.append(f"    (void){handler.name}; // Suppress unused warning")

            for s in handler.body:
                body_line = self._convert_statement(s)
                if body_line:
                    lines.append(f"    {body_line}")

        lines.append("} MGEN_END_TRY;")

        # Convert finally clause if present
        if stmt.finalbody:
            lines.append("// finally")
            for s in stmt.finalbody:
                body_line = self._convert_statement(s)
                if body_line:
                    lines.append(body_line)

        return "\n".join(lines)

    def _convert_raise(self, stmt: ast.Raise) -> str:
        """Convert Python raise to C exception throw.

        Example:
            raise ValueError("message")  ->  MGEN_RAISE(MGEN_ERROR_VALUE, "message");
            raise  (bare raise)          ->  mgen_rethrow();
        """
        if stmt.exc is None:
            # Bare raise - re-raise current exception
            return "mgen_rethrow();"

        if isinstance(stmt.exc, ast.Call) and isinstance(stmt.exc.func, ast.Name):
            exc_type = stmt.exc.func.id
            c_exc_type = self.exception_map.get(exc_type, "MGEN_ERROR_GENERIC")

            if stmt.exc.args:
                # Exception with message
                msg_expr = self._convert_expression(stmt.exc.args[0])
                return f"MGEN_RAISE({c_exc_type}, {msg_expr});"
            else:
                # Exception without message
                return f'MGEN_RAISE({c_exc_type}, "");\n'

        # Fallback for other raise patterns
        return 'MGEN_RAISE(MGEN_ERROR_GENERIC, "Unknown exception");'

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
        lines.append(f"if ({var_name} == NULL) MGEN_RAISE(multigen_errno_to_error(errno), strerror(errno));")
        lines.append("MGEN_TRY {")
        self._open_files[var_name] = mode
        self._unwind += [f"multigen_file_close({var_name});", "mgen_try_pop();"]
        for s in stmt.body:
            converted = self._convert_statement(s)
            if converted:
                lines.append(f"    {converted}")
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

    def _convert_attribute(self, expr: ast.Attribute) -> str:
        """Convert attribute access."""
        obj = self._convert_expression(expr.value)

        return self._member(expr.value, obj, expr.attr)

    def _convert_subscript(self, expr: ast.Subscript) -> str:
        """Convert subscript access (including nested like a[i][j]) and slicing."""
        # Check if this is a slice operation (e.g., list[1:3])
        if isinstance(expr.slice, ast.Slice):
            return self._convert_slice(expr)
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

        # Check if this is a nested subscript (e.g., a[i][j])
        if isinstance(expr.value, ast.Subscript):
            # This is nested - handle the outer subscript first
            inner = self._convert_subscript(expr.value)
            # The inner subscript returns a pointer (vec_int*), so we can use it directly
            # vec_vec_int_at returns vec_int*, so: *vec_int_at(vec_vec_int_at(&a, i), j)
            return f"*vec_int_at({inner}, {index})"

        # Convert object expression
        obj = self._convert_expression(expr.value)

        # Check if this is an STC container access
        if isinstance(expr.value, ast.Name):
            var_name = expr.value.id
            c_type = None

            # Check variable_context first (more reliable for explicit declarations)
            if var_name in self.variable_context:
                c_type = self.variable_context[var_name]
            # Fallback to inferred types
            elif var_name in self.inferred_types:
                c_type = self.inferred_types[var_name].c_type

            if c_type:
                # If it's a multigen_string_array_t*, use multigen_string_array_get()
                if c_type == "multigen_string_array_t*":
                    return f"multigen_string_array_get({obj}, {index})"
                # If it's a nested vector (vec_vec_int), first access returns a vec_int*
                elif c_type == "vec_vec_int":
                    return f"vec_vec_int_at(&{obj}, multigen_index({index}, vec_vec_int_size(&{obj})))"
                # If it's an STC vector type, use vec_*_at() function
                elif c_type.startswith("vec_"):
                    return _element_read(c_type, f"{c_type}_at(&{obj}, multigen_index({index}, {c_type}_size(&{obj})))")
                # If it's a map type, use appropriate get function
                elif c_type == "map_str_int":
                    # Vanilla C string map: returns int*, dereference it
                    return f"*(const int*)multigen_check_key(multigen_str_int_map_get({obj}, {index}))"
                elif c_type.startswith("map_"):
                    # STC map get returns a pointer to entry, need ->second for value
                    return f"((const {c_type}_value*)multigen_check_key({c_type}_get(&{obj}, {index})))->second"

        # Default: use direct array subscript
        return f"{obj}[{index}]"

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
        c_type = None
        if isinstance(expr.value, ast.Name):
            var_name = expr.value.id
            if var_name in self.variable_context:
                c_type = self.variable_context[var_name]
            elif var_name in self.inferred_types:
                c_type = self.inferred_types[var_name].c_type

        # Extract start, stop, step
        start = self._convert_expression(slice_obj.lower) if slice_obj.lower else "0"

        if c_type in ("char*", "const char*"):
            if slice_obj.step is not None:
                raise UnsupportedFeatureError("String slices with a step are not supported")
            stop = self._convert_expression(slice_obj.upper) if slice_obj.upper else "LLONG_MAX"
            return f"multigen_str_slice({obj}, {start}, {stop})"

        if not c_type or not c_type.startswith("vec_"):
            raise UnsupportedFeatureError(f"Slicing only supported for vec_* containers and strings, got {c_type}")

        step_node = slice_obj.step
        if step_node is not None and not (
            isinstance(step_node, ast.Constant)
            and isinstance(step_node.value, int)
            and not isinstance(step_node.value, bool)
            and step_node.value > 0
        ):
            raise UnsupportedFeatureError("Slice steps must be positive integer literals")
        stop = self._convert_expression(slice_obj.upper) if slice_obj.upper else f"{c_type}_size(&{obj})"
        step = self._convert_expression(step_node) if step_node else "1"

        # Generate unique variable name for the slice result
        slice_var = f"slice_result_{id(expr)}"

        # Python counts negative bounds from the end and clamps both to [0, len].
        slice_code = f"""({{
        {c_type} {slice_var} = {{0}};
        long long __mgen_lo = {start}, __mgen_hi = {stop}, __mgen_n = (long long){c_type}_size(&{obj});
        if (__mgen_lo < 0) __mgen_lo = __mgen_lo + __mgen_n < 0 ? 0 : __mgen_lo + __mgen_n;
        if (__mgen_hi < 0) __mgen_hi = __mgen_hi + __mgen_n < 0 ? 0 : __mgen_hi + __mgen_n;
        if (__mgen_lo > __mgen_n) __mgen_lo = __mgen_n;
        if (__mgen_hi > __mgen_n) __mgen_hi = __mgen_n;
        for (long long __mgen_i = __mgen_lo; __mgen_i < __mgen_hi; __mgen_i += {step}) {{
            {c_type}_push(&{slice_var}, *{c_type}_at(&{obj}, __mgen_i));
        }}
        {slice_var};
    }})"""

        return slice_code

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

        for value in expr.values:
            if isinstance(value, ast.Constant):
                # Literal string part: escape for the C literal, then protect '%'
                # from being read as a printf directive.
                if isinstance(value.value, str):
                    format_parts.append(escape_string_for_c_family(value.value).replace("%", "%%"))
            elif isinstance(value, ast.FormattedValue):
                expr_code = self._convert_expression(value.value)
                spec = extract_format_spec(value)
                if spec:
                    format_parts.append("%s")
                    args.append(self._format_with_spec(expr_code, value.value, spec))
                else:
                    # Expression - add placeholder
                    format_parts.append("%s")
                    # Wrap in appropriate conversion based on type
                    args.append(self._to_c_string_expr(expr_code, value.value))

        format_string = "".join(format_parts)

        if len(args) == 0:
            # Plain literal: no printf involved, so '%' must not stay doubled.
            return f'"{format_string.replace("%%", "%")}"'
        else:
            # Use multigen_sprintf_string helper (needs to be in runtime)
            args_str = ", ".join(args)
            return f'multigen_sprintf_string("{format_string}", {args_str})'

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

    def _to_c_string_expr(self, expr_code: str, node: ast.expr) -> str:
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
            self.includes_needed.add('#include "multigen_string_ops.h"')
            return f"multigen_int_to_string({expr_code})"
        raise UnsupportedFeatureError(f"Cannot format {ast.unparse(node)} as a string: its type is unknown")

    def _register_class(self, node: ast.ClassDef) -> str:
        """Record a class's fields in defined_structs and return its struct definition."""
        class_name = node.name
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
        if info.get("is_namedtuple"):
            return []
        if info.get("is_dataclass"):
            fields = info["instance_vars"]
            if not fields:
                return []
            params = ", ".join(f"{c_type} {name}" for name, c_type in fields.items())
            return [f"{node.name} make_{node.name}({params});"]
        prototypes = [] if self._has_init(node) else [f"{node.name} {node.name}_new(void);"]
        for method in self._extract_methods(node):
            signature, return_type = self._method_signature(node.name, method)
            self.function_return_types[self._method_c_name(node.name, method)] = return_type
            prototypes.append(f"{signature};")
        return prototypes

    def _convert_class(self, node: ast.ClassDef) -> str:
        """Convert a class's constructor and methods; its struct is emitted by _register_class."""
        info = self.defined_structs[node.name]
        if info.get("is_namedtuple"):
            return ""
        if info.get("is_dataclass"):
            fields = info["instance_vars"]
            return self._generate_dataclass_constructor(node.name, fields) if fields else ""
        parts = []
        if not self._has_init(node):
            parts.append(f"{node.name} {node.name}_new(void) {{\n    {node.name} obj = {{0}};\n    return obj;\n}}")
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
        # Only free functions write a mutated container back to the caller.
        probe = copy.deepcopy(method)
        probe.name = "__mgen_method"
        module = ast.Module(body=[*getattr(self, "_module_functions", []), probe], type_ignores=[])
        mutated = find_in_place_mutated_params(module).get(probe.name, set())
        params = []
        for arg in method.args.args[1:]:
            c_type = self._annotation_c_type(arg.annotation)
            if arg.arg in mutated and c_type.startswith(("vec_", "map_", "set_")):
                raise UnsupportedFeatureError(
                    f"Method '{method.name}' mutates its container parameter '{arg.arg}'; "
                    "only free functions pass the change back"
                )
            params.append((c_type, arg.arg))
        return params

    def _method_signature(self, class_name: str, method: ast.FunctionDef) -> tuple[str, str]:
        """Return a method's (or constructor's) C signature and return type."""
        params = [f"{c_type} {name}" for c_type, name in self._method_params(method)]
        if method.name == "__init__":
            return f"{class_name} {class_name}_new({', '.join(params) or 'void'})", class_name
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
                            py_type = self._get_type_annotation(annotation)
                            var_type = self.type_mapping.get(py_type, py_type)
                        else:
                            assert value is not None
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
            if isinstance(node, (ast.Return, ast.Try)):
                raise UnsupportedFeatureError(
                    f"{type(node).__name__.lower()} in __init__ of '{class_name}' is not supported"
                )
        signature, _ = self._method_signature(class_name, init_method)
        self._enter_function_scope(init_method)
        old_function = self.current_function
        self.current_function = f"{class_name}_new"
        self.variable_context["self"] = f"{class_name}*"
        for c_type, name in self._method_params(init_method):
            self.variable_context[name] = c_type

        body_lines: list[str] = []
        for stmt in init_method.body:
            converted = self._convert_method_statement(stmt, class_name)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines = [
            f"{class_name} obj = {{0}};",
            f"{class_name}* self = &obj;",
            *self._hoisted_decls,
            *body_lines,
            "return obj;",
        ]

        self.current_function = old_function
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
        old_function = self.current_function
        self.current_function = f"{class_name}_{method.name}"

        body_lines = []
        for stmt in method.body:
            converted = self._convert_method_statement(stmt, class_name)
            if converted:
                body_lines.extend(converted.split("\n"))
        body_lines[0:0] = self._hoisted_decls
        try_assigned = _names_assigned_in_try(method)
        body_lines = [_qualify_try_assigned(line, try_assigned) for line in body_lines]
        body_lines = _escape_struct_locals(body_lines, method)

        body = "\n".join(f"    {line}" if line.strip() else "" for line in body_lines)

        self.current_function = old_function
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
                if isinstance(stmt.annotation, ast.Name):
                    python_type = stmt.annotation.id
                    c_type = self.type_mapping.get(python_type, "int")
                    fields[field_name] = c_type
                elif isinstance(stmt.annotation, ast.Subscript):
                    # Handle generic types like list[int]
                    python_type = self._get_type_annotation(stmt.annotation)
                    c_type = self.type_mapping.get(python_type, python_type)
                    fields[field_name] = c_type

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

        # Create field list for initialization
        field_names = ", ".join(fields.keys())

        # Generate constructor function
        constructor = f"""{struct_name} make_{struct_name}({params_str})
{{
    return ({struct_name}){{{field_names}}};
}}"""

        return constructor

    def _convert_method_statement(self, stmt: ast.stmt, class_name: str) -> str:
        """Convert statement inside a method, handling self references."""
        if isinstance(stmt, ast.Assign):
            return self._convert_method_assignment(stmt, class_name)
        elif isinstance(stmt, ast.Return):
            return self._convert_method_return(stmt, class_name)
        else:
            # For other statements, use regular conversion but handle self references
            return self._convert_statement(stmt)

    def _convert_method_assignment(self, stmt: ast.Assign, class_name: str) -> str:
        """Convert assignment in method context."""
        if len(stmt.targets) != 1:
            raise UnsupportedFeatureError("Multiple assignment targets not supported")

        target = stmt.targets[0]

        # Handle self.attr = value
        if isinstance(target, ast.Attribute) and isinstance(target.value, ast.Name) and target.value.id == "self":
            attr_name = target.attr
            value_expr = self._convert_expression(stmt.value)
            return f"self->{attr_name} = {value_expr};"

        # Regular assignment
        return self._convert_assignment(stmt)

    def _convert_method_return(self, stmt: ast.Return, class_name: str) -> str:
        """Convert return statement in method context."""
        if stmt.value is None:
            return "return;"

        value_expr = self._convert_method_expression(stmt.value, class_name)
        return f"return {value_expr};"

    def _convert_method_expression(self, expr: ast.expr, class_name: str) -> str:
        """Convert expression in method context, handling self references."""
        if isinstance(expr, ast.Attribute):
            if isinstance(expr.value, ast.Name) and expr.value.id == "self":
                # self.attr becomes self->attr
                return f"self->{expr.attr}"

        # For other expressions, use regular conversion
        return self._convert_expression(expr)

    def _convert_list_comprehension(self, node: ast.ListComp) -> str:
        """Convert list comprehension; `k, v in d.items()` targets are typed for the comprehension only."""
        if len(node.generators) != 1:
            raise UnsupportedFeatureError("Multiple generators in list comprehensions not yet supported")
        generator = node.generators[0]
        items_loop = self._items_comprehension_loop(generator) if isinstance(generator.target, ast.Tuple) else None
        with self._scoped_types(items_loop[2] if items_loop else self._comprehension_target_type(generator)):
            return self._list_comprehension_code(node, generator, items_loop)

    def _comprehension_target_type(self, generator: ast.comprehension) -> dict[str, str]:
        """Type a comprehension's loop variable by the element type of the container it iterates.

        Raises:
            UnsupportedFeatureError: The iterated container's element type is not int or float.
        """
        if not (isinstance(generator.iter, ast.Name) and isinstance(generator.target, ast.Name)):
            return {}
        container_type = self._local_type(generator.iter.id)
        element = _ELEMENT_OF_CONTAINER.get(container_type or "")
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
        result_container_type = f"vec_{self._sanitize_type_name(result_element_type)}"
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
        elif isinstance(generator.iter, ast.Name):
            container_name = generator.iter.id
            loop_var = generator.target.id
            # Generate a clean index variable name
            index_var = self._generate_temp_var_name("idx")
            vec_type = self._local_type(container_name) or ""
            if not vec_type.startswith("vec_"):
                raise UnsupportedFeatureError(
                    f"List comprehensions over {vec_type or container_name} are not supported"
                )
            loop_code = f"for (size_t {index_var} = 0; {index_var} < {vec_type}_size(&{container_name}); {index_var}++)"
            element = _element_read(vec_type, f"{vec_type}_at(&{container_name}, {index_var})")
            loop_var_decl = f"{self.variable_context[loop_var]} {loop_var} = {element};\n        "

        else:
            raise UnsupportedFeatureError("Non-range iterables in comprehensions not yet supported")

        # Handle conditions (if any)
        condition_code = ""
        if generator.ifs:
            if len(generator.ifs) > 1:
                raise UnsupportedFeatureError("Multiple conditions in comprehensions not yet supported")

            condition = generator.ifs[0]
            condition_expr = self._convert_expression(condition)
            condition_code = f"if ({condition_expr}) "

        # Convert the expression
        expr_str = self._convert_expression(node.elt)

        # Generate the comprehension code differently based on iteration type
        # Use GCC statement expression syntax ({ ... }) to allow use in initializers
        # Note: Last expression in statement expression must end with semicolon
        if loop_var_decl:
            # Container iteration requires extracting the element first
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {loop_code} {{
        {loop_var_decl}{condition_code}vec_{self._sanitize_type_name(result_element_type)}_push(&{temp_var}, {expr_str});
    }}
    {temp_var};
}})"""
        else:
            # Range-based iteration is simpler
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {loop_code} {{
        {condition_code}vec_{self._sanitize_type_name(result_element_type)}_push(&{temp_var}, {expr_str});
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
        with self._scoped_types(items_loop[2] if items_loop else {}):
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

        # Check if we need to use fallback type for string-keyed maps
        key_sanitized = self._sanitize_type_name(key_type)
        val_sanitized = self._sanitize_type_name(value_type)

        # For string-keyed maps, we use the fallback type multigen_str_int_map_t*
        if key_sanitized == "str" and val_sanitized == "int":
            result_container_type = "multigen_str_int_map_t*"
            use_fallback = True
        else:
            result_container_type = f"map_{key_sanitized}_{val_sanitized}"
            self._used_containers.add(result_container_type)
            use_fallback = False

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
            else:
                raise UnsupportedFeatureError("Non-range iterables in dict comprehensions not yet supported")
        else:
            raise UnsupportedFeatureError("Only simple loop variables or 2-tuple unpacking supported in comprehensions")

        # Handle conditions (if any)
        condition_code = ""
        if generator.ifs:
            if len(generator.ifs) > 1:
                raise UnsupportedFeatureError("Multiple conditions in dict comprehensions not yet supported")

            condition = generator.ifs[0]
            condition_expr = self._convert_expression(condition)
            condition_code = f"if ({condition_expr}) "

        # Convert the key and value expressions
        key_str = self._convert_expression(node.key)
        value_str = self._convert_expression(node.value)

        # Generate the comprehension code using GCC statement expression syntax
        # If we have tuple unpacking, insert the unpacking code in the loop body
        loop_body_prefix = ""
        if loop_var is None:
            # Tuple unpacking case - add the unpacking code
            loop_body_prefix = f"{tuple_unpacking_code}"

        # Generate code based on whether we're using fallback or STC types
        if use_fallback:
            # Fallback type uses pointer and different API
            comp_code = f"""({{
    {result_container_type} {temp_var} = multigen_str_int_map_new();
    {loop_code} {{
        {loop_body_prefix}{condition_code}multigen_str_int_map_insert({temp_var}, {key_str}, {value_str});
    }}
    {temp_var};
}})"""
        else:
            # STC type uses struct and STC API
            comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {loop_code} {{
        {loop_body_prefix}{condition_code}{result_container_type}_insert(&{temp_var}, {key_str}, {value_str});
    }}
    {temp_var};
}})"""

        return comp_code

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
        elif isinstance(generator.iter, ast.Name):
            container_name = generator.iter.id
            container_type = None

            # Check variable_context first
            if container_name in self.variable_context:
                container_type = self.variable_context[container_name]
            elif container_name in self.inferred_types:
                container_type = self.inferred_types[container_name].c_type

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
        condition_code = ""
        if generator.ifs:
            if len(generator.ifs) > 1:
                raise UnsupportedFeatureError("Multiple conditions in set comprehensions not yet supported")

            condition = generator.ifs[0]
            condition_expr = self._convert_expression(condition)
            condition_code = f"if ({condition_expr}) "

        # Convert the expression
        expr_str = self._convert_expression(node.elt)

        # Generate the comprehension code using GCC statement expression syntax
        # If we have a loop_var_decl, add it inside the loop body
        loop_body_prefix = ""
        if loop_var_decl:
            loop_body_prefix = f"{loop_var_decl};\n        "

        comp_code = f"""({{
    {result_container_type} {temp_var} = {{0}};
    {loop_code} {{
        {loop_body_prefix}{condition_code}{self._set_add(result_container_type, temp_var, expr_str)};
    }}
    {temp_var};
}})"""

        return comp_code

    def _convert_list_literal(self, expr: ast.List) -> str:
        """Convert a list literal in expression position to a statement expression that builds the vec."""
        if not expr.elts:
            return "{0}"
        vec_type = _VEC_OF_ELEMENT.get(self._uniform_type(expr.elts) or "")
        if vec_type is None:
            raise UnsupportedFeatureError(
                "List literals outside an annotated assignment need int, float or str elements of one type"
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
