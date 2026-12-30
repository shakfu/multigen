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

import ast
from pathlib import Path
from typing import Any, Optional

from ..base import AbstractEmitter
from ..errors import UnsupportedFeatureError
from ..preferences import BackendPreferences
from .converter import MultiGenPythonToCConverter, _widen_python_int
from .readable import comments_of, readable


class CEmitter(AbstractEmitter):
    """C code emitter with integrated runtime libraries and sophisticated py2c conversion."""

    def __init__(self, preferences: Optional[BackendPreferences] = None) -> None:
        """Initialize C emitter with sophisticated py2c conversion and runtime support."""
        super().__init__(preferences)
        self.runtime_dir = Path(__file__).parent / "runtime"
        self.use_runtime = self.runtime_dir.exists()

        # Initialize sophisticated py2c converter with preferences
        self.py2c_converter = MultiGenPythonToCConverter(preferences)

        # Enhanced type mapping for C code generation
        self.type_map = {
            "int": "int",
            "float": "double",
            "bool": "bool",
            "str": "char*",
            "void": "void",
            "list": "vec_int",  # Default to int vector, will be specialized
            "dict": "map_str_int",  # Default to string->int map
            "set": "set_int",  # Default to int set
        }

    def map_python_type(self, python_type: str) -> str:
        """Map Python type to C type."""
        return self.type_map.get(python_type, "int")

    def emit_function(self, func_node: ast.FunctionDef, type_context: dict[str, str]) -> str:
        """Generate one C function with the module converter; type_context is unused."""
        return _widen_python_int(MultiGenPythonToCConverter(self.preferences)._convert_function(func_node))

    def emit_module(self, source_code: str, analysis_result: Optional[Any] = None, semantic_mapping: Any = None) -> str:
        """Generate complete C module using sophisticated py2c conversion."""
        # Note: semantic_mapping from Phase 4 available for future optimization
        try:
            # Try sophisticated py2c conversion first
            comments = comments_of(source_code)
            self.py2c_converter.commented = set(comments)
            return readable(self.py2c_converter.convert_code(source_code), comments)
        except UnsupportedFeatureError as e:
            # Log detailed error and fail gracefully
            error_msg = f"C backend does not support: {e}"
            raise UnsupportedFeatureError(error_msg, location=e.context.location) from e
        except Exception as e:
            # Unexpected error - provide diagnostics
            error_msg = f"C code generation failed: {e}\nPlease report this issue with the input file."
            raise UnsupportedFeatureError(error_msg) from e

    def can_use_simple_emission(self, func_node: ast.FunctionDef, type_context: dict[str, str]) -> bool:
        """Check if simple emission can be used for this code."""
        # With runtime support, we can handle more complex cases
        return not self.use_runtime
