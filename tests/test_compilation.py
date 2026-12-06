"""Compilation tests - verify all backends generate compilable, executable code.

This test suite is part of Phase 1: Compilation Verification.
It ensures that:
1. Generated code compiles without errors
2. Compiled executables run successfully
3. Output matches expected results
"""

import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Optional

import pytest

from multigen.backends.registry import registry
from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

# A registered backend is not a usable one: registration only needs the Python
# module, while compiling needs the target toolchain on PATH. CI runners ship
# gcc/g++/rustc/go/ghc but not ocamlc, so these tests have to ask about the
# compiler rather than the registry, the way the LLVM and Deno suites do.
BACKEND_COMPILERS = {
    "c": "gcc",
    "cpp": "g++",
    "rust": "rustc",
    "go": "go",
    "haskell": "ghc",
    "ocaml": "ocamlc",
}


def _ocaml_toolchain_available() -> bool:
    """Check for ocamlc directly or through an initialized opam switch."""
    if shutil.which("ocamlc"):
        return True
    if not shutil.which("opam"):
        return False
    try:
        result = subprocess.run(
            ["opam", "exec", "--", "ocamlc", "-version"], capture_output=True, text=True, timeout=30
        )
    except (OSError, subprocess.SubprocessError):
        return False
    return result.returncode == 0


def toolchain_available(backend: str) -> bool:
    """Report whether the compiler this backend shells out to is installed."""
    if backend == "ocaml":
        return _ocaml_toolchain_available()
    compiler = BACKEND_COMPILERS.get(backend)
    if compiler is None:
        return True
    return shutil.which(compiler) is not None


class CompilationTestHelper:
    """Helper class for compilation testing."""

    @staticmethod
    def get_fixture_path(filename: str) -> Path:
        """Get path to a test fixture file."""
        return Path(__file__).parent / "fixtures" / "compilation" / filename

    @staticmethod
    def compile_and_run(
        source_file: Path, backend: str, expected_output: str, timeout: int = 10
    ) -> tuple[bool, str, str]:
        """Generate, compile, and run code for a backend.

        Returns:
            (success, stdout, stderr)
        """
        if not registry.has_backend(backend):
            pytest.skip(f"Backend {backend} not available")

        if not toolchain_available(backend):
            pytest.skip(f"Toolchain for backend {backend} not installed")

        with tempfile.TemporaryDirectory() as tmpdir:
            output_dir = Path(tmpdir)

            # Generate code
            try:
                pipeline = MultiGenPipeline(
                    target_language=backend, config=PipelineConfig(target_language=backend, build_mode=BuildMode.DIRECT)
                )
                result = pipeline.convert(source_file, output_path=output_dir)

                if not result.success:
                    error_msg = "; ".join(result.errors) if result.errors else "Unknown error"
                    return False, "", f"Code generation failed: {error_msg}"

            except Exception as e:
                return False, "", f"Pipeline error: {str(e)}"

            # Get the executable path from result
            if result.executable_path:
                executable = Path(result.executable_path)
            else:
                # Fallback: search for executable
                executable = CompilationTestHelper._find_executable(output_dir, source_file.stem, backend)

            if not executable or not executable.exists():
                return (
                    False,
                    "",
                    f"No executable found. Result executable_path: {result.executable_path}, searched in: {output_dir}",
                )

            # Run the executable
            try:
                process = subprocess.run(
                    [str(executable)], capture_output=True, text=True, timeout=timeout, cwd=output_dir
                )

                stdout = process.stdout.strip()
                stderr = process.stderr.strip()

                # Check if output matches expected
                if stdout == expected_output.strip():
                    return True, stdout, stderr
                else:
                    return False, stdout, f"Output mismatch. Expected: '{expected_output}', Got: '{stdout}'"

            except subprocess.TimeoutExpired:
                return False, "", f"Execution timeout after {timeout}s"
            except Exception as e:
                return False, "", f"Execution error: {str(e)}"

    @staticmethod
    def _find_executable(output_dir: Path, base_name: str, backend: str) -> Optional[Path]:
        """Find the generated executable."""
        # Common patterns for executables
        candidates = [
            output_dir / base_name,  # Unix executable
            output_dir / f"{base_name}.exe",  # Windows executable
            output_dir / "target" / "debug" / base_name,  # Rust
            output_dir / "target" / "release" / base_name,  # Rust release
        ]

        for candidate in candidates:
            if candidate.exists() and candidate.is_file():
                # Check if it's executable (Unix) or exists (Windows)
                if candidate.stat().st_mode & 0o111 or candidate.suffix == ".exe":
                    return candidate

        return None


# Differential testing: CPython is the oracle for every program and backend.
TESTS_DIR = Path(__file__).parent
DIFFERENTIAL_PROGRAMS = sorted(
    [*(TESTS_DIR / "translation").glob("*.py"), *(TESTS_DIR / "fixtures" / "differential").glob("*.py")]
)
# TypeScript is left out: its xfail entries cannot be measured without deno.
DIFFERENTIAL_BACKENDS = ["c", "cpp", "rust", "go", "haskell", "ocaml", "llvm"]

# Known (backend, program) failures. strict=True turns a fix into an XPASS
# failure, so an entry must be deleted once its pair passes.
KNOWN_FAILURES: dict[tuple[str, str], str] = {
    (
        "c",
        "containers.py",
    ): "generation: C backend does not support: Only for loops with range() or container iteration supported",
    ("c", "comprehension_filters.py"): "generation: Non-range iterables in dict comprehensions not yet supported",
    ("cpp", "test_dict_comprehension.py"): "compile: 'str' was not declared in this scope; did you mean 'std'?",
    ("cpp", "test_math_import.py"): "compile: 'math' was not declared in this scope",
    ("cpp", "test_string_membership.py"): "compile: 'std::string' has no member named 'count'",
    ("cpp", "test_string_membership_simple.py"): "compile: 'std::string' has no member named 'count'",
    ("cpp", "test_string_methods.py"): "compile: 'std::string' has no member named 'count'",
    ("cpp", "test_string_methods_new.py"): "compile: 'std::string' has no member named 'count'",
    ("go", "test_container_iteration.py"): "compile: declared and not used: name",
    (
        "go",
        "test_dict_comprehension.py",
    ): "compile: cannot use multigen.DictComprehensionFromRange[int, int](multigen.NewRange(3), func(x int)",
    ("go", "test_list_comprehension.py"): "compile: declared and not used: count1",
    ("go", "test_math_import.py"): "compile: undefined: result",
    ("go", "test_set_support.py"): "compile: numbers.Add undefined (type map[int]bool has no field or method Add)",
    ("go", "test_string_membership.py"): 'compile: cannot convert "xyz" (untyped string constant) to type int',
    ("go", "test_string_membership_simple.py"): "compile: assignment mismatch: 2 variables but 1 value",
    ("go", "test_string_methods.py"): "compile: assignment mismatch: 2 variables but 1 value",
    ("go", "test_string_methods_new.py"): "compile: assignment mismatch: 2 variables but 1 value",
    ("go", "test_struct_field_access.py"): "compile: declared and not used: area",
    ("haskell", "class_mutation.py"): "compile: type mismatch",
    ("haskell", "exceptions.py"): "generation: Haskell backend does not support try/except",
    (
        "haskell",
        "nested_containers_comprehensive.py",
    ): "generation: for loop at line 18 in pure function 'test2dListFunctionParams' matches no fold pattern",
    ("haskell", "test_2d_simple.py"): "compile: parse error",
    (
        "haskell",
        "test_container_iteration.py",
    ): "generation: for loop at line 9 in pure function 'testListIteration' matches no fold pattern",
    ("haskell", "test_control_flow.py"): "generation: While loops not directly supported in Haskell",
    ("haskell", "test_math_import.py"): "compile: parse error",
    ("haskell", "test_set_support.py"): "compile: parse error",
    ("haskell", "test_simple_string_ops.py"): "compile: parse error",
    ("haskell", "test_string_membership.py"): "compile: no instance",
    ("haskell", "test_string_membership_simple.py"): "compile: no instance",
    ("haskell", "test_string_methods.py"): "compile: type mismatch",
    ("haskell", "test_string_methods_new.py"): "compile: type mismatch",
    ("haskell", "test_string_split_simple.py"): "compile: parse error",
    ("haskell", "test_struct_field_access.py"): "compile: multiple declarations",
    ("ocaml", "class_mutation.py"): "compile: Unbound value self",
    ("ocaml", "containers.py"): "compile: This function has type int -> string",
    (
        "ocaml",
        "nested_containers_comprehensive.py",
    ): "compile: This function has type int -> Multigen_runtime.Range.range",
    ("ocaml", "simple_infer_test.py"): "compile: This expression has type int array",
    ("ocaml", "test_container_iteration.py"): "compile: This expression has type int array",
    (
        "ocaml",
        "test_dataclass_basic.py",
    ): "generation: OCaml backend does not support class 'Point': fields declared in the class body (dataclass",
    ("ocaml", "test_dict_comprehension.py"): "compile: Unbound value str",
    ("ocaml", "test_math_import.py"): "generation: Unsupported statement: Import",
    (
        "ocaml",
        "test_namedtuple_basic.py",
    ): "generation: OCaml backend does not support class 'Coordinate': fields declared in the class body (data",
    ("ocaml", "test_set_support.py"): "compile: This expression has type 'a list",
    (
        "ocaml",
        "test_string_membership.py",
    ): "compile: This expression has type string but an expression was expected of type",
    (
        "ocaml",
        "test_string_membership_simple.py",
    ): "compile: This expression has type string but an expression was expected of type",
    (
        "ocaml",
        "test_string_methods.py",
    ): "compile: This expression has type string but an expression was expected of type",
    (
        "ocaml",
        "test_string_methods_new.py",
    ): "compile: This expression has type string but an expression was expected of type",
    ("ocaml", "test_string_split_simple.py"): "compile: This expression has type string list",
    ("ocaml", "comprehensions.py"): "compile: This expression has type int array",
    ("ocaml", "comprehension_filters.py"): "compile: This expression has type int array",
    (
        "ocaml",
        "test_struct_field_access.py",
    ): "generation: OCaml backend does not support class 'Rectangle': fields declared in the class body (datac",
    ("llvm", "class_mutation.py"): "generation: LLVM backend does not support module-level ClassDef",
    ("llvm", "container_iteration_test.py"): "exits 60 with correct stdout",
    ("llvm", "containers.py"): "generation: LLVM backend does not support expression type: Slice",
    ("llvm", "exceptions.py"): "generation: LLVM backend does not support try/except",
    ("llvm", "nested_2d_params.py"): 'generation: Type of #1 arg mismatch: %"struct.vec_int"* != i64',
    ("llvm", "nested_2d_return.py"): 'generation: Type of #2 arg mismatch: i64 != %"struct.vec_int"*',
    ("llvm", "nested_2d_simple.py"): 'generation: Type of #2 arg mismatch: i64 != %"struct.vec_int"*',
    ("llvm", "nested_containers_comprehensive.py"): 'generation: Type of #2 arg mismatch: i64 != %"struct.vec_int"*',
    ("llvm", "recursion_and_lists.py"): "generation: Print for type IRDataType.VOID not implemented",
    ("llvm", "simple_infer_test.py"): "generation: LLVM backend cannot translate this Assign at line 2: numbers = []",
    ("llvm", "simple_test.py"): "exits 1 with correct stdout",
    ("llvm", "string_methods_test.py"): "generation: Function '__method_find__' not found in symbol table",
    ("llvm", "test_container_iteration.py"): "generation: fails with an empty error message",
    ("llvm", "test_dataclass_basic.py"): "generation: LLVM backend does not support module-level ClassDef",
    ("llvm", "test_dict_comprehension.py"): "generation: AST expression Call not implemented in comprehensions",
    ("llvm", "test_list_comprehension.py"): "exits 13 with correct stdout",
    ("llvm", "test_list_slicing.py"): "generation: LLVM backend does not support expression type: Slice",
    ("llvm", "test_math_import.py"): "generation: Function '__method_sqrt__' not found in symbol table",
    ("llvm", "test_namedtuple_basic.py"): "generation: LLVM backend does not support module-level ClassDef",
    ("llvm", "test_set_support.py"): "generation: LLVM backend does not support expression type: Set",
    ("llvm", "test_simple_slice.py"): "generation: LLVM backend does not support expression type: Slice",
    ("llvm", "test_simple_string_ops.py"): "generation: Binary operator '==' not implemented for type IRDataType.BOOL",
    ("llvm", "test_string_membership.py"): "generation: Binary operator 'in' not implemented for type IRDataType.BOOL",
    (
        "llvm",
        "test_string_membership_simple.py",
    ): "generation: Binary operator 'in' not implemented for type IRDataType.BOOL",
    ("llvm", "test_string_methods.py"): "generation: Function '__method_find__' not found in symbol table",
    ("llvm", "test_string_methods_new.py"): "generation: Binary operator 'in' not implemented for type IRDataType.BOOL",
    (
        "llvm",
        "test_string_split_simple.py",
    ): "generation: Binary operator '==' not implemented for type IRDataType.BOOL",
    ("llvm", "test_struct_field_access.py"): "generation: LLVM backend does not support expression type: Attribute",
    ("llvm", "comprehensions.py"): "generation: LLVM backend does not support expression type: Set",
    ("llvm", "comprehension_filters.py"): "generation: fails with an empty error message",
}

for _program in (
    "exc_bare_raise.py",
    "exc_catch_exception.py",
    "exc_container_mutated_by_call.py",
    "exc_locals_survive.py",
    "exc_raise_in_handler.py",
    "exc_unmatched_propagates.py",
):
    KNOWN_FAILURES[("haskell", _program)] = "generation: Haskell backend does not support try/except"
    KNOWN_FAILURES[("llvm", _program)] = "generation: LLVM backend does not support try/except"
KNOWN_FAILURES[("ocaml", "exc_locals_survive.py")] = "compile: a parameter assigned in a try body is not a ref"
KNOWN_FAILURES[("ocaml", "exc_container_mutated_by_call.py")] = "runtime: a callee's append to a list parameter is lost"


def _differential_params() -> list:
    params = []
    for backend in DIFFERENTIAL_BACKENDS:
        for program in DIFFERENTIAL_PROGRAMS:
            reason = KNOWN_FAILURES.get((backend, program.name))
            marks = [pytest.mark.xfail(strict=True, reason=reason)] if reason else []
            params.append(pytest.param(backend, program, marks=marks, id=f"{backend}-{program.stem}"))
    return params


def cpython_stdout(program: Path) -> str:
    """Run a program under CPython and return its stdout.

    The backends call `main()` whether or not a `__main__` guard exists, so an
    unguarded program has it called here too. Its return value is discarded,
    as the compiled programs discard it.
    """
    if "__main__" in program.read_text():
        script = "import runpy, sys; runpy.run_path(sys.argv[1], run_name='__main__')"
    else:
        script = "import runpy, sys; runpy.run_path(sys.argv[1])['main']()"
    proc = subprocess.run([sys.executable, "-c", script, str(program)], capture_output=True, text=True, timeout=30)
    assert proc.returncode == 0, proc.stderr
    return proc.stdout


@pytest.mark.slow
@pytest.mark.parametrize("backend,program", _differential_params())
def test_compiled_output_matches_cpython(backend: str, program: Path, tmp_path: Path) -> None:
    """Compiled stdout must equal CPython's, with exit status 0."""
    if not toolchain_available(backend):
        pytest.skip(f"Toolchain for backend {backend} not installed")
    expected = cpython_stdout(program)

    result = MultiGenPipeline(config=PipelineConfig(target_language=backend, build_mode=BuildMode.DIRECT)).convert(
        program, output_path=tmp_path
    )
    assert result.success, result.errors
    executable = Path(result.executable_path or "")
    assert executable.is_file(), f"no executable at {executable}"

    proc = subprocess.run([str(executable)], capture_output=True, text=True, timeout=30, cwd=tmp_path)
    assert (proc.stdout, proc.returncode) == (expected, 0), proc.stderr


# Programs that end in an uncaught exception. CPython prints the stdout produced
# so far, writes the exception to stderr, and exits with status 1.
ERROR_PROGRAMS = sorted((TESTS_DIR / "fixtures" / "differential_errors").glob("*.py"))

# Known (backend, program) deviations, strict like KNOWN_FAILURES.

KNOWN_ERROR_FAILURES: dict[tuple[str, str], str] = {
    (backend, program): f"generation: {backend} backend does not support try/except"
    for backend in ("haskell", "llvm")
    for program in ("raise_after_return_in_try.py", "unmatched_handler.py")
}


def _error_params() -> list:
    params = []
    for backend in DIFFERENTIAL_BACKENDS:
        for program in ERROR_PROGRAMS:
            reason = KNOWN_ERROR_FAILURES.get((backend, program.name))
            marks = [pytest.mark.xfail(strict=True, reason=reason)] if reason else []
            params.append(pytest.param(backend, program, marks=marks, id=f"{backend}-{program.stem}"))
    return params


def cpython_failure(program: Path) -> tuple[str, int, str]:
    """Run a failing program under CPython; return its stdout, exit status and exception name."""
    # PYTHON_COLORS=0 overrides FORCE_COLOR (set in CI), which colorizes 3.13+ tracebacks.
    env = {**os.environ, "PYTHON_COLORS": "0"}
    proc = subprocess.run([sys.executable, str(program)], capture_output=True, text=True, timeout=30, env=env)
    assert proc.returncode != 0, "error fixture exited 0"
    return proc.stdout, proc.returncode, proc.stderr.strip().splitlines()[-1].split(":")[0]


@pytest.mark.slow
@pytest.mark.parametrize("backend,program", _error_params())
def test_uncaught_exception_matches_cpython(backend: str, program: Path, tmp_path: Path) -> None:
    """Compiled stdout and exit status must equal CPython's, and stderr must name the exception."""
    if not toolchain_available(backend):
        pytest.skip(f"Toolchain for backend {backend} not installed")
    expected_stdout, expected_status, exception = cpython_failure(program)

    result = MultiGenPipeline(config=PipelineConfig(target_language=backend, build_mode=BuildMode.DIRECT)).convert(
        program, output_path=tmp_path
    )
    assert result.success, result.errors
    executable = Path(result.executable_path or "")
    assert executable.is_file(), f"no executable at {executable}"

    proc = subprocess.run([str(executable)], capture_output=True, text=True, timeout=30, cwd=tmp_path)
    assert (proc.stdout, proc.returncode) == (expected_stdout, expected_status), proc.stderr
    assert exception in proc.stderr


@pytest.mark.slow
@pytest.mark.parametrize("backend", DIFFERENTIAL_BACKENDS)
def test_negative_int_exponent_is_not_a_wrong_int(backend: str, tmp_path: Path) -> None:
    """Python yields the float 0.5. A static int result cannot hold it, so the run must fail."""
    if not toolchain_available(backend):
        pytest.skip(f"Toolchain for backend {backend} not installed")
    source = tmp_path / "negative_exp.py"
    source.write_text(
        "def power(base: int, exp: int) -> int:\n    return base**exp\n\n\n"
        'def main() -> None:\n    print(power(2, -1))\n\n\nif __name__ == "__main__":\n    main()\n'
    )
    result = MultiGenPipeline(config=PipelineConfig(target_language=backend, build_mode=BuildMode.DIRECT)).convert(
        source, output_path=tmp_path
    )
    assert result.success, result.errors
    proc = subprocess.run([str(result.executable_path)], capture_output=True, text=True, timeout=30, cwd=tmp_path)
    assert proc.returncode != 0
    assert proc.stdout == ""


class TestCBackendCompilation:
    """Test C backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "c", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "c", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestCppBackendCompilation:
    """Test C++ backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "cpp", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "cpp", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestRustBackendCompilation:
    """Test Rust backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "rust", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "rust", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestGoBackendCompilation:
    """Test Go backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "go", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "go", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestHaskellBackendCompilation:
    """Test Haskell backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "haskell", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "haskell", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestOCamlBackendCompilation:
    """Test OCaml backend compilation."""

    def test_simple_math_compiles(self):
        """Test that simple math operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "ocaml", "16")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "16", f"Expected output '16', got '{stdout}'"

    def test_string_ops_compiles(self):
        """Test that string operations compile and run."""
        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, "ocaml", "HELLO")

        assert success, f"Compilation/execution failed: {stderr}"
        assert stdout == "HELLO", f"Expected output 'HELLO', got '{stdout}'"


class TestCrossBackendConsistency:
    """Test that all backends produce consistent results."""

    @pytest.mark.parametrize("backend", ["c", "cpp", "rust", "go", "haskell", "ocaml"])
    def test_simple_math_consistency(self, backend):
        """Test that all backends produce the same output for simple math."""
        if not registry.has_backend(backend):
            pytest.skip(f"Backend {backend} not available")

        if not toolchain_available(backend):
            pytest.skip(f"Toolchain for backend {backend} not installed")

        source = CompilationTestHelper.get_fixture_path("simple_math.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, backend, "16")

        assert success, f"Backend {backend} failed: {stderr}"
        assert stdout == "16", f"Backend {backend} output mismatch: got '{stdout}'"

    @pytest.mark.parametrize("backend", ["c", "cpp", "rust", "go", "haskell", "ocaml"])
    def test_string_ops_consistency(self, backend):
        """Test that all backends produce the same output for string operations."""
        if not registry.has_backend(backend):
            pytest.skip(f"Backend {backend} not available")

        if not toolchain_available(backend):
            pytest.skip(f"Toolchain for backend {backend} not installed")

        source = CompilationTestHelper.get_fixture_path("string_ops.py")
        success, stdout, stderr = CompilationTestHelper.compile_and_run(source, backend, "HELLO")

        assert success, f"Backend {backend} failed: {stderr}"
        assert stdout == "HELLO", f"Backend {backend} output mismatch: got '{stdout}'"
