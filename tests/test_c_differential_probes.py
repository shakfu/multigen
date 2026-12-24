"""C backend differential probes from REVIEW_C.md.

Each fixture in fixtures/differential_c is a small program for one finding,
named by its finding ID. CPython is the oracle. Programs go through the full
pipeline. A program listed in REFUSED must be refused with the given message;
every other program must build and match CPython.
"""

import os
import subprocess
import sys
from pathlib import Path

import pytest
from right_to_left import right_to_left

from multigen.backends.c.builder import CBuilder
from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

FIXTURES = Path(__file__).parent / "fixtures" / "differential_c"

# Constructs the C backend cannot translate faithfully, keyed by fixture stem.
# The value is a substring of the expected error.
REFUSED: dict[str, str] = {
    "c53_bool_in_container": "containers of bool are not supported",
    "c73_module_level_statement": "Module-level Expr statements are not supported",
    "c74_set_operator": "a | b is not supported",
    "c75_or_mixed_types": "n or 2.5 may yield double or int",
    "c94_typevar": "TypeVar 'T' is not supported",
    "c95_typevar_annotated": "TypeVar 'T' is not supported",
    "c96_comprehension_two_fors": "Validation failed for Comprehensions",
    "c97_with_without_as": "Context manager requires 'as' variable binding",
    "c98_with_two_managers": "Multiple context managers in single 'with' not supported",
    "c99_fstring_conversion_flag": "F-string conversion flags (!r, !s, !a) are not yet supported",
    "c103_mutated_param_rebound": "mutates its parameter 'xs' and also binds that name",
    "c107_alias_list_assign": "ys.append(i) changes an object that line",
    "c108_alias_returned_param": "ys.append(i) changes an object that line",
    "c110_alias_loop_target_append": "row.append(5) changes an object that line",
    "c111_alias_push_then_grow": "row.append(2) changes an object that line",
    "c115_mutated_param_rebound": "'f' mutates its parameter 'xs' and also rebinds it",
    "c116_int_as_float_list_arg": "1 is an int where a float is declared",
    "c117_int_as_float_list_return": "1 is an int where a float is declared",
    "c118_int_as_float_nested_arg": "2 is an int where a float is declared",
    "c119_int_as_float_scalar_arg": "1 is an int where a float is declared",
    "c120_int_as_float_return": "n is an int where a float is declared",
    "c121_int_as_float_constructor": "1 is an int where a float is declared",
    "c122_int_as_float_dataclass": "1 is an int where a float is declared",
    "c123_int_as_float_method_arg": "2 is an int where a float is declared",
    "c124_int_as_float_annotated": "1 is an int where a float is declared",
    "c125_int_as_float_reassign": "2 is an int where a float is declared",
    "c126_int_as_float_dict_value": "1 is an int where a float is declared",
    "c127_int_as_float_set_literal": "1 is an int where a float is declared",
    "c128_int_as_float_append": "1 is an int where a float is declared",
    "c129_int_as_float_store": "3 is an int where a float is declared",
    "c130_int_list_as_float_list": "a is a list[int] where a list[float] is declared",
    "c131_bool_as_float": "True is a bool where a float is declared",
    "c132_int_expr_as_float": "len(xs) is an int where a float is declared",
    "c136_int_as_float_dict_key_store": "1 is an int where a float is declared",
    "c137_bool_as_int": "True is a bool where an int is declared",
    "c138_int_as_bool": "3 is an int where a bool is declared",
    "c139_float_as_int": "2.5 is a float where an int is declared",
    "c140_str_as_int": "'ab' is a str where an int is declared",
    "c141_int_as_str": "3 is an int where a str is declared",
    "c142_str_map_value_type": "src is a dict[str, int] where a dict[str, float] is declared",
    "c143_nested_list_store": "1 is an int where a float is declared",
    "c144_str_minus_str": "a - 'cd' is not supported for operands str and str",
    "c145_str_plus_bool": "name() + True is not supported for operands str and bool",
    "c146_str_compared_with_number": "name() == 1 compares a str with a number",
    "c147_str_times_int": "a * 2 is not supported for operands str and int",
    "c148_invert_float": "~x is not supported for an operand float",
    "c150_index_literal": "[3, 1, 2][1] indexes a literal",
    "c156_dict_comprehension_float_key": "builds a dict[float, int]",
    "c157_index_call_result": "s.split()[1] indexes a call's result",
    "c159_bare_annotation_append": "a bare 'list' annotation holds int here",
    "c163_print_set": "CPython's set order is not reproduced",
    "c165_dict_get_no_default": "returns None for a missing key",
    "c172_field_alias_resized_by_method": "changes an object that line 22 gave a second name",
    "c173_namedtuple_container_field": "C copies NamedTuples",
    "c174_list_passed_twice": "passes one object twice",
    "c175_instance_and_field_passed": "passes one object twice",
    "c176_field_captures_argument": "changes an object that line 11 gave a second name",
    "c178_augmented_store_call_in_key": "bind the container and key to variables first",
    "c179_augmented_store_reordered": "bind the right side to a variable first",
    "c181_loop_over_returned_field_resized": "changes an object that line 14 gave a second name",
    "c187_generator_expression_len": "is only supported as the argument of sum(), min(), max() or sorted()",
    "c188_generator_expression_truth": "is only supported as the argument of sum(), min(), max() or sorted()",
    "c191_field_copy_changed_through_second_name": "changes an object that line 12 gave a second name",
    "c192_element_field_changed_through_pointer": "changes an object that line 12 gave a second name",
    "c193_nested_field_changed_through_outer": "changes an object that line 22 gave a second name",
    "c194_list_of_namedtuples": "containers of NamedTuples are not supported",
    "c195_print_list_of_instances": "which Python prints by address",
    "c196_set_of_instances": "only list[P], dict[int, P] and dict[str, P]",
    "c208_delete_name": "del takes a list or dict element",
    "c209_exception_object": "a caught exception can only be read as text",
    "c210_compare_nested_lists": "compares containers, which is not supported",
    "c211_element_read_before_change": "is read before an operand that may replace it",
    "c07_with_non_open_manager": "with is only supported for open()",
    "c09_min_mixed_int_float": "min(1, 2.5) is not supported",
    "c13_field_assigned_two_types": "Field 'v' of 'P' is assigned both",
    "c14_set_literal_unannotated": "Non-empty set literals are only supported in an annotated assignment",
    "c27_set_loop_order_dependent": "Iterating over set 's' is only supported when the result does not depend on order",
    "c41_int_literal_beyond_64_bits": "Integer literal 18446744073709551616 needs more than 64 bits",
    "h02_reannotate_other_type": "'x' is annotated as both float and int",
    "s06_bind_python_type_name": "Binding the name 'int' is not supported",
    "s08_unhandled_builtin": "Built-in divmod() is not supported",
}

# Programs whose last print needs what C does not reproduce: an int beyond 64 bits, a complex
# number, or a text that varies between CPython versions. Keyed by fixture stem; the value is a substring of the stderr message.
# C must print every earlier line, then stop with exit status 1.
STOPS: dict[str, str] = {
    "c29_overflow_uncatchable": "int result of * needs more than 64 bits",
    "c30_overflow_augmented": "int result of + needs more than 64 bits",
    "c31_overflow_shift": "int result of << needs more than 64 bits",
    "c32_overflow_int_of_str": "int() of '9223372036854775808' needs more than 64 bits",
    "c33_overflow_float_to_int": "int result of a float conversion needs more than 64 bits",
    "c34_overflow_negate": "int result of unary - needs more than 64 bits",
    "c35_overflow_abs": "int result of abs() needs more than 64 bits",
    "c36_overflow_pow": "int result of ** needs more than 64 bits",
    "c37_overflow_floordiv": "int result of // needs more than 64 bits",
    "c38_overflow_sum": "int result of + needs more than 64 bits",
    "c48_stop_complex_pow": "multigen: a negative float to a non-integer power is complex",
    "c49_stop_int_pow_negative": "multigen: int ** negative int gives a float",
    "c66_stop_chr_surrogate": "multigen: chr() of a surrogate has no UTF-8 encoding",
    "c212_stop_exception_text": "may differ from CPython's",
    "c213_stop_dict_changed_same_size": "a dict's keys changed during iteration",
    "c52_stop_math_floor_beyond_64_bits": "int result of a float conversion needs more than 64 bits",
    "c55_stop_float_sum_empty": "multigen: sum() of an empty list[float] is the int 0",
}

# examples/demo_c.py shows users what works today, so it must keep building and matching CPython.
DEMO = Path(__file__).parent.parent / "examples" / "demo_c.py"
PROBES = [*sorted(p for p in FIXTURES.glob("*.py") if p.stem not in REFUSED), DEMO]

# Known failures, keyed by fixture stem. strict=True turns a fix into an XPASS
# failure, so an entry must be deleted once its probe passes.
KNOWN_FAILURES: dict[str, str] = {}


def _params() -> list:
    return [
        pytest.param(
            program,
            marks=[pytest.mark.xfail(strict=True, reason=KNOWN_FAILURES[program.stem])]
            if program.stem in KNOWN_FAILURES
            else [],
            id=program.stem,
        )
        for program in PROBES
    ]


def _check_probe(
    program: Path, tmp_path: Path, compiler_flags: list[str] | None = None, env: dict[str, str] | None = None
) -> subprocess.CompletedProcess[str]:
    """Build and run a probe; its stdout must equal CPython's, and both must agree on success."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    # Each run gets its own empty directory, so files a probe writes neither litter the repo nor leak between runs.
    py_dir, c_dir = tmp_path / "py", tmp_path / "c"
    py_dir.mkdir()
    c_dir.mkdir()
    expected = subprocess.run([sys.executable, str(program)], capture_output=True, text=True, timeout=30, cwd=py_dir)

    config = PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT, compiler_flags=compiler_flags)
    result = MultiGenPipeline(config=config).convert(program, output_path=tmp_path)
    assert result.success, result.errors
    executable = Path(result.executable_path or "")
    assert executable.is_file(), f"no executable at {executable}"

    # C1 hangs, so the timeout is short and expiry is a failure. Sanitized builds run several times slower.
    timeout = 30 if compiler_flags else 5
    try:
        proc = subprocess.run([str(executable)], capture_output=True, text=True, timeout=timeout, cwd=c_dir, env=env)
    except subprocess.TimeoutExpired:
        pytest.fail("executable timed out")
    if program.stem in STOPS:
        assert expected.returncode == 0, expected.stderr
        assert proc.stdout == "".join(expected.stdout.splitlines(keepends=True)[:-1]), proc.stderr
        assert proc.returncode == 1
        assert proc.stderr.startswith(("OverflowError: ", "multigen: ")), proc.stderr
        assert STOPS[program.stem] in proc.stderr, proc.stderr
        return proc
    assert proc.stdout == expected.stdout, proc.stderr
    assert (proc.returncode == 0) == (expected.returncode == 0), proc.stderr
    return proc


@pytest.mark.slow
@pytest.mark.parametrize("program", _params())
def test_c_probe_matches_cpython(program: Path, tmp_path: Path) -> None:
    """Compiled stdout must equal CPython's, and both must agree on success."""
    _check_probe(program, tmp_path)


# Programs that depend on evaluation order. MULTIGEN_RIGHT_TO_LEFT=1 checks every probe instead.
ORDERED = {
    "c102_mutated_params",
    "c198_string_temporaries_in_order",
    "c199_evaluation_order",
    "c205_list_methods",
    "c206_dict_methods",
    "c61_loop_else",
    "c69_module_constants",
    "c82_classes",
    "c83_lists",
}


@pytest.mark.slow
@pytest.mark.parametrize(
    "program",
    [p for p in PROBES if p.stem in ORDERED or os.environ.get("MULTIGEN_RIGHT_TO_LEFT")],
    ids=lambda p: p.stem,
)
def test_c_probe_ignores_argument_order(program: Path, tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """A probe matches CPython even when the compiler runs call arguments right to left."""
    build = CBuilder.compile_direct

    def build_right_to_left(self: CBuilder, source_file: str, output_dir: str, **kwargs: object) -> bool:
        source = Path(source_file)
        source.write_text(right_to_left(source.read_text()))
        return build(self, source_file, output_dir, **kwargs)

    monkeypatch.setattr(CBuilder, "compile_direct", build_right_to_left)
    _check_probe(program, tmp_path)


# Criterion 6 of docs/dev/c-exit-criteria.md. Opt-in (`make test-c-sanitize`): it rebuilds every probe.
SANITIZE_FLAGS = ["-fsanitize=address,undefined", "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-g", "-O1"]


@pytest.mark.slow
@pytest.mark.skipif(not os.environ.get("MULTIGEN_SANITIZE"), reason="set MULTIGEN_SANITIZE=1")
@pytest.mark.parametrize("program", _params())
def test_c_probe_is_sanitizer_clean(program: Path, tmp_path: Path) -> None:
    """Built with ASan and UBSan, a probe still matches CPython and reports nothing."""
    # Objects that several holders share are not freed (docs/dev/c-exit-criteria.md), so leak detection stays off.
    env = {**os.environ, "ASAN_OPTIONS": "detect_leaks=0", "UBSAN_OPTIONS": "print_stacktrace=1"}
    proc = _check_probe(program, tmp_path, SANITIZE_FLAGS, env)
    assert "runtime error:" not in proc.stderr, proc.stderr
    assert "Sanitizer" not in proc.stderr, proc.stderr


@pytest.mark.parametrize("name", sorted(REFUSED))
def test_c_probe_is_refused(name: str, tmp_path: Path) -> None:
    """The pipeline refuses constructs the C backend would mistranslate."""
    result = MultiGenPipeline(config=PipelineConfig(target_language="c", build_mode=BuildMode.NONE)).convert(
        FIXTURES / f"{name}.py", output_path=tmp_path
    )
    assert not result.success
    assert any(REFUSED[name] in error for error in result.errors), result.errors


@pytest.mark.parametrize("name", sorted(REFUSED))
def test_c_probe_is_reported_by_check(name: str) -> None:
    """`multigen check --profile c` reports each refusal before generation runs (criterion 1)."""
    from multigen.backends.c.check import conversion_refusal
    from multigen.frontend.static_profile import get_profile
    from multigen.frontend.static_validation import StaticValidator

    path = FIXTURES / f"{name}.py"
    report = StaticValidator(get_profile("c")).validate_file(str(path))
    diagnostics = report.diagnostics if not report.is_valid else [conversion_refusal(path.read_text())]
    errors = [d for d in diagnostics if d is not None and d.is_error]
    assert any(REFUSED[name] in d.message for d in errors), [d.message for d in errors]
    assert all(d.span is not None for d in errors), "each refusal names its line"
