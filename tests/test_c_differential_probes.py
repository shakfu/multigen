"""C backend differential probes from REVIEW_C.md.

Each fixture in fixtures/differential_c is a small program for one finding,
named by its finding ID. CPython is the oracle. Programs go through the full
pipeline. A program listed in REFUSED must be refused with the given message;
every other program must build and match CPython.
"""

import subprocess
import sys
from pathlib import Path

import pytest

from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

FIXTURES = Path(__file__).parent / "fixtures" / "differential_c"

# Constructs the C backend cannot translate faithfully, keyed by fixture stem.
# The value is a substring of the expected error.
REFUSED: dict[str, str] = {
    "c04_for_else": "for/else is not supported",
    "c04_while_else": "while/else is not supported",
    "c05_tuple_except": "Unsupported exception type",
    "c06_try_else": "try/else is not supported",
    "c07_with_non_open_manager": "with is only supported for open()",
    "c09_min_mixed_int_float": "min(1, 2.5) is not supported",
    "c12_init_return": "return in __init__ of 'Box' is not supported",
    "c13_field_assigned_two_types": "Field 'v' of 'P' is assigned both",
    "c14_set_literal_unannotated": "Non-empty set literals are only supported in an annotated assignment",
    "h01_container_in_branch": "only int, float, bool and str locals",
    "h02_reannotate_other_type": "'x' is annotated as both float and int",
    "h06_negative_step_slice": "Slice steps must be positive integer literals",
    "h11_method_mutates_list_param": "only free functions pass the change back",
    "m03_dict_float_values": "dict[str, float] is not supported",
    "p5_string_slice_step": "String slices with a step are not supported",
    "s06_bind_python_type_name": "Binding the name 'int' is not supported",
    "s08_unhandled_builtin": "Built-in chr() is not supported",
}

PROBES = sorted(p for p in FIXTURES.glob("*.py") if p.stem not in REFUSED)

# Known failures, keyed by fixture stem. strict=True turns a fix into an XPASS
# failure, so an entry must be deleted once its probe passes.
KNOWN_FAILURES: dict[str, str] = {
    "h07_dict_str_keys_iteration": "compile: unknown type name 'map_str_int_iter'",
    "h12_dict_iteration_order": "run: keys in hash order, not insertion order",
}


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


@pytest.mark.slow
@pytest.mark.parametrize("program", _params())
def test_c_probe_matches_cpython(program: Path, tmp_path: Path) -> None:
    """Compiled stdout must equal CPython's, and both must agree on success."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    # Each run gets its own empty directory, so files a probe writes neither litter the repo nor leak between runs.
    py_dir, c_dir = tmp_path / "py", tmp_path / "c"
    py_dir.mkdir()
    c_dir.mkdir()
    expected = subprocess.run([sys.executable, str(program)], capture_output=True, text=True, timeout=30, cwd=py_dir)

    result = MultiGenPipeline(config=PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT)).convert(
        program, output_path=tmp_path
    )
    assert result.success, result.errors
    executable = Path(result.executable_path or "")
    assert executable.is_file(), f"no executable at {executable}"

    # C1 hangs, so the timeout is short and expiry is a failure.
    try:
        proc = subprocess.run([str(executable)], capture_output=True, text=True, timeout=5, cwd=c_dir)
    except subprocess.TimeoutExpired:
        pytest.fail("executable timed out")
    assert proc.stdout == expected.stdout, proc.stderr
    assert (proc.returncode == 0) == (expected.returncode == 0), proc.stderr


@pytest.mark.parametrize("name", sorted(REFUSED))
def test_c_probe_is_refused(name: str, tmp_path: Path) -> None:
    """The pipeline refuses constructs the C backend would mistranslate."""
    result = MultiGenPipeline(config=PipelineConfig(target_language="c", build_mode=BuildMode.NONE)).convert(
        FIXTURES / f"{name}.py", output_path=tmp_path
    )
    assert not result.success
    assert any(REFUSED[name] in error for error in result.errors), result.errors
