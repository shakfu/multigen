"""Criterion 6 of docs/dev/c-exit-criteria.md: C memory does not grow with loop iterations."""

import subprocess
import sys
from pathlib import Path

import pytest

from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

# String temporaries: f-strings (nested, with int and str fields), concatenation, str(), fresh-str returns.
TEMPORARIES = """
def tag(k: int) -> str:
    return "k" + str(k)


def main() -> None:
    total: int = 0
    for i in range(1, ITERATIONS):
        print(f"item {i} {f'{i * 2}x'} {tag(i)}", "a" + str(i), str(i) + tag(i))
        total += len(f"{i}-{tag(i)}" + "!")
    print(total)


if __name__ == "__main__":
    main()
"""

# The child's peak RSS, in the platform's unit (bytes on macOS, KiB on Linux); only ratios are compared.
PEAK = (
    "import resource, subprocess, sys; "
    "subprocess.run([sys.argv[1]], stdout=subprocess.DEVNULL, check=True); "
    "print(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss)"
)


def _peak(source: str, iterations: int, tmp_path: Path) -> int:
    program = tmp_path / f"loop_{iterations}.py"
    program.write_text(source.replace("ITERATIONS", str(iterations)))
    out = tmp_path / str(iterations)
    config = PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT)
    result = MultiGenPipeline(config=config).convert(program, output_path=out)
    assert result.success, result.errors
    proc = subprocess.run(
        [sys.executable, "-c", PEAK, str(result.executable_path)], capture_output=True, text=True, timeout=60
    )
    assert proc.returncode == 0, proc.stderr
    return int(proc.stdout)


@pytest.mark.slow
@pytest.mark.skipif(sys.platform == "win32", reason="needs the resource module")
def test_string_temporaries_do_not_grow(tmp_path: Path) -> None:
    """Twenty times the iterations keeps the peak within 1.5 times; leaking 16 bytes each would not."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    small, large = _peak(TEMPORARIES, 20_000, tmp_path), _peak(TEMPORARIES, 400_000, tmp_path)
    assert large < small * 1.5, (small, large)
