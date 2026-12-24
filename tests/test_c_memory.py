"""Criterion 6 of docs/dev/c-exit-criteria.md: C memory does not grow with loop iterations."""

import subprocess
import sys
from pathlib import Path

import pytest

from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

# String temporaries: f-strings (nested, with int and str fields), concatenation, str(), str-returning calls.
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

# str locals, rebinding, fields, parameters, loop targets, slices, and an exception that leaves a function.
STRINGS = """
class Tag:
    def __init__(self, text: str) -> None:
        self.text: str = text


def shout(s: str) -> str:
    s = s.upper()
    s += "!"
    return s


def check(s: str) -> int:
    longer: str = s + "x"
    if len(longer) > 3:
        raise ValueError(longer)
    return len(longer)


def main() -> None:
    total: int = 0
    tag: Tag = Tag("start")
    last: str = ""
    for i in range(1, ITERATIONS):
        name: str = f"item {i}"
        name = name + "?"
        last = name[1:4]
        tag.text = shout(name)
        for ch in last:
            total += ord(ch)
        try:
            total += check(name)
        except ValueError:
            total += 1
    print(total, last, tag.text)


if __name__ == "__main__":
    main()
"""

CONTAINERS = """
def evens(n: int) -> list[int]:
    found: list[int] = []
    for i in range(n):
        if i % 2 == 0:
            found.append(i)
    return found


def table(n: int) -> list[list[int]]:
    rows: list[list[int]] = []
    for i in range(n):
        row: list[int] = [i, i]
        rows.append(row)
    return rows


def fail(n: int) -> int:
    xs: list[int] = evens(n)
    return xs[n]


def main() -> None:
    total: int = 0
    latest: list[int] = []
    for i in range(1, ITERATIONS):
        latest = evens(i % 9) + latest[:2]
        words: list[str] = f"a b {i} a_word_longer_than_the_inline_buffer_of_cstr".split()
        counts: dict[str, int] = {}
        for w in words:
            counts[w] = counts.get(w, 0) + 1
        squares: dict[int, int] = {x: x * x for x in range(4)}
        seen: set[int] = {i, i}
        rows = table(3)
        row = rows[1]
        total += len(counts) + squares[3] + len(seen) + len(rows) + row[0] + sum(evens(5)) + len(sorted(words))
        try:
            total += fail(4)
        except IndexError:
            total += 1
    print(total, latest)


if __name__ == "__main__":
    main()
"""

INSTANCES = """
class Point:
    def __init__(self, x: int) -> None:
        if x < 0:
            raise ValueError("negative")
        self.x: int = x

    def plus(self, other: "Point") -> "Point":
        return Point(self.x + other.x)


class Log:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.lines: list[str] = []
        self.at: Point = Point(1)

    def add(self, n: int) -> None:
        self.lines.append(f"{self.name} {n}")


def build(n: int) -> list[Point]:
    points: list[Point] = []
    for i in range(n):
        p: Point = Point(i)
        points.append(p)
    return points


def main() -> None:
    total: int = 0
    here: Point = Point(0)
    for i in range(1, ITERATIONS):
        here = here.plus(Point(i % 3))
        log = Log("log" + str(i))
        log.add(i)
        for p in build(3):
            total += p.x
        try:
            total += Point(1 - i % 3).x
        except ValueError:
            total += 1
        total += len(log.lines) + log.at.x
    print(total, here.x)


if __name__ == "__main__":
    main()
"""

METHODS = """
def main() -> None:
    total: int = 0
    queue: list[str] = ["a string longer than the inline buffer"]
    ages: dict[str, int] = {}
    seen: dict[int, int] = {}
    for i in range(1, ITERATIONS):
        queue.insert(0, f"another string longer than the buffer {i}")
        name = queue.pop()
        queue.append(name)
        queue.append("x")
        del queue[-1]
        queue.remove(name)
        ages.setdefault(name, i)
        total += len(name) + ages.pop(name) % 2 + len(sorted(queue, reverse=True))
        seen[i] = i
        del seen[i]
        if queue == name.split():
            total += 1
        try:
            total += ages[name]
        except KeyError as e:
            total += len(str(e))
    print(total, queue, len(ages), len(seen))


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
@pytest.mark.parametrize(
    "source",
    [TEMPORARIES, STRINGS, CONTAINERS, INSTANCES, METHODS],
    ids=["temporaries", "strings", "containers", "instances", "methods"],
)
def test_memory_does_not_grow(source: str, tmp_path: Path) -> None:
    """Twenty times the iterations keeps the peak within 1.5 times; leaking 16 bytes each would not."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    small, large = _peak(source, 20_000, tmp_path), _peak(source, 400_000, tmp_path)
    assert large < small * 1.5, (small, large)
