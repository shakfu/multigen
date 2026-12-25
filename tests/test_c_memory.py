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

DICTS = """
def index(words: list[str]) -> dict[str, list[str]]:
    by: dict[str, list[str]] = {}
    for w in words:
        by.setdefault(w[0], []).append(w)
    return by


def main() -> None:
    total: int = 0
    names: dict[int, str] = {}
    words: list[str] = ["a string longer than the inline buffer", "another", "third"]
    for i in range(1, ITERATIONS):
        names[i % 7] = f"a name longer than the buffer {i}"
        names[i % 7] += "!"
        total += len(names.pop(i % 7)) + len(names.get(3, "none"))
        copied: dict[str, str] = {w: w + "?" for w in words}
        copied["third"] = copied["another"]
        by: dict[str, list[str]] = index(words)
        for key, group in by.items():
            total += len(key) + len(group)
        for w in by.get("a", []):
            total += len(w)
        graph: dict[int, list[int]] = {n: [] for n in range(4)}
        graph[0].append(i)
        for n in graph[0]:
            total += n % 2
        flags: list[bool] = [n > 1 for n in range(4)]
        total += sum(flags) + len(copied)
    print(total)


if __name__ == "__main__":
    main()
"""

# Instances with several holders, in state that outlives the loop: replaced, removed, and dropped with a structure.
SHARED = """
class Item:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.name: str = "item " + str(v)
        self.kids: list["Item"] = []


class State:
    def __init__(self) -> None:
        self.recent: list[Item] = []
        self.best: Item = Item(0)
        self.by_key: dict[int, Item] = {}
        self.by_name: dict[str, Item] = {}


def handle(state: State, i: int) -> int:
    item: Item = Item(i)
    item.kids.append(Item(i + 1))
    state.recent.append(item)
    state.by_key[i % 10] = item
    state.by_name["k" + str(i % 7)] = item.kids[0]
    if item.v % 100 > state.best.v % 100:
        state.best = item
    if len(state.recent) > 5:
        state.recent.pop(0)
    if i % 10 == 3:
        del state.by_key[3]
    return state.best.kids[0].v + state.recent[0].v


def pair(i: int) -> int:
    a: Item = Item(i)
    xs: list[Item] = [a, Item(1)]
    ys: list[Item] = [x for x in xs]
    chosen: Item = xs[0] if i % 2 == 0 else ys[1]
    try:
        if i % 3 == 0:
            raise ValueError(chosen.name)
        xs.clear()
    except ValueError as e:
        print(e)
    return chosen.v + ys[0].v


def main() -> None:
    state: State = State()
    total: int = 0
    for i in range(1, ITERATIONS):
        total += handle(state, i) + pair(i)
    print(total)


if __name__ == "__main__":
    main()
"""

# Lists that replace, or are removed from, the elements of a long-lived list or dict.
REMOVED = """
class Cache:
    def __init__(self) -> None:
        self.rows: dict[str, list[int]] = {}

    def put(self, i: int) -> int:
        self.rows["k" + str(i % 5)] = [i, i + 1]
        if i % 5 == 2:
            del self.rows["k2"]
        return len(self.rows)


def main() -> None:
    cache: Cache = Cache()
    names: dict[int, list[str]] = {}
    grid: list[list[int]] = [[0], [0]]
    total: int = 0
    for i in range(1, ITERATIONS):
        total += cache.put(i)
        names[i % 3] = ["a string longer than the inline buffer " + str(i)]
        grid[i % 2] = [i, grid[0][0]]
        grid.append([i])
        del grid[2]
        if i % 100 == 0:
            names.clear()
    print(total, grid[0][0] > 0)


if __name__ == "__main__":
    main()
"""

# The child's peak RSS, in the platform's unit (bytes on macOS, KiB on Linux); only ratios are compared.
# Lists with several holders: returned arguments, rows, dict values, replaced fields, and a throw past them.
SHARED_LISTS = """
class Box:
    def __init__(self, xs: list[int]) -> None:
        self.xs: list[int] = xs

    def swap(self, xs: list[int]) -> list[int]:
        old: list[int] = self.xs
        self.xs = xs
        return old


def longer(xs: list[int], ys: list[int]) -> list[int]:
    return xs if len(xs) > len(ys) else ys


def check(rows: list[list[int]], i: int) -> int:
    last: list[int] = rows.pop()
    if i % 2 == 0:
        raise ValueError("even")
    return last[0]


def main() -> None:
    total: int = 0
    box: Box = Box([1])
    words: list[str] = ["a"]
    for i in range(1, ITERATIONS):
        xs: list[int] = [i, i + 1]
        old: list[int] = box.swap(xs)
        rows: list[list[int]] = [xs, old, longer(xs, old)]
        held: dict[str, list[int]] = {"k": rows[1]}
        held["k"] = xs
        for x in box.xs:
            box.xs = [x]
            total += len(xs)
        row: list[int] = rows[2]
        rows[0] = row + xs[:1]
        names: list[str] = words
        words = ["a long enough text to be on the heap" + str(i)]
        words.append(names[0][:20])
        try:
            total += check(rows, i)
        except ValueError:
            total += len(rows) + len(held["k"])
    print(total % 1000, len(words))


if __name__ == "__main__":
    main()
"""

SHARED_DICTS = """
class Box:
    def __init__(self, d: dict[str, int], s: set[str], m: dict[int, str]) -> None:
        self.d: dict[str, int] = d
        self.s: set[str] = s
        self.m: dict[int, str] = m

    def swap(self, d: dict[str, int]) -> dict[str, int]:
        old: dict[str, int] = self.d
        self.d = d
        return old


def wider(a: set[str], b: set[str]) -> set[str]:
    return a if len(a) > len(b) else b


def check(d: dict[str, int], i: int) -> int:
    local: dict[int, int] = {i: 1}
    seen: set[int] = {i}
    if i % 2 == 0:
        raise ValueError("even")
    return len(local) + len(seen) + d["i"]


def main() -> None:
    total: int = 0
    box: Box = Box({}, set(), {})
    for i in range(1, ITERATIONS):
        d: dict[str, int] = {"i": i, "a key long enough to be on the heap": 1}
        old: dict[str, int] = box.swap(d)
        same: dict[str, int] = d
        same["more"] = len(old)
        words: set[str] = {"a word long enough to be on the heap" + str(i)}
        box.s = wider(words, box.s)
        box.m = {k: "text long enough to be on the heap" + str(k) for k in range(2)}
        texts: dict[int, str] = box.m
        for k, text in texts.items():
            box.m = {}
            texts = box.m
            total += len(text) + k
        try:
            total += check(same, i)
        except ValueError:
            total += len(box.d) + len(box.s) + len(texts)
    print(total % 1000)


if __name__ == "__main__":
    main()
"""

# Cycles through a field, a list and both kinds of dict: in long-lived state, in a function, and left by a throw.
CYCLES = """
class Node:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.name: str = "a name longer than the inline buffer " + str(v)
        self.parent: "Node" = self
        self.kids: list["Node"] = []
        self.by_id: dict[int, "Node"] = {}
        self.by_name: dict[str, "Node"] = {}
        self.owner: list["Team"] = []


class Team:
    def __init__(self, lead: Node) -> None:
        self.lead: Node = lead


class State:
    def __init__(self) -> None:
        self.live: dict[int, Node] = {}


def handle(state: State, i: int) -> int:
    root: Node = Node(i)
    kid: Node = Node(i + 1)
    kid.parent = root
    if i % 4 == 0:
        root.kids.append(kid)
    elif i % 4 == 1:
        root.by_id[i] = kid
    elif i % 4 == 2:
        root.by_name["k"] = kid
    else:
        root.owner.append(Team(root))
    state.live[i % 10] = root
    if i % 3 == 0:
        raise ValueError("left")
    return kid.parent.v


def main() -> None:
    state: State = State()
    total: int = 0
    for i in range(1, ITERATIONS):
        try:
            total += handle(state, i)
        except ValueError:
            total += 1
    print(total, len(state.live))


if __name__ == "__main__":
    main()
"""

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
    [TEMPORARIES, STRINGS, CONTAINERS, INSTANCES, METHODS, DICTS, SHARED, REMOVED, SHARED_LISTS, SHARED_DICTS, CYCLES],
    ids="temporaries strings containers instances methods dicts shared removed shared_lists shared_dicts cycles".split(),
)
def test_memory_does_not_grow(source: str, tmp_path: Path) -> None:
    """Twenty times the iterations keeps the peak within 1.5 times; leaking 16 bytes each would not."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    small, large = _peak(source, 20_000, tmp_path), _peak(source, 400_000, tmp_path)
    assert large < small * 1.5, (small, large)
