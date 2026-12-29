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
    nested: dict[int, dict[str, set[int]]] = {}
    caches: list[Cache] = []
    rows: list[dict[str, int]] = []
    total: int = 0
    for i in range(1, ITERATIONS):
        total += cache.put(i)
        names[i % 3] = ["a string longer than the inline buffer " + str(i)]
        grid[i % 2] = [i, grid[0][0]]
        grid.append([i])
        del grid[2]
        nested[i % 3] = {"a": {i}}
        nested[i % 3].setdefault("b" + str(i % 2), set()).add(i)
        caches.append(cache)
        fresh = Cache()
        caches.append(fresh)
        caches.remove(fresh)
        caches.remove(cache)
        rows.append({"i": i})
        rows.remove({"i": i})
        total += 1 if nested == {i % 3: {"a": {i}}} else 0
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

# A doubly linked list whose links are None at the ends, and calls that raise on None.
OPTIONAL = """
class Best:
    def __init__(self) -> None:
        self.name: str | None = None
        self.score: int | None = None
        self.seen: list[int] | None = None


def shorter(s: str) -> str | None:
    return s[1:] if len(s) > 3 else None


def step(best: Best, i: int, names: dict[int, str]) -> None:
    name = shorter("name" + str(i % 50))
    best.name = name
    best.score = i if best.score is None else None
    best.seen = [i, i + 1] if i % 2 == 0 else None
    found = names.get(i % 3)
    xs: list[str | None] = [name, found, None]
    xs[0] = None
    if found is not None and len(xs) == 9:
        print(found)


def main() -> None:
    best: Best = Best()
    names: dict[int, str] = {1: "one"}
    for i in range(ITERATIONS):
        step(best, i, names)
    print(best.score is None)


if __name__ == "__main__":
    main()
"""

# Tuples in lists, as dict keys and set elements, and lists of tuples in a dict.
TUPLES = """
def ends(xs: list[int]) -> tuple[int, str]:
    return xs[0], "n" + str(xs[-1])


def step(i: int) -> int:
    pairs = [ends([i, i + 1]), (i, "x")]
    n, name = pairs[0]
    seen: set[tuple[int, str]] = {(n, name), (i, name)}
    seen.discard((i, "x"))
    at: dict[tuple[int, str], int] = {(n, name): 1}
    at[(n, name)] += 1
    links: dict[str, list[tuple[str, int]]] = {name: [("a", 1)]}
    links[name].append((name, n))
    for a, b in sorted(links[name]):
        n += b
    return n + at.pop((i, name)) + len(seen)


def main() -> None:
    total = 0
    for i in range(ITERATIONS):
        total += step(i)
    print(total > 0)


if __name__ == "__main__":
    main()
"""

# Sets that operators and methods make or change in place, copies, reversed lists and chosen strings.
COMBINED = """
class Seen:
    def __init__(self) -> None:
        self.names: set[str] = {"first name seen by the program", "b"}


def step(seen: Seen, i: int) -> int:
    word: str = "a name longer than twenty-two bytes " + str(i % 7)
    old = seen.names.copy()
    seen.names |= {word, "b"}
    both = (old | {word}) & seen.names
    seen.names ^= {word}
    seen.names &= both - {"c"}
    seen.names -= {word}
    seen.names.update([word, "b"], old)
    pairs = {(i, word)} | {(1, "x")}
    pairs -= {(1, "x")}
    row = [word, "b", max(word, "z")].copy()
    total = len(pairs ^ {(2, "y")}) + len(min(row)) + len(max(both))
    for name in reversed(row):
        total += len(name)
    for letter in reversed(word):
        total += letter == "a"
    return total + len("".join(reversed(word))) + len({word: row}.copy()) + int(both <= old)


def main() -> None:
    total: int = 0
    seen = Seen()
    for i in range(ITERATIONS):
        total += step(seen, i)
    print(total)


if __name__ == "__main__":
    main()
"""

HIERARCHY = """
class Item:
    def __init__(self, name: str) -> None:
        self.name = name
        self.parts: list[Item] = []
        self.owner: Item | None = None

    def add(self, part: "Item") -> None:
        part.owner = self
        self.parts.append(part)

    def cost(self) -> int:
        return len(self.name)

    def __str__(self) -> str:
        return "item " + self.name


class Box(Item):
    def __init__(self, name: str, tags: list[str]) -> None:
        super().__init__(name + " in a box with a long enough name")
        self.tags = tags

    def cost(self) -> int:
        return super().cost() + sum([part.cost() for part in self.parts])

    def __str__(self) -> str:
        return "box of " + super().__str__() + self.tags[0]


class Bad(Item):
    def __init__(self, name: str) -> None:
        super().__init__(name + " that is never finished")
        raise ValueError(name)


def make(i: int) -> Item:
    if i % 3 == 0:
        return Item("a" + str(i % 10))
    return Box("b", ["tag" + str(i % 10)])


def step(i: int) -> int:
    box: Item = Box("outer", ["t"])
    box.add(make(i))
    box.add(Box("inner", ["u"]) if i % 2 == 0 else Item("plain"))
    total = box.cost() + len(str(box)) + len(f"{make(i)}")
    for part in box.parts:
        if isinstance(part, Box):
            total += len(part.tags[0])
    try:
        box.add(Bad("x"))
    except ValueError as e:
        total += len(str(e))
    return total


def main() -> None:
    total: int = 0
    for i in range(ITERATIONS):
        total += step(i)
    print(total)


if __name__ == "__main__":
    main()
"""

MEMBERS = """
class Failure(Exception):
    def __init__(self, name: str, tags: list[str]) -> None:
        super().__init__("failed: " + name)
        self.name = name
        self.tags = tags


class Item:
    made: int = 0
    recent: list[str] = []
    last: "Item | None" = None
    kind = "a kind with a name that needs the heap"

    def __init__(self, name: str) -> None:
        self._name = name
        Item.made += 1
        Item.last = self
        Item.recent.append(name)
        if len(Item.recent) > 5:
            Item.recent = Item.recent[3:]

    @property
    def name(self) -> str:
        return self._name + self.kind

    @name.setter
    def name(self, text: str) -> None:
        self._name = text

    @classmethod
    def make(cls, i: int) -> "Item":
        return cls("item " + str(i % 10))

    def check(self, i: int) -> int:
        if i % 2 == 0:
            raise Failure(self.name, [self.name, "x"])
        return len(self.name)


class Special(Item):
    kind = "special"


def step(i: int) -> int:
    item = Item.make(i) if i % 3 else Special.make(i)
    item.name = item.name + "!"
    try:
        return item.check(i)
    except Failure as e:
        return len(e.name) + len(e.tags) + len(str(e))


def main() -> None:
    total: int = 0
    for i in range(ITERATIONS):
        total += step(i)
    print(total, Item.made, len(Item.recent))


if __name__ == "__main__":
    main()
"""

# Module variables that are replaced, finally blocks left in each way, and the str methods.
CLEANUP = """
from __future__ import annotations

recent: list[str] = []
names: dict[str, str] = {}
label: str = ""


class Node:
    def __init__(self, name: str, after: Node | None) -> None:
        self.name = name
        self.after = after


head: Node | None = None


def visit(i: int) -> str:
    global recent, label, head
    text = "a name that needs the heap " + str(i % 7)
    for k in range(4):
        try:
            if i % 4 == k:
                continue
            if i % 5 == 0:
                raise ValueError(text)
            if i % 5 == 1:
                return text.title()
        except ValueError as e:
            label = str(e).center(60, "*")
            if k == 2:
                break
        finally:
            recent = recent[-3:] + [text]
            head = Node(label, None if i % 3 else head)
            names[text] = label
    return text * 2


def parse(i: int) -> float:
    try:
        return float("1." + str(i) + ("x" if i % 2 else ""))
    except ValueError as e:
        key, _, rest = str(e).rpartition(":")
        return float(len(key.split(None, 2)) + len(rest.rjust(40)) + len("-".join(rest.splitlines())))


def main() -> None:
    total: float = 0.0
    for i in range(ITERATIONS):
        total += float(len(visit(i))) + parse(i)
    print(total > 1.0, len(recent), len(names))


if __name__ == "__main__":
    main()
"""

# Enum members as keys and defaults, constructors with a try, and a loop that is itself a statement of the module.
CHANGES = """
class Item:
    def __init__(self, n: int) -> None:
        self.text = "item number " + str(n)


def words_of(n: int) -> dict[str, str]:
    return {"first": "a word that needs the heap " + str(n)}


def labels(name: str, **words: str) -> dict[str, str]:
    words["size"] = name + str(len(words))
    return words


def step(n: int) -> int:
    table: dict[str, Item] = {"a": Item(n), "b": Item(n + 1)}
    table |= {"b": Item(n), "c": Item(n)}
    both = table | {"d": Item(n)}
    key, item = both.popitem()
    pair = table.popitem()
    items = [Item(n), item, pair[1], Item(n)]
    items *= 3
    del items[1::2]
    del items[:2]
    words = [key + " needs the heap", item.text]
    words *= 2
    del words[1:3]
    rows = [[n], [n, n]]
    rows *= 2
    del rows[1:]
    best = max([w + "!" for w in words], key=len, default="none")
    made = labels("item", **words_of(n), last="z" + str(n))
    again = labels(**{**made, "name": key}, z="")
    return len(items) + len(best) + len(rows) + len({**made, "k": key}) + len(again)


def run(n: int) -> int:
    total = 0
    for i in range(n):
        total += step(i) % 7
    return total
"""

CLOSURES = """
from typing import Callable, Optional


class Button:
    def __init__(self, name: str) -> None:
        self.name = name + " that needs the heap"
        self.count = 0
        self.hooks: list[Callable[[int], int]] = []
        self.last: Optional[Callable[[], str]] = None

    def press(self, n: int) -> int:
        self.count += n
        return self.count

    def arm(self) -> None:
        def hook(n: int) -> int:
            self.count += n
            return len(self.hooks)

        self.hooks.append(hook)
        self.hooks.append(self.press)
        self.hooks.append(lambda n: self.count * n)
        self.last = lambda: self.name


def make(start: int) -> tuple[Callable[[int], None], Callable[[], list[str]]]:
    seen: list[str] = []
    total = start

    def put(n: int) -> None:
        nonlocal total, seen
        total += n
        seen = seen + ["a text that needs the heap " + str(total)]

    return put, lambda: seen


def fail(n: int, f: Callable[[int], int]) -> int:
    if n % 3 == 0:
        raise ValueError("a failure that needs the heap " + str(f(n)))
    return f(n)


def main() -> None:
    total: int = 0
    table: dict[str, Callable[[int], int]] = {}
    for i in range(1, ITERATIONS):
        button = Button("b" + str(i % 7))
        button.arm()
        for h in button.hooks:
            total += h(i % 5) % 3
        table["k" + str(i % 3)] = button.hooks[i % 3]
        if i % 4 == 0:
            button.hooks.remove(button.press)
        if button.last is not None:
            total += len(button.last())
        put, get = make(i)
        put(1)
        put(2)
        total += len(get())
        try:
            total += fail(i, lambda n: n + total % 2) % 2
        except ValueError as e:
            total += len(str(e)) % 2
    print(total > 0, len(table))


if __name__ == "__main__":
    main()
"""

MODULE = """
import sys
from enum import Enum, IntEnum, StrEnum


class Kind(Enum):
    NUM = "number"
    WORD = "word"


class Tone(StrEnum):
    LOW = "a low tone that needs the heap"
    TOP = "a top tone that needs the heap"


class Rank(IntEnum):
    ONE = 1
    TWO = 2


def leave(n: int) -> str:
    try:
        if n % 5 == 0:
            sys.exit("the text of exit " + str(n))
        return f"{Rank(n % 2 + 1)}" + max([Tone.LOW, Tone.TOP]).upper()
    except SystemExit as e:
        return str(e)


class Token:
    def __init__(self, text: str, kind: Kind = Kind.WORD) -> None:
        self.text = text + " that needs the heap"
        self.kind = kind
        self.notes: list[str] = []
        try:
            self.number = int(text)
            self.kind = Kind.NUM
            if self.number % 3 == 0:
                raise RuntimeError("three divides " + text)
        except ValueError as e:
            self.number = -1
            self.notes.append(str(e))
        finally:
            self.notes.append(self.kind.value)


counts: dict[Kind, int] = {}
last: Token | None = None
failed = 0
for i in range(ITERATIONS):
    text = str(i) if i % 2 else "w" + str(i)
    try:
        token = Token(text)
    except RuntimeError as e:
        failed += len(str(e)) // 10
        continue
    counts[token.kind] = counts.get(token.kind, 0) + 1
    pair = (token.kind, i % 4)
    if pair in {(Kind.NUM, 1), (Kind(token.kind.value), 2)}:
        last = token
    shown = f"{token.kind} {[k for k in Kind if k is not token.kind]}" + leave(i)


def report() -> None:
    print(counts, failed > 0, last is not None)


report()
print(shown)
"""

# Containers and instances used where a call or literal makes them, without a name.
UNNAMED = """
class Box:
    def __init__(self, i: int) -> None:
        self.names: list[str] = ["n" + str(i), "m" + str(i)]

    def fresh(self) -> list[str]:
        return self.names[0:]


def boxes(i: int) -> list[Box]:
    return [Box(i), Box(i + 1)]


def table(i: int) -> dict[str, list[int]]:
    return {"k" + str(i): [i, i + 1], "z": [i]}


def step(i: int) -> int:
    word: str = sorted(boxes(i)[1].fresh())[0]
    row: list[int] = table(i)["z"]
    kept: Box = boxes(i).pop()
    kept.fresh().append(word + "!")
    boxes(i)[0].names[1] += word
    table(i)["z"][0] += len(word.split("m")[1])
    table(i).update({word: [1]})
    try:
        row.append(table(i)[word][0])
    except KeyError:
        row.append([len(kept.names[0]), i][0])
    for key, held in table(i).items():
        row.append(len(key) + held[0:1][0])
    return sum(row)


def main() -> None:
    total = 0
    for i in range(ITERATIONS):
        total += step(i)
    print(total > 0)


if __name__ == "__main__":
    main()
"""

LINKED = """
class Node:
    def __init__(self, v: int, prev: "Node | None" = None) -> None:
        self.v: int = v
        self.prev: Node | None = prev
        self.next: Node | None = None


def build(n: int) -> Node:
    head: Node = Node(0)
    last: Node = head
    for i in range(1, n):
        last.next = Node(i, last)
        last = last.next
    return head


def past_end(head: Node) -> int:
    n: Node | None = head
    while True:
        n = n.next
    return n.v


def main() -> None:
    total: int = 0
    for i in range(1, ITERATIONS):
        head: Node = build(4)
        try:
            total += past_end(head)
        except Exception:
            total += 1
    print(total)


if __name__ == "__main__":
    main()
"""

# Containers, str and instances in NamedTuples, which are replaced, stored in containers, and part of a cycle.
SLICES = """
def main() -> None:
    t: int = 0
    xs: list[int] = [1, 2, 3, 4]
    ss: list[str] = ["a", "b"]
    rows: list[list[int]] = [[1], [2]]
    for i in range(ITERATIONS):
        xs[1:3] = [i, i + 1]
        ss[:1] = ["some text that is on the heap " + str(i)]
        rows[-1:] = [[i, i]]
        try:
            xs[::2] = [i]
        except ValueError:
            t += 1
        t += max(*xs)
    print(t > 0, len(xs), len(ss), len(rows))


if __name__ == "__main__":
    main()
"""

NAMED_TUPLES = """
from typing import NamedTuple


class Node:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.row: Row | None = None


class Row(NamedTuple):
    name: str
    items: list[int]
    node: Node
    size: int = 1


def make(i: int) -> Row:
    return Row(f"row {i}", [i, i + 1], Node(i))


def main() -> None:
    total: int = 0
    rows: list[Row] = []
    by_name: dict[str, Row] = {}
    for i in range(1, ITERATIONS):
        row = make(i)
        row.node.row = row
        row = row._replace(size=i)
        name, items, node, _ = row
        rows.append(row)
        by_name[name[:5]] = row
        if len(rows) > 10:
            total += rows.pop().items[0] + len(rows.pop(0).name)
        total += len(items) + node.v % 7 + make(i)._replace(name="b" + name).size + (row == rows[-1])
    print(total, len(by_name))


if __name__ == "__main__":
    main()
"""

TEXTS = """
class Held:
    def __init__(self) -> None:
        self.text: str = ""

    def add(self, s: str) -> None:
        self.text += s


def main() -> None:
    t: int = 0
    s: str = "start"
    held: Held = Held()
    for i in range(ITERATIONS):
        s += "a text of some length "
        s += s[-3:]
        held.add(s[1])
        t += len(s) + len(held.text)
        if len(s) > 200:
            s = s[:5]
            held.text = "\u00e9" + s
        try:
            t += len(s[i % 300])
        except IndexError:
            t += 1
    print(t > 0, len(s) < 300)


if __name__ == "__main__":
    main()
"""


HEAPS = """
import heapq


def shown(size: float) -> str:
    return f"{size:.1f}"


def main() -> None:
    t: int = 0
    heap: list[tuple[int, str]] = []
    for i in range(ITERATIONS):
        heapq.heappush(heap, (i * 7919 % 1000, "a text that is on the heap " + str(i)))
        if len(heap) > 20:
            t += len(heapq.heappop(heap)[1])
            t += len(heapq.heapreplace(heap, (i % 10, str(i)))[1])
            t += len(heapq.heappushpop(heap, (i % 13, str(i)))[1])
        t += len(heapq.nsmallest(2, heap)) + len(shown(i % 100))
    print(t > 0, len(heap))


if __name__ == "__main__":
    main()
"""


RECURSION = """
class Deep:
    def __init__(self, name: str) -> None:
        self.name = name

    def down(self, texts: list[str], n: int) -> int:
        inner = Deep(self.name + "x")
        try:
            return inner.down([*texts[-3:], inner.name[-20:]], n + 1) + len(inner.name)
        except ValueError:
            return 0


def main() -> None:
    caught = 0
    for i in range(ITERATIONS // 100):
        try:
            print(Deep("a").down([], i))
        except RecursionError:
            caught += 1
    print(caught)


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
    [
        TEMPORARIES,
        STRINGS,
        CONTAINERS,
        INSTANCES,
        METHODS,
        DICTS,
        SHARED,
        REMOVED,
        SHARED_LISTS,
        SHARED_DICTS,
        CYCLES,
        LINKED,
        OPTIONAL,
        TUPLES,
        UNNAMED,
        COMBINED,
        HIERARCHY,
        MEMBERS,
        CLEANUP,
        MODULE,
        CLOSURES,
        CHANGES,
        NAMED_TUPLES,
        SLICES,
        TEXTS,
        HEAPS,
        RECURSION,
    ],
    ids="temporaries strings containers instances methods dicts shared removed shared_lists shared_dicts cycles linked optional tuples unnamed combined hierarchy members cleanup module closures changes named_tuples slices texts heaps recursion".split(),
)
def test_memory_does_not_grow(source: str, tmp_path: Path) -> None:
    """Twenty times the iterations keeps the peak within 1.5 times; leaking 16 bytes each would not."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    small, large = _peak(source, 20_000, tmp_path), _peak(source, 400_000, tmp_path)
    assert large < small * 1.5, (small, large)
