"""A tour of what multigen compiles to C today. Run it with `make demo`.

Each section is one function. When the C backend gains a feature, add it to the
section it belongs to, or add a section and call it from main(). The output must
be deterministic: tests/test_c_differential_probes.py compares it with CPython's.
"""

import math
import os
import sys
from abc import ABC, abstractmethod
from dataclasses import dataclass, field
from enum import Enum, IntEnum, StrEnum, auto
from typing import NamedTuple, NoReturn

VERSION: str = "C backend"
LIMIT: int = 10 * 3 + 2


def section(title: str) -> None:
    print()
    print("==", title, "==")


# Numbers


def fibonacci(n: int) -> int:
    if n < 2:
        return n
    return fibonacci(n - 1) + fibonacci(n - 2)


def numbers() -> None:
    section("numbers")
    print("fibonacci(20) =", fibonacci(20), "limit =", LIMIT)
    print("floor division and modulo:", -7 // 2, -7 % 3, 7.5 // 2.0)
    print("64-bit ints:", 2**62, 1 << 40, 0xFF & ~0x0F)
    print("float repr:", 0.1 + 0.2, 1e16, 10 / 4)
    print("math:", math.sqrt(2.0), math.floor(-2.5), math.gcd(84, 36))
    print("assignment in an expression:", (n := fibonacci(6)) * 2, n)
    print("two loops in a comprehension:", [(a, b) for a in range(3) for b in range(a)])
    print("chained comparisons:", 0 < fibonacci(5) < 10, 1 <= LIMIT <= 5)
    print("builtins:", abs(-3), min(4, 2, 8), max(1.5, 2.5), round(2.5), ord("A"), chr(233))


# Strings


def strings() -> None:
    section("strings")
    text: str = "  Hello, W\u00f6rld  "
    word: str = text.strip()
    print(word.upper(), word.lower(), len(word))
    print(word[0], word[-1], word[7:], word[::-1])
    print(word.replace("l", "L"), word.find("W"), "ell" in word)
    print(", ".join("one two three".split()))
    ratio: float = 0.256
    print(f"[{word:>16}] [{LIMIT:05d}] [{LIMIT:x}] [{ratio:.1%}] [{ratio:8.2f}]")


# Text


def table(rows: list[tuple[str, float]]) -> None:
    width = max(len(name) for name, _ in rows)
    print("-" * (width + 8))
    for name, value in rows:
        print(name.title().ljust(width) + "|" + str(value).rjust(7))


def text_methods() -> None:
    section("text")
    rows: list[tuple[str, float]] = []
    for line in "apples = 1.5\npears = 20\n# note\nfigs = many".splitlines():
        name, found, value = line.partition(" = ")
        try:
            if found:
                rows.append((name, float(value)))
        except ValueError as e:
            print(e)
    table(rows)
    print("42".zfill(5), "ab1".isalnum(), "x=1=2".rsplit("=", 1), "".join(c for c in "a1b2" if c.isdigit()))


# Module variables

calls: int = 0
PRIMES = [2, 3, 5]
cache: dict[int, int] = {}
powers: dict[str, int] = {}
for exponent in range(4):
    powers[f"2^{exponent}"] = 2**exponent


def cached_square(n: int) -> int:
    global calls
    calls += 1
    if n not in cache:
        cache[n] = n * n
    return cache[n]


def module_variables() -> None:
    section("module variables")
    print(cached_square(12), cached_square(12), calls, cache, PRIMES)
    print(powers)


# Control flow


def first_factor(n: int) -> int:
    for d in range(2, n):
        if n % d == 0:
            break
    else:
        return n
    return d


def control_flow() -> None:
    section("control flow")
    for n in range(91, 98, 2):
        kind: str = "prime" if first_factor(n) == n else "composite"
        print(n, kind, end="; " if n < 97 else "\n")
    steps: int = 0
    value: int = 27
    while value != 1:
        value = value // 2 if value % 2 == 0 else 3 * value + 1
        steps += 1
    print("Collatz steps from 27:", steps)


def follow(line: str) -> str:
    match line.split():
        case ["go", ("north" | "south") as way]:
            return f"walk {way}"
        case ["take", first, *rest]:
            return f"take {first}, then {rest}"
        case words if len(words) > 3:
            return "too long"
        case _:
            return "what?"


def matching() -> None:
    section("match")
    for line in ["go north", "take lamp key", "go up and down", "dance"]:
        print(follow(line))


# Containers


def append_squares(out: list[int], n: int) -> None:
    for i in range(n):
        out.append(i * i)


def containers() -> None:
    section("containers")
    squares: list[int] = []
    append_squares(squares, 6)
    print(squares, squares[-1], squares[1:4], sum(squares))
    grid: list[list[int]] = [[1, 2], [3, 4]]
    grid[1][0] += 10
    print(grid, sorted([3, 1, 2]))
    counts: dict[str, int] = {}
    for word in "the cat and the hat and the bat".split():
        counts[word] = counts.get(word, 0) + 1
    print(counts)
    for name, count in counts.items():
        if count > 1:
            print(name, count, sep=": ")
    seen: set[int] = {1, 2, 3}
    seen.add(3)
    seen.remove(1)
    print(len(seen), 2 in seen, 1 in seen)
    queue: list[str] = ["write", "test", "ship"]
    queue.insert(1, "build")
    queue.remove("test")
    print(queue.pop(0), queue, queue.index("ship"), queue == ["build", "ship"])
    queue.extend(["alpha", "omega"])
    queue.sort(reverse=True)
    print(queue, sorted(queue), squares.count(9))
    queue.sort(key=lambda w: w[-1])
    print(queue, sorted(queue, key=len), sorted(set("queue")), list(range(4)), "ship" in {"ship", "boat"})
    print(max(queue, key=len), min(queue, key=lambda w: w[1]), max(counts, key=counts.get))
    print("by count, then name:", sorted(counts, key=lambda w: (-counts[w], w)))
    del counts["and"]
    print(counts.pop("the"), counts.pop("dog", 0), counts.setdefault("cow", 1), counts)
    prime: list[bool] = [n > 1 for n in range(12)]
    for n in range(2, 12):
        for multiple in range(n * 2, 12, n):
            prime[multiple] = False
    print([n for n in range(12) if prime[n]], sum(prime), prime[:4])
    capitals: dict[str, str] = {"Peru": "Lima", "Chad": "N'Djamena"}
    capitals["Oman"] = "Muscat"
    print(capitals, capitals.get("Mali", "unknown"))
    by_length: dict[int, list[str]] = {}
    for word in "a stitch in time saves nine".split():
        by_length.setdefault(len(word), []).append(word)
    for word in by_length[4]:
        print(word, end=" ")
    print(by_length)

    same: dict[int, list[str]] = by_length
    same.setdefault(1, []).append("x")
    print("two names, one dict:", by_length[1], len(by_length) == len(same))


def comprehensions() -> None:
    section("comprehensions")
    evens: list[int] = [x for x in range(10) if x % 2 == 0]
    cubes: dict[int, int] = {x: x**3 for x in range(4)}
    print(evens, cubes, [n for n in cubes if cubes[n] > 1])
    print(any(x > 7 for x in evens), all(x > 7 for x in evens))
    letters: set[str] = {c for c in "comprehension" if c not in "aeiou"}
    print(sorted(letters), sum(1 for c in "comprehension" if c in "aeiou"), len([c for c in letters if c > "m"]))
    words: list[str] = ["a", "abc", "ab"]
    print(sum(x * x for x in evens), max(len(w) for w in words), [w for w in words if len(w) > 1])


# Classes


@dataclass
class Point:
    x: int
    y: int

    def norm1(self) -> int:
        return abs(self.x) + abs(self.y)


@dataclass
class Shape:
    name: str
    center: Point
    tags: list[str] = field(default_factory=list)
    inside: "Shape | None" = None


class Size(NamedTuple):
    width: int
    height: int


class Node:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.parent: Node | None = None
        self.children: list[Node] = []

    def add(self, child: "Node") -> "Node":
        self.children.append(child)
        child.parent = self
        return child

    def show(self, indent: str) -> None:
        above: str = f" (in {self.parent.name})" if self.parent is not None else ""
        print(indent + self.name + above)
        for child in self.children:
            child.show(indent + "  ")


def describe(shape: Shape, prefix: str = "", loud: bool = False) -> str:
    name: str = shape.name.upper() if loud else shape.name
    return f"{prefix}{name} at {shape.center.x},{shape.center.y} {len(shape.tags)}"


def classes() -> None:
    section("classes")
    p: Point = Point(3, -4)
    q: Point = p
    q.x = 5
    print("shared instance:", p.x, p.norm1(), p == Point(5, -4))
    box: Shape = Shape("box", center=q)
    dot: Shape = Shape("dot", Point(0, 0), inside=box)
    dot.tags.append("small")
    print(describe(box), describe(dot, loud=True, prefix="> "), dot.inside is box, box.inside is None)
    size: Size = Size(640, 480)
    print("named tuple:", size.width * size.height)
    root: Node = Node("root")
    root.add(Node("left")).add(Node("leaf"))
    root.add(Node("right"))
    root.show("")
    for i in range(5000):  # Parent and child refer to each other; the program frees such cycles as it runs.
        root = Node("root " + str(i))
        root.add(Node("leaf"))
    print("the last root has no parent:", root.parent is None)
    try:
        print(root.parent.name)
    except Exception as e:
        print("caught:", e)
    points: list[Point] = [Point(i, i * i) for i in range(4)]
    for point in points:
        point.y += 1
    by_name: dict[str, Point] = {}
    by_name["last"] = points[3]
    print("instances in containers:", [point.y for point in points], by_name["last"].y)


# Inheritance


class Expr(ABC):
    @abstractmethod
    def value(self, env: dict[str, int]) -> int: ...

    def __str__(self) -> str:
        return "?"


class Number(Expr):
    def __init__(self, n: int) -> None:
        self.n = n

    def value(self, env: dict[str, int]) -> int:
        return self.n

    def __str__(self) -> str:
        return str(self.n)


class Name(Expr):
    def __init__(self, name: str) -> None:
        self.name = name

    def value(self, env: dict[str, int]) -> int:
        return env[self.name]

    def __str__(self) -> str:
        return self.name


class Sum(Expr):
    def __init__(self, left: Expr, right: Expr) -> None:
        self.left = left
        self.right = right

    def value(self, env: dict[str, int]) -> int:
        return self.left.value(env) + self.right.value(env)

    def __str__(self) -> str:
        return f"({self.left} + {self.right})"


class Doubled(Sum):
    def __init__(self, left: Expr, right: Expr) -> None:
        super().__init__(left, right)
        self.uses = 0

    def value(self, env: dict[str, int]) -> int:
        self.uses += 1
        return 2 * super().value(env)


def inheritance() -> None:
    section("inheritance")
    doubled = Doubled(Name("x"), Number(1))
    exprs: list[Expr] = [Number(7), Sum(Number(1), Name("x")), Sum(doubled, doubled)]
    for expr in exprs:
        kind = type(expr).__name__
        if isinstance(expr, Sum):
            kind += " starting with " + str(expr.left)
        print(expr, "=", expr.value({"x": 4}), kind)
    print("doubled ran", doubled.uses, "times;", isinstance(doubled, Sum), isinstance(exprs[0], Sum))
    try:
        exprs[1].value({})
    except KeyError as e:
        print("caught: no value for", e)


# Class members and exception classes


class AccountError(Exception):
    pass


class Overdrawn(AccountError):
    def __init__(self, missing: int) -> None:
        super().__init__(f"{missing} short")
        self.missing = missing


class Account:
    currency = "EUR"
    opened: int = 0
    by_owner: "dict[str, Account]" = {}

    def __init__(self, owner: str, balance: int = 0) -> None:
        self.owner = owner
        self._balance = balance
        Account.opened += 1
        Account.by_owner[owner] = self

    @property
    def balance(self) -> int:
        return self._balance

    @balance.setter
    def balance(self, amount: int) -> None:
        if amount < 0:
            raise Overdrawn(-amount)
        self._balance = amount

    @classmethod
    def parse(cls, text: str) -> "Account":
        owner, balance = text.split("=")
        return cls(owner, int(balance))

    @staticmethod
    def shown(amount: int) -> str:
        return f"{amount} {Account.currency}"


def class_members() -> None:
    section("class members and exception classes")
    ann = Account.parse("ann=10")
    ann.balance += 5
    Account("bob")
    print(Account.shown(ann.balance), Account.opened, sorted(Account.by_owner), Account.by_owner["ann"] is ann)
    try:
        ann.balance -= 40
    except Overdrawn as e:
        print("caught:", e, e.missing, ann.balance)
    try:
        raise Overdrawn(1)
    except AccountError as e:
        print("caught through its base:", e)


# Exceptions and files


class Light(Enum):
    RED = auto()
    GREEN = auto()
    AMBER = auto()

    def after(self) -> "Light":
        lights = list(Light)
        return lights[(lights.index(self) + 1) % len(lights)]


class Level(IntEnum):
    LOW = 1
    HIGH = 10


class Unit(StrEnum):
    METER = "m"
    SECOND = "s"


class Setting:
    def __init__(self, text: str, light: Light = Light.RED) -> None:
        self.light = light
        try:
            self.level = int(text)
        except ValueError:
            self.level = 0
            self.light = Light.AMBER


def enums() -> None:
    section("enums")
    seen: dict[Light, int] = {}
    light = Light.GREEN
    for _ in range(4):
        seen[light] = seen.get(light, 0) + 1
        light = light.after()
    print(light, light.value, Light["AMBER"].name, Light(1) is Light.RED, seen)
    print(Setting("7").light, Setting("high").light)
    levels = [Level.HIGH, Level.LOW]
    print(sorted(levels), sum(levels), Level.LOW + 1, Level.LOW < 5, f"{Level.HIGH} {'/'.join(Unit)}")


def parse(text: str) -> int:
    try:
        value: int = int(text)
    except ValueError as e:
        print("parse failed:", e)
        return -1
    else:
        return value


def find(items: list[int], wanted: int) -> int | None:
    for i in range(len(items)):
        if items[i] == wanted:
            return i
    return None


def average(items: list[float] | None = None) -> float | None:
    if not items:
        return None
    return sum(items) / len(items)


def optional_values() -> None:
    section("values that may be None")
    at = find([4, 5, 6], 6)
    print(at, find([4, 5, 6], 7), at + 1 if at is not None else -1)
    print(average(), average([1.0, 2.5]), average([]) or 0.5)
    readings: list[int | None] = [3, None, 5]
    print(readings, [r for r in readings if r is not None])
    ages: dict[str, int] = {"ann": 31}
    print(ages.get("ann"), ages.get("bob"))
    try:
        missing: int | None = ages.get("bob")
        print(missing + 1)
    except TypeError as e:
        print("caught:", e)


def span(xs: list[int]) -> tuple[int, int]:
    return min(xs), max(xs)


def shortest(size: int, walls: set[tuple[int, int]]) -> int:
    dist: dict[tuple[int, int], int] = {(0, 0): 0}
    queue: list[tuple[int, int]] = [(0, 0)]
    while queue:
        r, c = queue.pop(0)
        for dr, dc in ((0, 1), (1, 0), (0, -1), (-1, 0)):
            at = (r + dr, c + dc)
            inside = 0 <= at[0] and at[0] < size and 0 <= at[1] and at[1] < size
            if inside and at not in walls and at not in dist:
                dist[at] = dist[(r, c)] + 1
                queue.append(at)
    return dist.get((size - 1, size - 1), -1)


def tuples() -> None:
    section("tuples")
    smallest, *others = sorted([4, -2, 9])
    print(smallest, others)
    low, high = span([4, -2, 9])
    low, high = high, low
    print(low, high, span([7]))
    names = ["ann", "bob", "cy"]
    for i, name in enumerate(names, start=1):
        print(i, name)
    ages = {name: age for name, age in zip(names, [41, 27, 41])}
    for name, age in sorted(ages.items(), key=lambda pair: (-pair[1], pair[0])):
        print(name, age)
    links: dict[str, list[tuple[str, int]]] = {"a": [("b", 5)]}
    links["a"].append(("c", 2))
    print(links, min(links["a"], key=lambda link: link[1]))
    print(shortest(4, {(0, 1), (1, 1), (2, 1)}), shortest(2, {(0, 1), (1, 0)}))


def banner(*rows: str, title: str, width: int = 12) -> None:
    print(title.center(width, "-"))
    for row in rows:
        print(row.rjust(width))


def arguments() -> None:
    section("arguments")
    lines = ["one", "two"]
    banner("zero", *lines, title="rows")
    banner(title="none", width=8)
    ends = span([4, -2, 9])
    print(*lines, *ends, sep=" | ")
    print([*lines, "three"])


def unnamed_results() -> None:
    section("results used without a name")
    words = ["pear", "fig", "apple"]
    print(sorted(words)[0], sorted(words, key=len)[-1].upper(), "a b c".split()[1:])
    print(span([4, -2, 9])[1], ["even", "odd"][len(words) % 2], words[1:].index("apple"))
    totals: dict[str, list[int]] = {"a": [1]}
    list_for(totals, "a").append(2)
    list_for(totals, "b")[0] += 5
    print(totals, list_for(totals, "a")[-1])

    section("sets, copies and reversed()")
    primes, odds = {2, 3, 5, 7}, {1, 3, 5, 7, 9}
    print(sorted(primes & odds), sorted(primes ^ odds), {3, 5} < primes, primes.isdisjoint([4, 6]))
    primes |= {11}
    primes -= {2}
    print(sorted(primes.union(range(3))), min(words), max(words))
    backup = words.copy()
    for word in reversed(words):
        if len(word) == 4:
            words.remove(word)
    print(words, backup, "".join(reversed("stressed")), list(reversed(range(1, 10, 3))))


def list_for(totals: dict[str, list[int]], key: str) -> list[int]:
    return totals.setdefault(key, [0])


def exceptions() -> None:
    section("exceptions")
    print(parse("42"), parse("4x2"))
    items: list[int] = [1, 2, 3]
    try:
        print(items[LIMIT])
    except (IndexError, KeyError) as e:
        print("caught:", e)
    try:
        raise RuntimeError("stop")
    except RuntimeError as e:
        print(f"raised and caught: {e}")
    print(attempt(0), attempt(1))
    try:
        stop("no more input")
    except SystemExit as e:
        print("exit stopped:", e)


def stop(reason: str) -> NoReturn:
    try:
        sys.exit(reason)
    finally:
        print("cleanup before exit")


def attempt(n: int) -> str:
    try:
        if n == 0:
            raise ValueError("zero")
        return "returned"
    except ValueError as e:
        return f"handled {e}"
    finally:
        print("cleanup", n)


def files() -> None:
    section("files")
    path: str = "/tmp/multigen_demo.txt"
    with open(path, "w") as f:
        f.write("first line\n")
        f.write("second line\n")
    with open(path) as f:
        text: str = f.read()
    print(os.path.exists(path), text.count("\n"), text[:10])


def main() -> None:
    print("multigen demo:", VERSION)
    numbers()
    strings()
    text_methods()
    module_variables()
    control_flow()
    matching()
    containers()
    comprehensions()
    classes()
    inheritance()
    class_members()
    enums()
    optional_values()
    tuples()
    arguments()
    unnamed_results()
    exceptions()
    files()


if __name__ == "__main__":
    main()
