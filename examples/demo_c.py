"""A tour of what multigen compiles to C today. Run it with `make demo`.

Each section is one function. When the C backend gains a feature, add it to the
section it belongs to, or add a section and call it from main(). The output must
be deterministic: tests/test_c_differential_probes.py compares it with CPython's.
"""

import math
import os
from dataclasses import dataclass
from typing import NamedTuple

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


class Size(NamedTuple):
    width: int
    height: int


class Node:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.parent: Node = self
        self.children: list[Node] = []

    def add(self, child: "Node") -> "Node":
        self.children.append(child)
        child.parent = self
        return child

    def show(self, indent: str) -> None:
        print(indent + self.name)
        for child in self.children:
            child.show(indent + "  ")


def classes() -> None:
    section("classes")
    p: Point = Point(3, -4)
    q: Point = p
    q.x = 5
    print("shared instance:", p.x, p.norm1(), p == Point(5, -4))
    size: Size = Size(640, 480)
    print("named tuple:", size.width * size.height)
    root: Node = Node("root")
    root.add(Node("left")).add(Node("leaf"))
    root.add(Node("right"))
    root.show("")
    for i in range(5000):  # Parent and child refer to each other; the program frees such cycles as it runs.
        root = Node("root " + str(i))
        root.add(Node("leaf"))
    print("parent of the last leaf:", root.children[0].parent.name)
    points: list[Point] = [Point(i, i * i) for i in range(4)]
    for point in points:
        point.y += 1
    by_name: dict[str, Point] = {}
    by_name["last"] = points[3]
    print("instances in containers:", [point.y for point in points], by_name["last"].y)


# Exceptions and files


def parse(text: str) -> int:
    try:
        value: int = int(text)
    except ValueError as e:
        print("parse failed:", e)
        return -1
    else:
        return value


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
    control_flow()
    containers()
    comprehensions()
    classes()
    exceptions()
    files()


if __name__ == "__main__":
    main()
