"""C268: dict and set literals as arguments, results, field values and operands of in."""


class Box:
    def __init__(self, d: dict[str, int], s: set[int]) -> None:
        self.d: dict[str, int] = d
        self.s: set[int] = s


def total(d: dict[str, int]) -> int:
    return sum(d.values())


def rows(d: dict[str, list[int]]) -> int:
    return len(d["a"])


def make(n: int) -> dict[int, str]:
    return {n: "n" + str(n), n + 1: "m"}


def small() -> set[str]:
    return {"p", "q" + str(1)}


def say(n: int) -> int:
    print("say", n)
    return n


def main() -> int:
    b: Box = Box({"x": 1, "y": 2}, {4, 5, 5})
    b.d = {"x": b.d["y"], "z": 7}
    b.s = {len(b.s), 9}
    print(b.d, len(b.s), total({"a": 1, "b": say(2) + 1}), rows({"a": [1, 2, 3], "b": [4]}), make(3), len(small()))
    d = {"k": 1.5}
    d = {"m": 2.5, "n": d["k"]}
    print(d, total({}))
    hits: int = 0
    for i in range(2000):
        if i % 7 in {1, 3} or str(i) in {"5", "50"} or i in [8, 9]:
            hits += 1
        hits += total({"i" + str(i): 1})
    print(hits, 3 not in {1, 2}, "a" in ["a", "b"], "k" in {"k": 1})
    print({say(3): say(4), say(1): say(2)}, sorted({say(6), say(5)}))
    words: list[str] = [w for w in "the cat sat on the mat".split() if w not in {"the", "on"}]
    print(words)
    return 0


if __name__ == "__main__":
    main()
