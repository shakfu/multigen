"""C316: a list, dict or set that a call or literal makes is indexed, sliced and used without a name."""

from dataclasses import dataclass


@dataclass
class Item:
    size: int
    name: str
    tags: list[str]

    def label(self) -> str:
        return self.name + ":" + str(self.size)


def numbers(n: int) -> list[int]:
    print("numbers", n)
    return [n, n - 1, n + 5]


def items(n: int) -> list[Item]:
    return [Item(n, "a", ["x", "y"]), Item(n + 1, "b", ["z"])]


def counts(key: str) -> dict[str, int]:
    print("counts", key)
    return {key: 1, "z": 2}


def rows(n: int) -> dict[str, list[int]]:
    return {"r": [n, n + 1]}


def pairs(n: int) -> list[tuple[int, str]]:
    return [(n, "p"), (n + 1, "q")]


def second_word(text: str) -> str:
    return text.split()[1]


def reads(flag: bool) -> None:
    words = ["pear", "fig", "apple"]
    print(sorted(words)[0], sorted(words, key=len)[-1].upper(), second_word("ab cd"))
    print(numbers(4)[0] + numbers(3)[-1], numbers(numbers(1)[0])[1:], numbers(2)[::-1][0])
    print(items(3)[1].name, items(3)[0].tags[1], items(3)[1].label(), items(3).pop().size)
    print(counts("k")["z"], counts("k").get("q", 7), counts("k").pop("k"), "z" in counts("k"))
    print(rows(5)["r"][1], pairs(1)[1], pairs(1)[0][1], len(rows(5)["r"][1:]))
    print([3, 1, 2][1], {"a": 1}["a"], ["no", "yes"][flag], [w[0] for w in words][2])
    print((words + ["kiwi"])[3], (words if flag else ["none"])[0], words[1:][0], words[1:].index("apple"))
    print(numbers(1).count(1), numbers(1).index(6), sum(numbers(2)[1:]))


def loops() -> None:
    for key, value in counts("i").items():
        print(key, value)
    for value in counts("v").values():
        print(value)
    total = 0
    while numbers(total)[2] < 7:
        total += numbers(1)[0]
    print(total, [numbers(i)[1] for i in range(2)], {w: w.split("i")[0] for w in ["fig", "kiwi"]})


def failures() -> None:
    try:
        print(numbers(1)[3])
    except IndexError as e:
        print("IndexError", e)
    try:
        print(counts("a")["b"])
    except KeyError as e:
        print("KeyError", e)


def main() -> None:
    reads(True)
    loops()
    failures()


if __name__ == "__main__":
    main()
