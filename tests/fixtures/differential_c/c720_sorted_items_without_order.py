from dataclasses import dataclass


class S:
    def __init__(self, n: int) -> None:
        self.n = n


@dataclass(frozen=True, order=True)
class K:
    a: int
    b: str


class Menu:
    def __init__(self) -> None:
        self.parts: dict[str, S] = {"z": S(1), "b": S(2)}

    def show(self) -> list[int]:
        return [s.n for _, s in sorted(self.parts.items())]


def made() -> dict[int, list[str]]:
    return {3: ["c"], 1: [], 2: ["x", "y"]}


def main() -> None:
    d = {"b": S(1), "a": S(2), "c": S(3)}
    print([(k, v.n) for k, v in sorted(d.items(), reverse=True)])
    for i, (k, v) in enumerate(sorted(d.items())):
        print(i, k, v.n)
    print(min(d.items())[0], max(d.items())[1].n, Menu().show())
    print(sorted(made().items()), sorted({k: v for k, v in made().items() if v}.items()))
    print(sorted({K(2, "a"): [1], K(1, "z"): [2]}.items()))
    print(sorted({(2, "a"): {1: 2}, (1, "z"): {}}.items(), reverse=True))
    print([k for k, _ in sorted(d.items())[:2]], list(sorted(made().items()))[0])


main()
