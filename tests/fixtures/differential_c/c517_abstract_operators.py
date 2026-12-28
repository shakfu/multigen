"""C517: abstract and overridden operators."""

from abc import ABC, abstractmethod


class Shape(ABC):
    def __init__(self, n: str) -> None:
        self.n = n

    @abstractmethod
    def __len__(self) -> int: ...
    def __lt__(self, o: "Shape") -> bool:
        return len(self) < len(o)

    def __add__(self, o: "Shape") -> int:
        return len(self) + len(o)

    def __repr__(self) -> str:
        return f"{type(self).__name__}({self.n})"


class A(Shape):
    def __len__(self) -> int:
        return 3


class B(Shape):
    def __init__(self, n: str, k: int) -> None:
        super().__init__(n)
        self.k = k

    def __len__(self) -> int:
        return self.k

    def __add__(self, o: Shape) -> int:
        return 100 + super().__add__(o)


def main() -> None:
    ss: list[Shape] = [B("p", 9), A("q"), B("r", 0)]
    print(ss, sorted(ss), min(ss), max(ss))
    print(ss[0] + ss[1], ss[1] + ss[0], A("z") + B("y", 1))
    for s in ss:
        if s:
            print(s, len(s))
    print(A("m") < B("o", 4), sum(len(s) for s in ss))


if __name__ == "__main__":
    main()
