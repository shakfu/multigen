"""C518: __post_init__, field(init=False) and object.__setattr__ in a frozen dataclass."""

from dataclasses import dataclass, field
import math


@dataclass
class C:
    r: float
    area: float = field(init=False)
    tags: list[str] = field(default_factory=list)
    n: int = field(init=False, default=7)
    log: list[str] = field(init=False, default_factory=list)

    def __post_init__(self) -> None:
        if self.r < 0:
            raise ValueError("neg")
        self.area = math.pi * self.r**2
        self.log.append("made")


@dataclass(frozen=True)
class F:
    a: int
    b: int = 0

    def __post_init__(self) -> None:
        object.__setattr__(self, "b", self.a * 2)


@dataclass
class N:
    s: str

    def __post_init__(self) -> None:
        self.s = self.s.strip().upper()


def main() -> None:
    c = C(2.0, ["x"])
    print(c)
    print(c.area, c.n, c.log, C(1.0) == C(1.0))
    try:
        C(-1.0)
    except ValueError as e:
        print("err", e)
    print(F(3), N("  ab "))


if __name__ == "__main__":
    main()
