"""C334: a dataclass takes its base's fields first; a redefined field keeps its place."""

from dataclasses import dataclass


@dataclass
class Base:
    name: str
    n: int = 1

    def show(self) -> str:
        return self.name + str(self.n)


@dataclass
class Sub(Base):
    tag: str = "t"

    def show(self) -> str:
        return self.tag + super().show()


@dataclass
class Sub2(Sub):
    n: int = 5
    xs: str = "z"


def main() -> None:
    xs: list[Base] = [Base("a"), Sub("b", 2, "q"), Sub2("c"), Sub2(name="d", xs="w")]
    for x in xs:
        print(x.show(), x.name, x.n)
    s = Sub2("k", 9)
    print(s.n, s.tag, s.xs)


if __name__ == "__main__":
    main()
