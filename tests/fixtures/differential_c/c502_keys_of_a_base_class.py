"""C502: instances of a subclass in a set of the base, and private fields in __hash__()."""


class B:
    def __init__(self, x: int) -> None:
        self.__x = x

    def __eq__(self, o: object) -> bool:
        return isinstance(o, B) and self.__x == o.__x

    def __hash__(self) -> int:
        return hash(self.__x)


class C(B):
    def __init__(self, x: int, y: int) -> None:
        super().__init__(x)
        self.y = y


def main() -> None:
    s: set[B] = {B(1), C(1, 2), C(3, 4)}
    print(len(s), C(1, 9) in s, B(3) in s)
    d = {C(1, 2): 1}
    d[C(1, 5)] = 7
    print(len(d), [k.y for k in d], d[C(1, 0)])


if __name__ == "__main__":
    main()
