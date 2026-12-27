"""C368: one name is a property, a class attribute, a field and a method of different classes."""


class A:
    name = "A!"
    size = 3


class B:
    def __init__(self) -> None:
        self.name = "bee"
        self.size = 9


class C:
    def __init__(self) -> None:
        self._name = "see"

    @property
    def name(self) -> str:
        return self._name

    @name.setter
    def name(self, text: str) -> None:
        self._name = text

    def size(self) -> int:
        return 27


def main() -> None:
    xs = [A(), A()]
    ys = [B()]
    zs = {"c": C()}
    for x in xs:
        print(x.name, x.size)
    for y in ys:
        y.size += 1
        print(y.name, y.size)
    for k in zs:
        zs[k].name = "sea"
        zs[k].name += "side"
        print(zs[k].name, zs[k].size(), zs[k].name + "!", len(zs[k].name))
    print([x.name for x in xs], [y.name for y in ys], xs[0].size + ys[0].size)


if __name__ == "__main__":
    main()
