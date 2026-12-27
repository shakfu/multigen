"""C401: try in __init__, alone and in a hierarchy, and a constructor that raises."""


class Port:
    def __init__(self, text: str, fallback: int) -> None:
        self.text = text
        self.notes: list[str] = []
        tries = 0
        try:
            tries += 1
            self.number = int(text)
            tries += 1
        except ValueError as e:
            self.number = fallback
            self.notes.append(str(e))
        finally:
            self.notes.append("tried")
        self.tries = tries
        if self.number < 0:
            raise ValueError("negative " + text)

    def show(self) -> str:
        return self.text + "=" + str(self.number) + "/" + str(self.tries)


class Base:
    def __init__(self, n: int) -> None:
        try:
            self.half = 100 // n
        except ZeroDivisionError:
            self.half = -1
            return
        else:
            self.half += 1
        self.half *= 2


class Child(Base):
    def __init__(self, n: int, xs: list[int]) -> None:
        super().__init__(n)
        obj = 0
        try:
            for x in xs:
                obj += x
                if x == 3:
                    raise RuntimeError("three")
        except RuntimeError as e:
            print(e, obj)
            obj = -obj
        self.total = obj


class Holder:
    def __init__(self, obj: str) -> None:
        self.name = obj
        try:
            self.port: Port | None = Port(obj, 7)
        except ValueError as e:
            print("holder", e)
            self.port = None


def main() -> None:
    for t in ["80", "x", "12"]:
        p = Port(t, 5)
        print(p.show(), p.notes)
    try:
        q = Port("-4", 1)
        print(q.show())
    except ValueError as e:
        print("caught", e)
    print(Child(0, [1, 2]).half, Child(5, [1, 3, 9]).total)
    c = Child(7, [4])
    print(c.half, c.total)
    for s in ["1", "-2", "z"]:
        h = Holder(s)
        if h.port is not None:
            print(h.name, h.port.number)
        else:
            print(h.name, "none")


if __name__ == "__main__":
    main()
