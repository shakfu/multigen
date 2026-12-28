"""C519: an operator whose operand may be None raises TypeError."""


class V:
    def __init__(self, x: int) -> None:
        self.x = x

    def __add__(self, o: "V") -> "V":
        return V(self.x + o.x)

    def __lt__(self, o: "V") -> bool:
        return self.x < o.x

    def __len__(self) -> int:
        return self.x

    def __getitem__(self, i: int) -> int:
        if i >= self.x:
            raise IndexError("V index")
        return i

    def __repr__(self) -> str:
        return f"V{self.x}"

    def __neg__(self) -> "V":
        return V(-self.x)


def find(n: int) -> "V | None":
    return V(n) if n > 0 else None


def main() -> None:
    a = find(0)
    b = find(1)
    for i in range(6):
        try:
            if i == 0:
                print(a + b)
            elif i == 1:
                print(a < b)
            elif i == 2:
                print(len(a))
            elif i == 3:
                print(a[0])
            elif i == 4:
                print(-a)
            else:
                print(b[9])
        except TypeError as e:
            print("T", i)
        except IndexError as e:
            print("I", e)
    if b:
        print(len(b))
    if not a:
        print("no a")


if __name__ == "__main__":
    main()
