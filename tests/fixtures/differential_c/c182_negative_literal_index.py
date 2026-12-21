"""C182: literal negative indices on lists, strings, nested lists and fields."""


class Q:
    def __init__(self) -> None:
        self.xs: list[int] = [7, 8, 9]


def main() -> None:
    xs: list[int] = [1, 2, 3, 4]
    print(xs[-1], xs[-4])
    xs[-2] = 30
    xs[-1] += 1
    print(xs)
    s: str = "hello"
    print(s[-1], s[-5])
    names: list[str] = ["a", "b"]
    print(names[-1])
    m: list[list[int]] = [[1, 2], [3, 4]]
    print(m[-1][-2])
    m[-1][-1] = 40
    print(m)
    fs: list[float] = [0.5, 1.5]
    print(fs[-1])
    d: dict[int, int] = {-1: 5}
    print(d[-1])
    q: Q = Q()
    print(q.xs[-1])
    try:
        print(xs[-5])
    except IndexError:
        print("index error")
    try:
        print(s[-6])
    except IndexError:
        print("str index error")


if __name__ == "__main__":
    main()
