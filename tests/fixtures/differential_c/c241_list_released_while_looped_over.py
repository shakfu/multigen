"""C241: a loop goes on with its list after the body drops the name, field, row or instance it came from."""


class Box:
    def __init__(self, xs: list[int]) -> None:
        self.xs: list[int] = xs


def main() -> None:
    xs: list[int] = [1, 2, 3]
    for x in xs:
        xs = [x * 10]
        print(x, xs)
    box: Box = Box([4, 5])
    for x in box.xs:
        box = Box([x])
        print(x, box.xs)
    for x in box.xs:
        box.xs = [6]
        print(x)
    m: list[list[int]] = [[1, 2], [3]]
    for row in m:
        m[0] = [7]
        row.append(8)
        print(row, m)
    try:
        for x in m[0]:
            m.clear()
            if x == 7:
                raise ValueError("stop")
    except ValueError as e:
        print(e, m)


if __name__ == "__main__":
    main()
