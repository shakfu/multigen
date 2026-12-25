"""C257: a set comprehension goes on with the list its field held at the start."""


class S:
    def __init__(self) -> None:
        self.d: dict[int, int] = {1: 1, 2: 2}
        self.xs: list[str] = ["a", "b"]

    def reset(self, k: int) -> int:
        self.d = {9: 9}
        self.xs = ["zz"]
        return k


def main() -> int:
    s = S()
    print(len({f"{s.reset(1)}{x}" for x in s.xs}))
    return 0


if __name__ == "__main__":
    main()
