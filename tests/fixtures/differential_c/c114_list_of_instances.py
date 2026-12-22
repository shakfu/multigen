"""C114: a list of class instances; it was typed as a list of int and refused before stage 3."""


class P:
    def __init__(self, x: int) -> None:
        self.x = x


def main() -> int:
    ps: list[P] = []
    ps.append(P(1))
    print(len(ps))
    return 0


if __name__ == "__main__":
    main()
