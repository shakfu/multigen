"""C313: refused: a set element that holds an instance, which hashes by identity."""


class A:
    def __init__(self) -> None:
        self.n: int = 0


def main() -> int:
    s: set[tuple[A, int]] = set()
    print(len(s))
    return 0


if __name__ == "__main__":
    main()
