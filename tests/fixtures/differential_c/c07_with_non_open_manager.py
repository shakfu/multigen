"""C7: a context manager other than open() is translated or refused, not emitted with an unmatched brace."""


class CM:
    def __init__(self, n: int) -> None:
        self.n = n


def main() -> int:
    with CM(1) as c:
        print(1)
    return 0


if __name__ == "__main__":
    main()
