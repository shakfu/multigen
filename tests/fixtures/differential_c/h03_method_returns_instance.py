"""H3: an unannotated local bound to a method returning an instance."""


class P:
    def __init__(self, x: float) -> None:
        self.x = x

    def scaled(self, k: float) -> "P":
        return P(self.x * k)


def main() -> int:
    p: P = P(1.5)
    q = p.scaled(3.0)
    print(q.x)
    return 0


if __name__ == "__main__":
    main()
