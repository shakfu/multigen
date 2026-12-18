"""C90: split() results passed, returned and annotated as list[str]."""


class Doc:
    def __init__(self, n: int) -> None:
        self.n = n

    def count(self, words: list[str]) -> int:
        return len(words) + self.n


def tokens(s: str) -> list[str]:
    return s.split(",")


def main() -> int:
    t: list[str] = tokens("a,b,c")
    d: Doc = Doc(1)
    print(len(t), t[2], d.count("x y z".split()))
    w: list[str] = "p q".split()
    w.append("r")
    print(len(w), w[2])
    return 0


if __name__ == "__main__":
    main()
