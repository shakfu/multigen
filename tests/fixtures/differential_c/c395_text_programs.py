"""C395: padding, parsing and joining as programs use them."""

from dataclasses import dataclass


@dataclass
class P:
    x: int
    name: str


def main() -> None:
    print(repr("a'b"), repr(1), repr(2.0), repr(True), repr([1, 2]), repr({"a": 1}), repr((1, "x")))
    words = "The quick brown fox".split()
    widest = max(len(w) for w in words)
    for w in words:
        print(w.ljust(widest) + "|", w.lower().title(), sum(1 for c in w if c.isupper()))
    digits = [c for c in "a1b22" if c.isdigit()]
    print(digits, "".join(digits), "".join(c.upper() if c.isalpha() else "_" for c in "a1b"))
    total = 0.0
    for part in "1.5;2.25;x".split(";"):
        try:
            total += float(part)
        except ValueError:
            print("skip", part)
    print(total)
    text = "k1=v1;k2=v2"
    d: dict[str, str] = {}
    for pair in text.split(";"):
        k, _, v = pair.partition("=")
        d[k] = v
    print(d)
    print("=" * len(text))
    board = [["."] * 3 for _ in range(3)]
    board[1][1] = "X"
    for row in board:
        print("".join(row))
    counts = [0] * 26
    for c in "hello":
        counts[ord(c) - ord("a")] += 1
    print(counts)


if __name__ == "__main__":
    main()
