"""H1: a name first bound inside a loop body is visible after the loop."""


def main() -> int:
    last: int = 0
    for i in range(3):
        sq = i * i
        last = sq
    print(sq + last)
    return 0


if __name__ == "__main__":
    main()
