"""C70: print() with sep= and end=."""


def main() -> int:
    dash: str = "-"
    print(1, 2, 3, sep=", ")
    print("a", "b", sep="")
    print("no newline", end="")
    print(" then", 5, end="!\n")
    print(1.5, True, sep=dash, end=dash)
    print()
    print(sep="x", end="")
    print("100%", "%d", sep="%s", end="%%\n")
    print(4, 2, sep=None, end=None)
    print("tab", "x", sep="\t")
    return 0


if __name__ == "__main__":
    main()
