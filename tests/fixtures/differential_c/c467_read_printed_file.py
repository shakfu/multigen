"""C467: print() to a file opened for reading."""


def main() -> None:
    with open("a", "r") as f:
        print("a", file=f)


main()
