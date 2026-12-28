"""C465: a loop over a file opened for writing."""


def main() -> None:
    with open("a", "w") as f:
        for line in f:
            print(line)


main()
