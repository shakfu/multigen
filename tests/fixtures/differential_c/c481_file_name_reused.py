"""C481: one name for two files."""

import io


def g(f: io.TextIOWrapper) -> None:
    print(f.read())


def main() -> None:
    with open("c481.txt", "w") as w:
        w.write("k")
    with open("c481.txt") as f, open("c481.txt") as f:
        g(f)


main()
