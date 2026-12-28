"""C460: a function named input, and a comprehension that reuses the file's name."""


def input(n: int) -> int:
    return n + 1


def main() -> None:
    print(input(3))
    xs: list[int] = [1, 2]
    with open("q", "w") as f:
        f.write(str(sum([f2 for f2 in xs])))
        print(len(xs), file=f)
    with open("q") as f:
        print(f.read())


main()
