"""C3: a user variable named i is not shadowed by the loop index temp."""


def main() -> int:
    i: int = 5
    xs: list = [10, 20]
    for x in xs:
        print(i)
    return 0


if __name__ == "__main__":
    main()
