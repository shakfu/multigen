"""C208: del of a name is refused; C has no unbound locals."""


def main() -> None:
    xs: list[int] = [1, 2]
    del xs
    print(1)


if __name__ == "__main__":
    main()
