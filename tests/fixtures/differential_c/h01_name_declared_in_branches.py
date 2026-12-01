"""H1/H2: a name annotated in both branches of an if is visible after it."""


def main() -> int:
    flag: int = 1
    if flag > 0:
        y: int = 1
    else:
        y: int = 2
    print(y)
    return 0


if __name__ == "__main__":
    main()
