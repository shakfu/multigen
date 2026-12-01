"""H1: an unannotated name bound in both branches of an if is visible after it."""


def main() -> int:
    flag: int = 0
    if flag > 0:
        t = 1.5
    else:
        t = 2.5
    print(t)
    return 0


if __name__ == "__main__":
    main()
