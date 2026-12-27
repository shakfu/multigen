"""C387: a module variable whose value reads one that is set later: Python raises NameError."""


def f() -> int:
    return LATER + 1


X = f()
LATER = 3


def main() -> None:
    print(X)


if __name__ == "__main__":
    main()
