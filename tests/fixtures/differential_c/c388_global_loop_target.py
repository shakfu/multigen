"""C388: a for loop binds a global variable."""

i: int = 0


def f() -> None:
    global i
    for i in range(3):
        pass


def main() -> None:
    f()
    print(i)


if __name__ == "__main__":
    main()
