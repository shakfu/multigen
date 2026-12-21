"""C136: an int key stored into a dict[float, int] is refused; CPython keeps the int key."""


def main() -> int:
    d: dict[float, int] = {}
    d[1] = 2
    for k in d:
        print(k)
    return 0


if __name__ == "__main__":
    main()
