"""C1: range() evaluates its bound once, even if the body grows the list."""


def main() -> int:
    xs: list = [1, 2, 3]
    for i in range(len(xs)):
        xs.append(i)
    print(len(xs))
    return 0


if __name__ == "__main__":
    main()
