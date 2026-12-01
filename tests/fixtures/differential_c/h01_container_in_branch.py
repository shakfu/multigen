"""H1: a container first bound inside a block and used outside it."""


def main() -> int:
    flag: int = 1
    if flag > 0:
        xs: list[int] = [1]
    else:
        xs: list[int] = [2]
    print(len(xs))
    return 0


if __name__ == "__main__":
    main()
