"""C15: a container mutated by a function defined later is passed by pointer."""


def main() -> int:
    xs: list[int] = [1, 2]
    bump(xs)
    print(len(xs))
    return 0


def bump(xs: list[int]) -> None:
    xs.append(9)


if __name__ == "__main__":
    main()
