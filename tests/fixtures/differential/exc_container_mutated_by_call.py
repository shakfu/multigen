"""A container changed by a callee inside a try keeps its contents in the handler."""


def fill(xs: list[int]) -> None:
    xs.append(7)
    xs.append(8)


def main() -> None:
    xs: list[int] = []
    try:
        fill(xs)
        raise ValueError("x")
    except ValueError:
        print(len(xs))
    print(len(xs))


if __name__ == "__main__":
    main()
