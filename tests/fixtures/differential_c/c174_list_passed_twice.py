"""C174: one list passed twice; the callee resizes it through one argument and reads the copy."""


def f(a: list[int], b: list[int]) -> None:
    a.append(1)
    print(b)


def main() -> int:
    xs: list[int] = [0]
    f(xs, xs)
    return 0


if __name__ == "__main__":
    main()
