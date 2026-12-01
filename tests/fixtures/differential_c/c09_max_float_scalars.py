"""C9: max of float scalars, evaluated once each."""


def main() -> int:
    a: float = 1.5
    b: float = -2.0
    print(max(a, b, a * 2))
    print(min(a, b))
    return 0


if __name__ == "__main__":
    main()
