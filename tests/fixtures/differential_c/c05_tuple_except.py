"""C5: a tuple of exception types in one handler."""


def f(n: int) -> int:
    try:
        if n == 1:
            raise ValueError("bad")
        return 0
    except (ValueError, TypeError):
        return 7


def main() -> int:
    print(f(1))
    return 0


if __name__ == "__main__":
    main()
