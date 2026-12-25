"""C272: a key that changes an object is refused; CPython raises ValueError if it changes the list."""


def main() -> int:
    xs: list[int] = [3, 1, 2]
    seen: list[int] = []
    xs.sort(key=lambda x: seen.pop() if len(seen) > 5 else x)
    print(xs)
    return 0


if __name__ == "__main__":
    main()
