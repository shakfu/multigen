"""C312: refused: a dict key that Python cannot hash."""


def main() -> int:
    d: dict[tuple[int, list[int]], int] = {}
    print(len(d))
    return 0


if __name__ == "__main__":
    main()
