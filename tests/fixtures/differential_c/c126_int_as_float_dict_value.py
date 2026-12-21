"""C126: an int value in a dict[str, float] literal is refused."""


def main() -> int:
    d: dict[str, float] = {"a": 1}
    print(d["a"])
    return 0


if __name__ == "__main__":
    main()
