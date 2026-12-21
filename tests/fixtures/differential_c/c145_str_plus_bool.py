"""C145: str + bool is refused; CPython raises TypeError, C printed (null)."""


def name() -> str:
    return "ab"


def main() -> int:
    print(name() + True)
    return 0


if __name__ == "__main__":
    main()
