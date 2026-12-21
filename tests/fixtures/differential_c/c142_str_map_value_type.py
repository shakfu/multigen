"""C142: a dict[str, int] passed to a dict[str, float] parameter is refused; C read the ints as floats."""


def get(d: dict[str, float]) -> float:
    return d["a"]


def main() -> int:
    src: dict[str, int] = {"a": 1}
    print(get(src))
    return 0


if __name__ == "__main__":
    main()
