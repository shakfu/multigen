"""C152: bool() of a float or str follows truthiness: zero and empty are False."""


def main() -> int:
    x: float = -2.5
    z: float = 0.0
    s: str = "ab"
    e: str = ""
    print(bool(x), bool(z), bool(s), bool(e))
    return 0


if __name__ == "__main__":
    main()
