"""M9: an assert message containing a newline does not become C code."""


def main() -> int:
    x: int = 1
    assert x == 1, "a\nprint_this_is_code();"
    print(x)
    return 0


if __name__ == "__main__":
    main()
