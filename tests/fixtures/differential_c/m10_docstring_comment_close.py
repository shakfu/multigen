"""M10: a docstring containing */ does not become C code."""


def main() -> int:
    """A */ puts("injected"); /* b"""
    print(1)
    return 0


if __name__ == "__main__":
    main()
