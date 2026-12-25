"""C223: a dict of dicts is refused by name.

It was typed as a dict of int.
"""


def main() -> int:
    d: dict[str, dict[str, int]] = {}
    print(d)
    return 0


if __name__ == "__main__":
    main()
