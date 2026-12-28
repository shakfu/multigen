"""C223: an empty dict of dicts, once typed as a dict of int."""


def main() -> int:
    d: dict[str, dict[str, int]] = {}
    print(d)
    return 0


if __name__ == "__main__":
    main()
