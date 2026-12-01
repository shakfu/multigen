"""M3: an unannotated empty dict is typed by its first item assignment."""


def main() -> int:
    d = {}
    d["a"] = 2
    print(d["a"])
    return 0


if __name__ == "__main__":
    main()
