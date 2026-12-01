"""H7: iterating the keys of a dict[str, int]."""


def main() -> int:
    d: dict[str, int] = {}
    d["a"] = 1
    n: int = 0
    for k in d.keys():
        n += 1
    print(n)
    return 0


if __name__ == "__main__":
    main()
