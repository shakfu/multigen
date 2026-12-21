"""C185: an unannotated name bound to a call that returns dict[str, int]; it printed {} before."""


def names() -> dict[str, int]:
    d: dict[str, int] = {"a": 1, "b": 2}
    return d


def main() -> None:
    m = names()
    e = {}
    e["z"] = 3
    m2: dict[str, int] = names()
    n = m2
    print(m, e, len(m), m2)
    n["q"] = 9
    print(m2)


if __name__ == "__main__":
    main()
