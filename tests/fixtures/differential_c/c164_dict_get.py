"""C164: dict.get(key, default) evaluates the default whether or not the key is present."""


def bump(d: dict[str, int], k: str) -> None:
    d[k] = d.get(k, 0) + 1


def fallback() -> int:
    print("default evaluated")
    return -1


def tally(d: dict[int, int], k: int) -> None:
    d[k] = d.get(k, 10) + 1


def main() -> int:
    counts: dict[str, int] = {}
    words: list[str] = "a b a c a".split()
    for w in words:
        bump(counts, w)
    print(counts.get("a", 0), counts.get("z", 0))
    m: dict[int, float] = {1: 1.5}
    print(m.get(1, 0.0), m.get(2, 9.5))
    r = m.get(1, 2.0) * 2
    print(r, counts.get("b", fallback()))
    s: dict[str, float] = {"x": 0.25}
    print(s.get("x", 1.0) + s.get("y", 1.0))
    ids: dict[int, int] = {}
    tally(ids, 4)
    tally(ids, 4)
    print(ids.get(4, 0), ids.get(5, 0))
    return 0


if __name__ == "__main__":
    main()
