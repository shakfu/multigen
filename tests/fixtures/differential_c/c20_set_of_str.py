"""C20: set[str] holds strings.

It mapped to set_int, so every operation passed a char* as a long long and did not compile.
Output avoids set iteration order, which CPython randomises for str.
"""


def lower_set(words: list[str]) -> set[str]:
    return {w.lower() for w in words}


def count_known(known: set[str], items: list[str]) -> int:
    total: int = 0
    for it in items:
        if it in known:
            total += 1
    return total


def add_all(dst: set[str], items: list[str]) -> None:
    for it in items:
        dst.add(it)


def main() -> int:
    s: set[str] = {"a", "b"}
    s.add("a")
    s.add("héllo")
    s.discard("zz")
    s.remove("b")
    word: str = "hél" + "lo"
    print(len(s), "a" in s, "b" in s, word in s)
    words: list[str] = ["The", "cat", "the", "CAT", "dog"]
    u: set[str] = lower_set(words)
    print(len(u), "cat" in u, "The" in u)
    long_ones: set[str] = {w for w in words if len(w) > 2}
    sizes: set[int] = {len(w) for w in u}
    print(len(long_ones), len(sizes))
    print(count_known(u, ["cat", "x", "dog", "cat"]))
    add_all(u, ["x", "dog"])
    print(len(u))
    return 0


if __name__ == "__main__":
    main()
