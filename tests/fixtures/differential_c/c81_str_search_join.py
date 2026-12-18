"""C81: str.startswith, endswith, count and join."""


def main() -> int:
    t: str = "Hello, World"
    print(t.startswith("He"), t.startswith("he"), t.endswith("ld"), t.endswith(""), "".startswith(""))
    print(t.count("l"), t.count("ll"), "aaaa".count("aa"), "\u00e9t\u00e9".count(""), "abc".count("z"))
    parts: list[str] = t.split(", ")
    words: list[str] = ["x", "y", "z"]
    empty: list[str] = []
    print("-".join(words), ",".join(parts), "".join(words), "+".join(empty) == "", " ".join("a b  c".split()))
    if t.startswith("H") and not t.endswith("x"):
        print("ok")
    n: int = t.count("o") + 1
    print(n, "\u00e9".join(words))
    return 0


if __name__ == "__main__":
    main()
