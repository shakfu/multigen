"""C80: str methods, indexing, slicing, comparison, conversion and iteration by code point."""


def main() -> int:
    s: str = "  Hello, World  "
    t: str = s.strip()
    print(t, t.lower(), t.upper(), len(t), t[0], t[len(t) - 1], t[1:5])
    print(t.replace("l", "L"), t.find("o"), t.find("z"))
    print("World" in t, "x" not in t)
    parts: list[str] = t.split(", ")
    print(len(parts), parts[0], parts[1])
    words: list[str] = "a b  c".split()
    print(len(words), words[2])
    print(s.lstrip(), "|" + s.rstrip() + "|")
    print("abc" < "abd", "b" > "abc", "abc" == "ab" + "c", "abc" != "abd")
    print(str(42), str(-3), str(2.5), str(True), int("12") + 1)
    n: int = 0
    word: str = "hello"
    for ch in word:
        if ch == "l":
            n += 1
    print(n, len("\u00e9t\u00e9"), "\u00e9t\u00e9".upper(), ord("A"), chr(66))
    print(len("a,b,,c".split(",")), "x".strip("x") == "")
    return 0


if __name__ == "__main__":
    main()
