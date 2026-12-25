"""C259: comprehensions, any() and all() over the characters of a str."""


def name(k: int) -> str:
    return "item" + str(k)


def main() -> int:
    s: str = "h\u00e9llo w\u00f6rld \u65e5\u672c"
    words: list[str] = ["ab", "", "cab"]
    print([c for c in s], [c.upper() for c in s if c != " "], len([c for c in ""]))
    print(sum(1 for c in s if c == "l"), max(ord(c) for c in s), sorted({c for c in "banana"}))
    counts: dict[str, int] = {c: s.count(c) for c in s}
    print(counts["l"], len(counts), {ord(c): c for c in "abc"})
    print(any(c == "w" for c in s), all(c != "z" for c in s), any(c == "x" for c in ""), all(c == "x" for c in ""))
    print([c + c for c in s[1:4]], [c for c in s.upper()], [c for c in name(12)], [c for c in words[2]])
    print([len([c for c in w if c != "b"]) for w in words], [c for c in s + "!"], [c for c in f"{len(s)}?"])
    print(sum(int(c) for c in str(98765)), [sum(ord(c) for c in w) for w in words])
    vowels: int = 0
    for i in range(1000):
        vowels += sum(1 for c in s if c in "aeiou")
    print(vowels, [c for c in s if c not in "helo" + " "], "ell" in s.replace("\u00e9", "e"))
    return 0


if __name__ == "__main__":
    main()
