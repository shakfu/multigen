"""C273: an element that raises frees the container a comprehension or literal was filling."""


def number(w: str) -> int:
    return int(w)


def main() -> int:
    words: list[str] = ["7", "3", "x"]
    d: dict[str, int] = {"7": 1, "3": 2}
    failed: int = 0
    for i in range(300):
        try:
            print(len([int(w) for w in words]))
        except ValueError:
            failed += 1
        try:
            print(len({w + str(d[w]) for w in words}))
        except KeyError:
            failed += 1
        try:
            print({w: [d[w], i] for w in words})
        except KeyError:
            failed += 1
        try:
            print(len({number("4"), number(words[2])}), sorted(words, key=int))
        except ValueError:
            failed += 1
        try:
            print(len({"a": [i, 1 // (i - i)]}))
        except ZeroDivisionError:
            failed += 1
    print(failed, [int(w) for w in words[:2]], {w: [d[w]] for w in words[:2]})
    return 0


if __name__ == "__main__":
    main()
