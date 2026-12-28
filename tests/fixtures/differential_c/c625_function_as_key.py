"""C625: nested functions and table entries as key=."""

from typing import Callable


def main() -> None:
    words = ["b", "A", "c"]
    rank = {"b": 2, "A": 3, "c": 1}

    def by_rank(w: str) -> int:
        return rank[w]

    print(sorted(words, key=by_rank), max(words, key=by_rank))
    words.sort(key=str.lower)
    print(words)
    ks: dict[str, Callable[[str], int]] = {"rank": by_rank, "len": len}
    for name in ks:
        print(name, sorted(words, key=ks[name]), sorted(words, key=ks[name], reverse=True))
    print(any(map(lambda w: w == "c", words)), all(filter(None, [1, 2])), max(map(by_rank, words)))
    n = 0
    for w in filter(lambda w: rank[w] > 1, words):
        if w == "zz":
            continue
        n += 1
    print(n, [w * 2 for w in map(str.upper, words)], sorted(set(map(len, words))))
    print({w: k for w, k in zip(words, list(map(by_rank, words)))})


main()
