from collections import Counter, defaultdict, deque


def look(d: dict[str, int], k: str) -> int:
    return d.get(k, 0)


def main() -> None:
    d: dict[str, int] = defaultdict(int)
    print(look(d, "q"), look({"q": 3}, "q"))


main()
