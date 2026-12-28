from collections import Counter, defaultdict, deque


def look(d: dict[str, int], k: str) -> int:
    return d[k]


def main() -> None:
    d: dict[str, int] = defaultdict(int)
    print(look(d, "q"), len(d))


main()
