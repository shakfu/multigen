"""C155: an unannotated empty set(); C emitted a placeholder comment as its initialiser."""


def main() -> int:
    s = set()
    s.add(2)
    s.add(2)
    s.add(5)
    print(len(s), 5 in s)
    return 0


if __name__ == "__main__":
    main()
