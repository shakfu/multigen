"""C277: max() of a set with key= is refused: of the elements with equal keys, the set's order picks one."""


def main() -> int:
    words: set[str] = {"pear", "kiwi", "fig"}
    print(max(words, key=len))
    return 0


if __name__ == "__main__":
    main()
