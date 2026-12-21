"""C160: len() of a comprehension; C took its size as a list[int] whatever the comprehension built."""


def main() -> int:
    fs: list[float] = [0.5, 1.5, 2.5]
    words: list[str] = ["a", "bb", "ccc"]
    print(len([f for f in fs if f > 1.0]))
    print(len([w for w in words if len(w) > 1]))
    print(len({x % 2 for x in range(5)}))
    print(len({x: x * 2 for x in range(4)}))
    return 0


if __name__ == "__main__":
    main()
