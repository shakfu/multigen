"""C19: set.remove() of a missing element raises KeyError; discard() does not.

Both lowered to erase, which ignores a missing element, so remove() never raised.
"""


def main() -> int:
    s: set[int] = {1, 2, 3}
    s.discard(99)
    s.remove(3)
    print(len(s))
    try:
        s.remove(42)
    except KeyError:
        print("missing")
    t: set[str] = {"a"}
    try:
        t.remove("b")
    except KeyError:
        print("missing str")
    return 0


if __name__ == "__main__":
    main()
