"""C21: an element of a list[str] is a str.

Loop variables and subscripts were STC cstr values, used as ints or char*:
print showed a number or pointer, and len() called vec_int_size.
"""


def total_len(words: list[str]) -> int:
    n: int = 0
    for w in words:
        n += len(w)
    return n


def main() -> int:
    words: list[str] = ["The", "cat", "dog"]
    for w in words:
        print(w, len(w), w == "cat")
    print(words[0], words[2])
    print(total_len(words))
    upper: list[int] = [len(w) for w in words if w != "cat"]
    print(len(upper))
    return 0


if __name__ == "__main__":
    main()
