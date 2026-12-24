"""C213: replacing a key while iterating stops the program: CPython may not report it."""


def main() -> None:
    d: dict[str, int] = {"a": 1, "b": 2, "c": 3}
    print("start")
    n = 0
    for key in d:
        n += 1
        if n == 1:
            d.pop("c")
            d["c"] = 5
    print(n)


if __name__ == "__main__":
    main()
