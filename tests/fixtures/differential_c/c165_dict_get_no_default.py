"""C165: dict.get(key) without a default is refused; it returns None, which an int cannot hold."""


def main() -> int:
    d: dict[str, int] = {"a": 1}
    print(d.get("a"))
    return 0


if __name__ == "__main__":
    main()
