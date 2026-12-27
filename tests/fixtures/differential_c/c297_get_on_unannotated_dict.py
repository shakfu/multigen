"""C297: dict.get(key) without a default is refused on a dict that no annotation types."""


def main() -> int:
    d = {"a": 1}
    print(d.get("a"))
    return 0


if __name__ == "__main__":
    main()
