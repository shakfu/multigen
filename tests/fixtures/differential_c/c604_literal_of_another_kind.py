"""C604: a dict literal where the other values are lists is refused."""


def main() -> None:
    d: dict[str, list[int]] = {"a": [1], "b": {}}
    print(d)


if __name__ == "__main__":
    main()
