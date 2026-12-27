"""C390: a module-level store to an item."""

T: dict[str, int] = {}
T["a"] = 1


def main() -> None:
    print(T)


if __name__ == "__main__":
    main()
