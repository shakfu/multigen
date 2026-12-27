"""C320: a dict view equals no list."""


def main() -> None:
    ages = {"ann": 3}
    print(ages.keys() == ["ann"])


if __name__ == "__main__":
    main()
