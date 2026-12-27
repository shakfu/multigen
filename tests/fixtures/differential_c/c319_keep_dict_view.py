"""C319: a dict view bound to a name follows the dict; a list would not."""


def main() -> None:
    ages = {"ann": 3}
    names = ages.keys()
    ages["bob"] = 5
    print(len(names))


if __name__ == "__main__":
    main()
