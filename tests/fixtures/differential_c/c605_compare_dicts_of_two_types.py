"""C605: == of dicts whose value types differ is refused."""


def main() -> None:
    a = {"x": 1}
    b = {"x": 1.0}
    print(a == b)


if __name__ == "__main__":
    main()
