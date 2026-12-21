"""C149: comparing two lists is refused; C compared the structs and failed to build."""


def main() -> int:
    a: list[int] = [1, 2]
    b: list[int] = [1, 2]
    print(a == b)
    return 0


if __name__ == "__main__":
    main()
