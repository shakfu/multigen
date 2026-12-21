"""C147: str * int is refused; it is not translated and failed to build."""


def main() -> int:
    a: str = "ab"
    print(a * 2)
    return 0


if __name__ == "__main__":
    main()
