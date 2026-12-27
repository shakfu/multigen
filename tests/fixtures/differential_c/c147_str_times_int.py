"""C147: str * int, which failed to build before it was translated."""


def main() -> int:
    a: str = "ab"
    print(a * 2)
    return 0


if __name__ == "__main__":
    main()
