"""M4: int() of a float beyond 32 bits is not truncated."""


def main() -> int:
    x: float = 5000000000.0
    print(int(x))
    return 0


if __name__ == "__main__":
    main()
