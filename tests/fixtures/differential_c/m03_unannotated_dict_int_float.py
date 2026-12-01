"""M3: float values in an unannotated int-keyed dict are not truncated."""


def main() -> int:
    d = {}
    d[1] = 1.5
    print(d[1])
    return 0


if __name__ == "__main__":
    main()
