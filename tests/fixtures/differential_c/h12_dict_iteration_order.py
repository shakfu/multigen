"""H12: dict iteration follows insertion order, as Python 3.7+ guarantees."""


def main() -> int:
    d: dict[int, int] = {}
    d[50] = 1
    d[3] = 2
    d[17] = 3
    d[1000] = 4
    d[2] = 5
    for k in d.keys():
        print(k)
    return 0


if __name__ == "__main__":
    main()
