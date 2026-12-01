"""S3: dict and set comprehensions over a range with a negative step."""


def main() -> int:
    d: dict[int, int] = {x: x * 2 for x in range(5, 0, -2)}
    s: set[int] = {x for x in range(6, 0, -3)}
    print(len(d))
    print(d[1])
    print(len(s))
    return 0


if __name__ == "__main__":
    main()
