"""C166: str() and f-strings of a list or dict give its repr."""


def nums() -> list[float]:
    return [0.5]


def main() -> int:
    xs: list[int] = [1, 2]
    d: dict[str, int] = {"a": 1}
    t = str(xs)
    print(t, len(t))
    print(f"xs={xs} d={d} n={nums()}")
    words: list[str] = ["it's"]
    print(f"{words}!", str(d) + "?")
    return 0


if __name__ == "__main__":
    main()
