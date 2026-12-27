"""C394: str methods on ASCII and other text, float(str) and repetition."""

LINE = "-" * 10
ZEROS = [0] * 5


def cells(w: str) -> str:
    return "|" + w.center(9) + "|" + w.ljust(6, ".") + "|" + w.rjust(7) + "|"


def main() -> None:
    print(LINE, ZEROS)
    s = "hello world, it's a dog's life"
    print(s.title(), s.capitalize(), "aBc".swapcase())
    for w in [
        "12",
        "a1",
        "ab",
        "",
        " \t",
        "AB",
        "Ab",
        "x2",
        "\u00b2",
        "\u0664",
        "\u00bd",
        "\u01c5",
        "\u00df",
        "\u02b0a",
    ]:
        print(
            repr(w),
            w.isdigit(),
            w.isalpha(),
            w.isalnum(),
            w.isspace(),
            w.isupper(),
            w.islower(),
            w.istitle(),
            w.isdecimal(),
            w.isnumeric(),
            w.isascii(),
        )
        print(w.title(), w.capitalize(), w.swapcase())
    print(cells("ab"), cells("abc"), cells("caf\u00e9"), "42".zfill(5), "-42".zfill(6), "+1".zfill(2), "".zfill(3))
    print(
        "banana".index("an"),
        "banana".rindex("an"),
        "banana".rfind("an"),
        "banana".rfind("x"),
        "banana".rfind("an", 0, 4),
        "banana".index("a", 2),
    )
    try:
        print("banana".index("q"))
    except ValueError as e:
        print("error", e)
    print(
        "a,b,c,d".split(",", 2),
        "a,b,c,d".rsplit(",", 1),
        "  a  b  c ".split(None, 1),
        "  a  b  c ".rsplit(None, 1),
        " a b ".rsplit(),
    )
    print(
        "a,b".split(sep=","),
        "a,b,c".split(",", maxsplit=1),
        "a b  c".split(maxsplit=1),
        "aaa".rsplit("aa"),
        "aaa".split("aa"),
    )
    print("a\nb\r\nc\n\nd".splitlines(), "a\nb\n".splitlines(True), "x".splitlines(keepends=True), "".splitlines())
    k, sep, v = "key=value=x".partition("=")
    print(k, sep, v, "abc".partition("="), "a.b.c".rpartition("."), "abc".rpartition("."))
    print(
        "test_x.py".removesuffix(".py").removeprefix("test_"),
        "abc".removesuffix(""),
        s.startswith(("he", "x")),
        s.endswith(("q", "r")),
    )
    for t in ["2.5", " 1e3 ", "-0.5", ".5", "5.", "inf", "-Infinity", "nan", "1_0.5", "1e400", "7"]:
        print(float(t))
    for t in ["", "abc", "1.2.3", "1e", "_1", "1_", "0x10", "- 1", "1 2"]:
        try:
            print(float(t))
        except ValueError as e:
            print(e)
    n = 3
    print("ab" * n, n * "xy", "z" * 0, "q" * -1, ("a" + "b") * 2)
    xs = [1, 2] * n
    ys = [0.5] * 2 + [1.5]
    names = ["a"] * 2
    grid = [[0] * 3 for _ in range(2)]
    grid[0][1] = 5
    flags = [False] * n
    flags[1] = True
    print(xs, ys, names, grid, flags, 2 * xs, len(xs * 4))
    s2 = "ab"
    s2 *= 2
    print(s2)


if __name__ == "__main__":
    main()
