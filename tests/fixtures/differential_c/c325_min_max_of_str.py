"""C325: min() and max() of strings, and of lists, sets, dicts and characters of them."""


class P:
    def __init__(self, n: str) -> None:
        self.n = n


def g(xs: list[str]) -> str:
    print("g")
    xs[0] = "zzz"
    return "m"


def main() -> None:
    w = ["pear", "apple", "zoo", "fig"]
    a = min(w)
    b = max(w)
    w[1] = "new"
    w[2] = "k"
    print(a, b, min("q", "b", "c"), max(a, b), min(a, "zz" + b))
    print(min("hello"), max("hello"), min({"z", "y"}), max({"k": 1, "l": 2}))
    print(min(w[0], g(w)), w)
    print(min([x.upper() for x in w]), len(max(w)), max(w)[0], max(w).upper())
    p = P(min(w))
    q = [max(w), min(w)]
    w.clear()
    print(p.n, q, max("é", "z"))
    try:
        print(min(w))
    except ValueError as e:
        print("empty")
    best = ""
    for t in ["a", "c", "b"]:
        best = max(best, t)
    print(best, f"{min(best, 'x')}", min(best, "a") == "a")
    print(min(w + ["r"]), max("a b c".split()))


if __name__ == "__main__":
    main()
