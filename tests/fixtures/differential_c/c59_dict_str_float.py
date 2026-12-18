"""C59: dict[str, float] behaves as in CPython: literals, stores, reads, items(), values(), comprehensions,
parameters and growth past the initial buckets.

It was refused: the runtime had only a string-to-int map. `list[str].append()` of a str expression
failed to build: the element was not copied into an STC cstr.
"""


def total(prices: dict[str, float]) -> float:
    t: float = 0.0
    for name, price in prices.items():
        t += price
    return t


def scaled(prices: dict[str, float], k: float) -> dict[str, float]:
    out: dict[str, float] = {}
    for name in prices:
        out[name] = prices[name] * k
    return out


def main() -> int:
    prices: dict[str, float] = {"tea": 2.5, "cake": 3.25, "jam": 0.1}
    prices["bun"] = 1.0
    prices["tea"] = 2.75
    print(len(prices), "jam" in prices, "pie" in prices, prices["cake"])
    for name, price in prices.items():
        print(name, price, f"{price:.2f}")
    for p in prices.values():
        print(p)
    print(total(prices))
    s: dict[str, float] = scaled(prices, 2.0)
    print(s["jam"], s["tea"])
    halves: dict[str, float] = {k: v / 2.0 for k, v in prices.items()}
    print(halves["cake"])
    words: list[str] = []
    for i in range(40):
        words.append("w" + str(i))
    big: dict[str, float] = {}
    for w in words:
        big[w] = 0.5
    print(len(big), big["w39"])
    try:
        print(prices["nope"])
    except KeyError:
        print("missing")
    return 0


if __name__ == "__main__":
    main()
