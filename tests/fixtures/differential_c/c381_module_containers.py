"""C381: module variables that hold lists, dicts, sets and tuples."""

PRIMES: list[int] = [2, 3, 5]
NAMES = ["a", "b"]
TABLE: dict[str, int] = {"a": 1, "b": 2}
SEEN: set[int] = set()
PAIR = (1, "one")


def total() -> int:
    return sum(PRIMES)


def main() -> None:
    print(PRIMES, NAMES, TABLE, PAIR)
    SEEN.add(3)
    TABLE["c"] = 5
    for p in PRIMES:
        print(p)
    for k, v in TABLE.items():
        print(k, v)
    print(total(), sorted(SEEN), len(NAMES), "a" in NAMES)


if __name__ == "__main__":
    main()
