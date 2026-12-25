"""C214: a bare `dict` takes its types from a store keyed by a loop target.

The scan for the store ran before the loop, so the target had no type and the program was refused.
"""


def part1() -> int:
    d: dict = {}
    for i in range(3):
        d[str(i)] = [i, i + 1]
    d["0"].append(4)
    print(d)
    e: dict = {}
    for i in range(3):
        e[i] = i > 1
    print(e)
    return 0


def main() -> int:
    part1()
    return 0


if __name__ == "__main__":
    main()
