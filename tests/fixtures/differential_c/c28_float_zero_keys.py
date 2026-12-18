"""C28: 0.0 and -0.0 are one dict key and one set element, as they compare equal.

STC hashed a double's bytes, so the two zeros landed in different buckets.
"""


def main() -> int:
    d: dict[float, int] = {}
    d[0.0] = 1
    d[-0.0] = 2
    d[2.5] = 3
    print(len(d), d[0.0])
    for k, v in d.items():
        print(k, v)
    s: set[float] = {0.0, -0.0, 1.5}
    print(len(s), -0.0 in s)
    return 0


if __name__ == "__main__":
    main()
