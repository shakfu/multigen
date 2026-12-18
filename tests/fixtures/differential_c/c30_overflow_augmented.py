"""C30: augmented assignment to a local and to a field checks for overflow.

C wrapped: 2**62 + 2**62 printed -9223372036854775808.
"""


class Acc:
    def __init__(self) -> None:
        self.n: int = 3


def main() -> int:
    k: int = 3
    k *= 2**61
    k -= 2**62
    k <<= 1
    print(k)
    a: Acc = Acc()
    a.n = 2**62
    a.n += 2**62 - 1
    print(a.n)
    a.n += 1
    print(a.n)
    return 0


if __name__ == "__main__":
    main()
