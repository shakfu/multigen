"""C31: shifts follow Python: >> floors, a negative count raises ValueError, << checks overflow.

C's >> of a count of 64 or more, and << past 63 bits, are undefined.
"""


def main() -> int:
    n: int = 62
    print(1 << n, -1 << 63, 0 << 100)
    print(-5 >> 1, 5 >> 70, -5 >> 70, -1 >> 3, 7 >> 1)
    try:
        print(1 << -n)
    except ValueError:
        print("negative shift count")
    print(1 << 63)
    return 0


if __name__ == "__main__":
    main()
