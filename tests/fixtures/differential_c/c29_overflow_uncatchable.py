"""C29: an int result beyond 64 bits stops the program; try/except cannot catch it.

C ints are 64-bit (docs/dev/semantic-contracts.md). Python would print the exact product, so a
handler that ran would print a value Python never prints.
"""


def main() -> int:
    a: int = 2**62
    b: int = 0
    print(a)
    try:
        b = a * 4
    except:
        print("caught")
    print(b)
    return 0


if __name__ == "__main__":
    main()
