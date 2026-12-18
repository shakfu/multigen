"""C49: int ** negative int is a float in Python; C stops the program.

It raised ValueError, which a handler could catch.
"""


def main() -> int:
    n: int = -1
    print(2**3)
    try:
        print(2**n)
    except ValueError:
        print("caught")
    return 0


if __name__ == "__main__":
    main()
