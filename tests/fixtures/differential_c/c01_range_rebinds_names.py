"""C1: rebinding the loop variable or the stop name in the body does not change the iteration."""


def main() -> int:
    n: int = 3
    for i in range(n):
        print(i)
        i = 10
        n = 0
    print(n)
    return 0


if __name__ == "__main__":
    main()
