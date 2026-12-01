"""C1: a zero step computed at run time raises ValueError."""


def main() -> int:
    k: int = 0
    print("before")
    for i in range(0, 3, k):
        print(i)
    return 0


if __name__ == "__main__":
    main()
