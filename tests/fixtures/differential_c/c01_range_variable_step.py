"""C1: a variable negative step counts down."""


def main() -> int:
    k: int = -2
    for i in range(5, 0, k):
        print(i)
    return 0


if __name__ == "__main__":
    main()
