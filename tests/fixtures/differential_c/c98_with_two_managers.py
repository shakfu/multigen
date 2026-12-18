"""C98: two context managers in one with are refused."""


def main() -> int:
    with open("c98a.txt", "w") as a, open("c98b.txt", "w") as b:
        a.write("a")
        b.write("b")
    return 0


if __name__ == "__main__":
    main()
