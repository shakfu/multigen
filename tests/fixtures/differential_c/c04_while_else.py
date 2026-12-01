"""C4: the else block of a while loop runs when the loop ends without break."""


def main() -> int:
    n: int = 0
    while n < 3:
        n += 1
    else:
        print("else")
    print(n)
    return 0


if __name__ == "__main__":
    main()
