"""C4: the else block of a for loop runs when the loop ends without break."""


def main() -> int:
    for i in range(2):
        pass
    else:
        print("else")
    return 0


if __name__ == "__main__":
    main()
