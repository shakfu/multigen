"""C329: zip() over reversed() is refused where the loop changes the list: Python reads it as it changes."""


def main() -> None:
    xs = [1, 2, 3, 4]
    for a, b in zip([1, 2, 3, 4], reversed(xs)):
        xs.pop(0)
        print(a, b)


if __name__ == "__main__":
    main()
