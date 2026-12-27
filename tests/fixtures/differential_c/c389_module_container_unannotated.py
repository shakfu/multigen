"""C389: an empty module list needs an annotation."""

xs = []


def main() -> None:
    xs.append(1)
    print(xs)


if __name__ == "__main__":
    main()
