"""C389: an empty module list takes its type from what is appended."""

xs = []


def main() -> None:
    xs.append(1)
    print(xs)


if __name__ == "__main__":
    main()
