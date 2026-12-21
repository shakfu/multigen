"""C150: indexing a list literal is refused; C emitted a C array index on a struct."""


def main() -> int:
    r = [3, 1, 2][1]
    print(r)
    return 0


if __name__ == "__main__":
    main()
