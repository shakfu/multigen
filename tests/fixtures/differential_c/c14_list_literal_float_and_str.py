"""C14: unannotated float and str list literals keep their elements."""


def main() -> int:
    xs = [1.5, 2.5]
    names = ["a", "b", "c"]
    print(len(xs))
    print(len(names))
    return 0


if __name__ == "__main__":
    main()
