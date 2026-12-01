"""C14: an unannotated list literal keeps its elements when vec_int is already declared."""


def main() -> int:
    ys: list[int] = [9]
    xs = [1, 2, 3]
    print(len(xs))
    return 0


if __name__ == "__main__":
    main()
