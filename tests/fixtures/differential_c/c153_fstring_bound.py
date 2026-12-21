"""C153: an f-string bound to an unannotated name is a str."""


def main() -> int:
    n: int = -7
    x: float = 2.5
    r = f"<{n}>"
    t = f"<{x:.2f}>"
    print(r, t, len(r))
    return 0


if __name__ == "__main__":
    main()
