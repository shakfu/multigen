"""C124: an int in a float annotated assignment is refused; CPython keeps the int."""


def main() -> int:
    x: float = 1
    print(x, f"{x}", str(x))
    return 0


if __name__ == "__main__":
    main()
