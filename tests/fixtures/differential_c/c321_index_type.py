"""C321: a list index of another type than int is refused; the C did not compile."""


def main() -> None:
    xs = [1, 2]
    print(xs["a"])


if __name__ == "__main__":
    main()
