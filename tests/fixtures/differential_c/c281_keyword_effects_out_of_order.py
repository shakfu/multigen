"""C281: keyword arguments that print, given in another order than the parameters, are refused."""


def loud(n: int) -> int:
    print("loud", n)
    return n


def f(a: int, b: int) -> int:
    return a - b


def main() -> None:
    print(f(b=loud(1), a=loud(2)))


if __name__ == "__main__":
    main()
