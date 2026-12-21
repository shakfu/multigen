"""C151: & | ^ on two bools give a bool, printed True or False; with an int they give an int."""


def flag() -> bool:
    return True


def main() -> int:
    a: bool = False
    r = a | flag()
    print(r, a & flag(), a ^ flag(), flag() & 3)
    return 0


if __name__ == "__main__":
    main()
