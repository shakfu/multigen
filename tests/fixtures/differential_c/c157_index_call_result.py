"""C157: indexing a call's result is refused; C applied [] to the returned struct."""


def main() -> int:
    s: str = "ab cd"
    r = s.split()[1]
    print(r)
    return 0


if __name__ == "__main__":
    main()
