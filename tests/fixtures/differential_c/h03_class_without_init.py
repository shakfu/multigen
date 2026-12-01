"""H3: a class without __init__ is constructible."""


class E:
    def one(self) -> int:
        return 1


def main() -> int:
    e: E = E()
    print(e.one())
    return 0


if __name__ == "__main__":
    main()
