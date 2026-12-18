"""C64: names bound in try and else, and an exception raised in else."""


def parse(n: int) -> int:
    try:
        base: int = n + 1
    except ValueError:
        base = 0
    else:
        extra: int = base * 10
        print("extra", extra)
    print("base", base)
    return base


def nested(n: int) -> str:
    try:
        try:
            if n == 0:
                raise KeyError("k")
        except (ValueError, TypeError):
            return "inner"
        else:
            raise TypeError("from else")
    except (KeyError, TypeError):
        return "outer"
    return "end"


def main() -> int:
    print(parse(4))
    print(nested(0), nested(1))
    return 0


if __name__ == "__main__":
    main()
