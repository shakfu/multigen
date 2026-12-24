"""`return f()` in main runs f, though main's own exit status stays 0."""


def report(n: int) -> int:
    print("report", n)
    return n - n


def main() -> int:
    print("start")
    return report(3)


if __name__ == "__main__":
    main()
