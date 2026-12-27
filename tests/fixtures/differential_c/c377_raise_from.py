"""C377: `raise ... from e` raises the new exception."""


def main() -> None:
    try:
        int("x")
    except ValueError as e:
        raise RuntimeError("bad") from e


if __name__ == "__main__":
    main()
