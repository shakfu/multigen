"""C251: a container type that only a return annotation names."""


def no_floats() -> list[float]:
    return []


def no_prices() -> dict[str, float]:
    return {}


def words(s: str) -> list[str]:
    return s.split()


def main() -> int:
    print(no_floats(), no_prices(), words("a b"))
    return 0


if __name__ == "__main__":
    main()
