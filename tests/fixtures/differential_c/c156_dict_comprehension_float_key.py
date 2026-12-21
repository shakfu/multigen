"""C156: a dict comprehension with float keys is refused; C declared it with int keys and failed to build."""


def main() -> int:
    d = {x / 2: x for x in range(3)}
    print(d[0.5])
    return 0


if __name__ == "__main__":
    main()
