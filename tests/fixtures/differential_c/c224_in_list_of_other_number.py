"""C224: `x in xs` compares numbers without converting them.

C searched a list[int] for int(2.5), so `2.5 in [2, 3]` was true.
"""


def main() -> int:
    xs: list[int] = [2, 3]
    print(2.5 in xs)
    return 0


if __name__ == "__main__":
    main()
