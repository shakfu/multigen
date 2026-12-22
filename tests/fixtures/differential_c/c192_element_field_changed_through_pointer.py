"""C192: a field of a list element copied, then resized through a pointer to that element."""


class B:
    def __init__(self) -> None:
        self.items: list[int] = []


def main() -> None:
    bs: list[B] = [B()]
    p: B = bs[0]
    ys: list[int] = p.items
    bs[0].items.append(1)
    print(len(ys))


if __name__ == "__main__":
    main()
