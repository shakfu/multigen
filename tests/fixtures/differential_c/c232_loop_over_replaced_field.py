class W:
    def __init__(self) -> None:
        self.live: list[int] = [1, 2, 3]


def main() -> None:
    w: W = W()
    for a in w.live:
        w.live = [9]
        print(a)
    v: W = W()
    for b in v.live:
        v = W()
        v.live.append(3)
        print(b)


if __name__ == "__main__":
    main()
