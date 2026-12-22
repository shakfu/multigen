"""C198: string temporaries are freed once used; f-string fields and concat operands run in order."""


class Counter:
    def __init__(self) -> None:
        self.n: int = 0


def bump(c: Counter, label: str) -> str:
    c.n += 1
    return f"{label}{c.n}"


def plain(c: Counter, label: str) -> str:
    c.n += 10
    return label


def main() -> None:
    c: Counter = Counter()
    print(f"{bump(c, 'a')} {bump(c, 'b')} {plain(c, 'c')} {c.n}")
    print(bump(c, "x") + bump(c, "y"), bump(c, "z") + "!" + str(c.n))
    s: str = f"{bump(c, 'p')}-{str(7)}-{1.5}-{True}"
    t: str = s + "|" + f"{3 * 4}"
    print(s, t, len(t))
    for i in range(3):
        print(f"[{f'{i}{bump(c, str(i))}'}]", "q" + str(i * 2), str(i) + str(i))
        print(plain(c, "w") + plain(c, "v"), c.n)
        if bump(c, "e") == f"e{c.n}" and bump(c, "m")[:1] in t:
            print("matched", c.n)
        print(len(f"{i}" + bump(c, "l")), bump(c, "a") < bump(c, "b"), c.n)


if __name__ == "__main__":
    main()
