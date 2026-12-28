"""C458: a file read by comprehensions, list(), sorted(), join() and readlines(), and print(file=)."""


def load(path: str) -> list[str]:
    with open(path) as f:
        return [line.strip() for line in f if line.strip()]


def table(path: str) -> dict[str, int]:
    out: dict[str, int] = {}
    with open(path) as f:
        for line in f:
            key, value = line.split("=")
            out[key] = int(value)
    return out


def main() -> None:
    with open("a.txt", "w") as f:
        print("x", 1, 2.5, True, file=f)
        print(file=f)
        print("y", [1, 2], sep="|", end="!\n", file=f)
        f.writelines(["p\n", "q\n"])
    print(load("a.txt"))
    with open("b.txt", "w") as g:
        g.write("a=1\nb=22\n")
        g.flush()
    print(table("b.txt"))
    with open("a.txt") as f:
        head = f.readline()
        rest = f.readlines()
        print(repr(head), rest, len(rest))
    with open("a.txt") as f:
        print(list(f))
    with open("a.txt") as f:
        print(sorted(f))
    with open("a.txt") as f:
        n = sum(len(line) for line in f)
    with open("a.txt") as f:
        print(n, {i: s for i, s in enumerate(f)})
    with open("a.txt") as f:
        print("".join(f), any(line == "q\n" for line in ["q\n"]))
    with open("a.txt") as f:
        print(any("p" in line for line in f))
    with open("a.txt") as f:
        with open("c.txt", "w") as g:
            for line in f:
                g.write(line.upper())
    print(load("c.txt"))


if __name__ == "__main__":
    main()
