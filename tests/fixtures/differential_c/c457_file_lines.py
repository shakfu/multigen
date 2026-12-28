"""C457: loops over a file: break, continue, the last line kept, nested and repeated."""

import sys as system


def gen(path: str) -> list[int]:
    out: list[int] = []
    with open(path) as f:
        next_id: int = 0
        for line in f:
            if line.startswith("#"):
                continue
            for part in line.strip().split(","):
                if part == "":
                    break
                out.append(int(part) + next_id)
            next_id += 1
    return out


def first_match(path: str, key: str) -> str | None:
    with open(path) as f:
        for number, line in enumerate(f, 1):
            if key in line:
                return f"{number}: {line.strip()}"
    return None


def last(path: str) -> str:
    line = "none"
    with open(path) as f:
        for line in f:
            pass
    return line


def twice(path: str) -> int:
    n: int = 0
    with open(path) as f:
        for line in f:
            n += len(line)
        for line in f:
            n += 1000
    with open(path) as f:
        for line in f:
            with open(path) as g:
                for line2 in g:
                    n += len(line2) * len(line)
    return n


def main() -> None:
    with open("n.csv", "w") as out:
        out.write("# head\n1,2\n\n3,é\n".replace("é", "4"))
    print(gen("n.csv"))
    print(first_match("n.csv", "3"), first_match("n.csv", "zz"))
    print(repr(last("n.csv")), twice("n.csv"))
    with open("e.txt", "w") as out:
        pass
    print(last("e.txt"), gen("e.txt"))
    print("warn", 1, [1, 2], "é", file=system.stderr, end="")
    print(sep="", file=system.stderr)
    print("a", file=None)
    with open("n.csv") as f:
        for line in f:
            try:
                print(int(line))
            except ValueError as e:
                print(e)
                continue
            finally:
                print("-")


main()
