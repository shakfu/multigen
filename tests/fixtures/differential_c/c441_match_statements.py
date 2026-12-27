"""C441: match: subjects that are calls, fields and literals, inside loops and try."""


class Box:
    def __init__(self, items: list[int]) -> None:
        self.items = items
        self.n = 0

    def next(self) -> int:
        self.n += 1
        return self.n


class Node:
    def __init__(self, v: int, next: "Node | None" = None) -> None:
        self.v = v
        self.next = next


def walk(n: Node | None) -> int:
    total = 0
    while n is not None:
        match n:
            case Node(v=1, next=None):
                return total + 100
            case Node(v=v, next=Node(v=w) as m) if w > v:
                total += w
                n = m
            case Node(next=nx):
                total += 1
                n = nx
    return total


def main() -> None:
    b = Box([1, 2, 3])
    for _ in range(3):
        match b.next():
            case 1:
                print("one")
            case 2 | 3 as k:
                print("k", k)
    match b.items:
        case [a, *r]:
            b.items = r
            print(a, r, b.items)
    match b:
        case Box(items=[p, q], n=3):
            print(p, q)
    print(walk(Node(3, Node(5, Node(2, Node(1))))), walk(Node(4)))
    match [1, 2], "ab":
        case [x, y], s:
            print(x, y, s)
    match (1, "z"):
        case (int(i), str(j)) as pair:
            print(i, j, pair)
    match [b.n, 4]:
        case [3, z]:
            print("z", z)
    match {"k": ["v", "w"]}:
        case {"k": [*vs]}:
            print(vs)
    match len("abc"):
        case 1 | 2:
            print("few")
        case (3 | 4) as c if c == 4:
            print("four")
        case _ if b.n > 2:
            print("guard only")


main()


def gen(n: int) -> int:
    try:
        match n:
            case 0:
                raise ValueError("zero")
            case x if 10 // x > 3:
                return x
            case _:
                return -1
    except ValueError as e:
        print(e)
    finally:
        print("done")
    return 9


def s(words: list[str]) -> dict[str, int]:
    out: dict[str, int] = {}
    for w in words:
        match w.split("="):
            case [k, v] if v.isdigit():
                out[k] = int(v)
            case [k]:
                out[k] = 0
            case parts:
                print("bad", parts)
    return out


print(gen(0), gen(2), gen(5))
print(s(["a=1", "b", "c=x", "d=1=2"]))
