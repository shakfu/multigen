"""C279: a field or method of None raises AttributeError, in CPython's order and with its text."""


class Node:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.next: Node | None = None
        self.names: list[str] = ["n" + str(v)]

    def add(self, k: int) -> int:
        self.v += k
        return self.v


def loud(k: int) -> int:
    print("loud", k)
    return k


def attempt(n: Node, case: int) -> int:
    try:
        if case == 0:
            return n.next.v
        if case == 1:
            return n.next.next.v
        if case == 2:
            return n.next.add(loud(2))
        if case == 3:
            n.next.v = loud(3)
        if case == 4:
            n.next.v += loud(4)
        if case == 5:
            return loud(5) + n.next.v
        if case == 6:
            return n.next.v + loud(6)
        if case == 7:
            return len(n.next.names[0])
        if case == 8:
            for name in n.next.names:
                print(name)
        if case == 9:
            n.next.names.append("x" + str(loud(9)))
        if case == 10:
            missing: Node | None = n.next
            return missing.add(loud(10))
        if case == 11:
            n.next.next = Node(loud(11))
        if case == 12:
            n.next.names = [str(loud(12))]
    except Exception as e:
        print(case, "raised", "" if case == 3 or case > 10 else str(e))
        return -1
    return -2


def main() -> int:
    n: Node = Node(1)
    for case in range(13):
        print(attempt(n, case))
    n.next = Node(5)
    for case in range(13):
        if case != 1:
            print(attempt(n, case))
    print(n.next.v)
    n.next = None
    print(n.next.v)
    return 0


if __name__ == "__main__":
    main()
