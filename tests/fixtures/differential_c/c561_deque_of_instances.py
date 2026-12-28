from collections import deque


class Item:
    def __init__(self, n: int) -> None:
        self.n = n
        self.back: deque[Item] = deque()

    def __repr__(self) -> str:
        return f"I{self.n}"


def main() -> None:
    q: deque[Item] = deque()
    for i in range(5):
        it = Item(i)
        it.back.append(it)
        q.append(it)
    print(q, q[2] in q, q.index(q[3]))
    q.remove(q[1])
    q.rotate(1)
    x = q.pop()
    print(q, x, x.back)
    q.clear()
    print(q)


main()
