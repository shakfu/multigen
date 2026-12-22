"""C189: list[P], dict[str, D] and dict[int, P]: elements are shared objects, changed through any name."""

from dataclasses import dataclass


class P:
    def __init__(self, x: int) -> None:
        self.x: int = x

    def bump(self) -> None:
        self.x += 1


@dataclass
class Item:
    name: str
    qty: int


def total(ps: list[P]) -> int:
    t: int = 0
    for p in ps:
        t += p.x
    return t


def make(n: int) -> list[P]:
    out: list[P] = []
    for i in range(n):
        out.append(P(i))
    return out


def main() -> None:
    ps: list[P] = make(3)
    for p in ps:
        p.x += 10
    q: P = ps[1]
    q.x = 0
    ps[2].bump()
    print(ps[0].x, ps[1].x, ps[2].x, len(ps), total(ps))
    ps[0] = P(99)
    print(ps[0].x, q.x)
    last: P = ps.pop()
    print(last.x, len(ps))
    items: list[Item] = [Item("a", 1), Item("b", 2)]
    items.append(Item("c", 3))
    print(sum([it.qty for it in items]), items[-1].name)
    names: list[str] = [it.name for it in items if it.qty > 1]
    print(names)
    by_name: dict[str, Item] = {}
    for it in items:
        by_name[it.name] = it
    by_name["a"].qty = 50
    print(items[0].qty, len(by_name), "b" in by_name)
    by_id: dict[int, P] = {}
    by_id[7] = q
    by_id[7].x = 5
    print(q.x)
    for k, v in by_name.items():
        print(k, v.qty)
    built: list[P] = [P(i * i) for i in range(4)]
    print(built[3].x, bool(built))
    for v2 in by_id.values():
        print(v2.x)
    print(by_name.get("zz", items[1]).name)


if __name__ == "__main__":
    main()
