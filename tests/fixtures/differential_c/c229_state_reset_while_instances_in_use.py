class A:
    def __init__(self, v: int) -> None:
        self.v: int = v
        self.items: list["A"] = []
        self.nums: list[int] = [v, v + 1]

    def total(self) -> int:
        return self.v + sum(self.nums)

    def shrink(self, owner: list["A"]) -> int:
        owner.pop(0)
        return self.total()


class World:
    def __init__(self) -> None:
        self.live: list[A] = []
        self.best: A = A(0)
        self.log: list[str] = []

    def step(self, i: int) -> None:
        a: A = A(i)
        self.live.append(a)
        if a.v > self.best.v:
            self.best = a
        if len(self.live) > 3:
            old: A = self.live.pop(0)
            self.log.append("drop " + str(old.v))

    def reset(self) -> int:
        n: int = len(self.live)
        self.live = []
        self.best = A(-1)
        return n


def consume(w: World, a: A) -> int:
    w.reset()
    return a.total()


def use_nums(w: World, xs: list[int]) -> int:
    w.reset()
    return sum(xs)


def main() -> None:
    w: World = World()
    for i in range(1, 8):
        w.step(i)
    print([a.v for a in w.live], w.best.v, w.log)
    print(consume(w, w.best), w.best.v, len(w.live))
    w.step(20)
    for i in range(3):
        w.step(i + 30)
    print(w.live[0].shrink(w.live), len(w.live))
    print(w.live[0].v + w.live[0].shrink(w.live) + w.reset())
    for i in range(3):
        w.step(i + 40)
    for a in w.live[:]:
        for b in a.nums:
            w.reset()
            print(a.v, b)
    for i in range(3):
        w.step(i + 50)
    for n in w.best.nums[:]:
        w.reset()
        print(n)
    w.step(3)
    snap: list[A] = w.live[:]
    pairs: list[int] = [a.v + consume(w, a) for a in snap]
    print(pairs)
    print(sum(consume(w, A(k)) for k in range(3)))
    w.step(9)
    while consume(w, w.best) > 0:
        print("again")
        w.best = A(-3)
    if w.best.v < consume(w, w.best):
        print("less")
    elif consume(w, w.best) == w.best.v * 3 + 1:
        print("elif", w.best.v)
    x: A = w.best
    y: A = x if w.reset() > 5 else w.best
    print(x is y, y.v)
    k: int = 0
    a2: A = A(5)
    while k < 3:
        a2.items.append(A(k))
        a2 = a2.items[0]
        k += 1
    print(a2.v, a2.total(), len(a2.items))


if __name__ == "__main__":
    main()
