"""C676: wrappers that pass on *args and **kwargs, nested functions, and changes of kwargs."""

from typing import Callable


def total(*args: int, scale: int = 1, **kw: int) -> int:
    return sum(args) * scale + sum(kw.values())


def wrap(*args: int, **kw: int) -> int:
    print("wrap", len(args), sorted(kw))
    return total(*args, **kw)


def fixed(a: int, b: int, *, c: int = 0) -> int:
    return a * 100 + b * 10 + c


def pass_on(*args: int, **kw: int) -> int:
    return fixed(*args, **kw)


def config(**kw: int) -> int:
    size = kw.pop("size", 10)
    if not kw:
        return size
    if "extra" in kw:
        size += kw["extra"]
    kw["seen"] = 1
    del kw["seen"]
    return size + len(kw) + kw.get("z", 0)


def nested(n: int) -> int:
    def inner(a: int, **kw: int) -> int:
        return a + n + sum(kw.values())

    return inner(1, x=2, **{"y": 3}) + inner(**{"a": 4})


def run(f: Callable[[int], int]) -> int:
    return f(3)


class Acc:
    total = 0

    @classmethod
    def make(cls, **kw: int) -> "Acc":
        a = cls()
        a.kw = kw
        return a

    @staticmethod
    def size(**kw: str) -> int:
        return len(kw)

    def __init__(self) -> None:
        self.kw: dict[str, int] = {}

    def add(self, **kw: int) -> "Acc":
        self.kw |= kw
        return self


print(wrap(1, 2), wrap(1, x=5), wrap(1, 2, scale=3, y=1))
print(pass_on(1, 2), pass_on(3, 4, c=5))
try:
    print(pass_on(1))
except TypeError:
    print("missing")
try:
    print(pass_on(1, 2, a=3))
except TypeError:
    print("multiple")
print(config(), config(size=3), config(extra=4, z=5), config(size=1, extra=1))
print(nested(10))
print(run(lambda v: total(v, k=v)))
print(Acc().add(a=1).add(b=2, a=3).kw, Acc.make(q=1).kw, Acc.size(a="x", b="y"))
seen: list[dict[str, int]] = []
for i in range(3):
    seen.append({**{"i": i}, "sq": i * i})
print(seen, [config(size=i) for i in range(3)])
fs = {"a": 1}
fs = {**fs, "b": 2}
print(fs, total(**{**fs, "scale": 2}))
