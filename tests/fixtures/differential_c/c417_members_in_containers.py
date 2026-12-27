"""C417: members of IntEnum and StrEnum in lists, dicts, zip() and `in`."""

from enum import IntEnum, StrEnum


class L(IntEnum):
    A = 1
    B = 2


class C(StrEnum):
    R = "r"
    G = "g"


def grade(n: int, s: str) -> str:
    if n in (L.A, L.B) and s in [C.R, C.G]:
        return "known"
    return "other"


def main() -> None:
    x, c = L.A, C.G
    print(grade(1, "r"), grade(3, "r"), x in (L.A, L.B), x in (1, 5), c in {"g", "h"}, c not in {C.R}, x in {L.B, 3})
    for i, m in enumerate(L):
        print(i, m, m + i)
    for m, k in zip(L, C):
        print(m, k, k + str(m))
    rows: list[list[L]] = [[L.A, L.B], [L.B]]
    print(rows, [sum(r) for r in rows], [max(r) for r in rows])
    d: dict[C, L] = {C.R: L.A}
    d[c] = L.B
    print(d, sum(d.values()), max(d, key=lambda q: d[q]), sorted(d), sorted(d.items()))
    for q, v in d.items():
        print(q, v, v * 2, q.title())
    m2: L | None = d.get(C.R)
    if m2 is not None:
        print(m2 + 1)
    print(L.A if x > 1 else L.B, (L.A + L.B) * x)


main()
