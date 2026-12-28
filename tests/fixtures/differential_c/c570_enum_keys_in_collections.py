from collections import Counter, defaultdict, deque
from enum import Enum


class C(Enum):
    R = 1
    G = 2


def main() -> None:
    c = Counter([C.R, C.G, C.R])
    print(c[C.R], c.most_common(1)[0][0].name)
    d: defaultdict[C, list[int]] = defaultdict(list)
    d[C.G].append(1)
    print(d[C.G], d[C.R])
    s = 0
    for k, v in c.items():
        s += k.value * v
    print(s)


main()
