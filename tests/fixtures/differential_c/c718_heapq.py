import heapq as hq
from dataclasses import dataclass
from heapq import heappop as take
from typing import NamedTuple


@dataclass(order=True)
class Job:
    rank: int
    name: str = "j"


class Task:
    def __init__(self, n: int, s: str) -> None:
        self.n = n
        self.s = s

    def __lt__(self, other: "Task") -> bool:
        return self.n < other.n


class Move(NamedTuple):
    cost: float
    to: str


class Queue:
    def __init__(self) -> None:
        self.items = []
        self.count = 0

    def put(self, rank: int, name: str) -> None:
        hq.heappush(self.items, (rank, self.count, name))
        self.count += 1

    def get(self) -> str:
        rank, _, name = hq.heappop(self.items)
        return f"{name}{rank}"


def rand(state: list[int], n: int) -> int:
    state[0] = (state[0] * 1103515245 + 12345) % 2147483648
    return (state[0] >> 8) % n


def shortest(graph: dict[str, dict[str, float]], start: str) -> dict[str, float]:
    best = {start: 0.0}
    heap = [(0.0, start)]
    while heap:
        cost, node = hq.heappop(heap)
        if cost > best[node]:
            continue
        for near, step in graph[node].items():
            total = cost + step
            if near not in best or total < best[near]:
                best[near] = total
                hq.heappush(heap, (total, near))
    return best


def main() -> None:
    state = [7]
    xs = [rand(state, 50) for _ in range(40)]
    hq.heapify(xs)
    print(xs)
    ys: list[int] = []
    for i in range(300):
        k = rand(state, 6)
        if k < 2 or not ys:
            hq.heappush(ys, rand(state, 100))
        elif k == 2:
            print(hq.heappop(ys), end=" ")
        elif k == 3:
            print(hq.heapreplace(ys, rand(state, 100)), end=" ")
        elif k == 4:
            print(hq.heappushpop(ys, rand(state, 100)), end=" ")
        else:
            hq.heappush(ys, -rand(state, 9))
    print(ys)
    print(hq.nsmallest(3, xs), hq.nlargest(3, xs), hq.nlargest(0, xs), hq.nsmallest(-2, xs), hq.nlargest(99, ys[:5]))
    words = ["pear", "fig", "apple", "kiwi", "date", "plum"]
    print(hq.nlargest(2, words, key=len), hq.nsmallest(3, words, key=lambda w: (len(w), w)), hq.nsmallest(1, words))
    print(hq.nsmallest(len(words) - 4, (w.upper() for w in words)))
    jobs: list[Job] = []
    for r in (3, 1, 2, 1):
        hq.heappush(jobs, Job(r, f"n{r}"))
    print(jobs, take(jobs), [take(jobs).rank for _ in range(3)])
    tasks: list[Task] = [Task(rand(state, 5), str(i)) for i in range(20)]
    hq.heapify(tasks)
    print([t.s for t in tasks])
    while tasks:
        t = take(tasks)
        print(t.n, t.s, end=";")
    print()
    texts: list[str] = []
    for w in words:
        hq.heappush(texts, w)
    print(hq.heappushpop(texts, "aaa"), hq.heapreplace(texts, "zzz"), texts, texts[0])
    moves = [Move(2.5, "b"), Move(1.5, "z"), Move(1.5, "a")]
    hq.heapify(moves)
    print(moves[0], hq.heappop(moves).to, len(moves))
    q = Queue()
    for i, name in enumerate(["low", "high", "mid", "high2"]):
        q.put([9, 1, 5, 1][i], name)
    print(q.get(), q.get(), q.get(), q.get())
    print(shortest({"a": {"b": 1.5, "c": 4.0}, "b": {"c": 2.0, "d": 7.5}, "c": {"d": 1.0}, "d": {}}, "a"))
    empty: list[int] = []
    print(hq.heappushpop(empty, 3), empty)
    try:
        hq.heappop(empty)
    except IndexError as e:
        print("error", e)
    try:
        hq.heapreplace(empty, 1)
    except IndexError as e:
        print("error", e)


main()
