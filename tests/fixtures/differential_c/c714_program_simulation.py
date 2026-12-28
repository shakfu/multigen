"""An event-driven simulation of a bank: a heap of events, queues, and statistics."""

import math
from collections import deque
from dataclasses import dataclass


class Random:
    def __init__(self, seed: int) -> None:
        self.state = seed

    def random(self) -> float:
        self.state = (self.state * 1103515245 + 12345) % 2147483648
        return self.state / 2147483648

    def exponential(self, mean: float) -> float:
        return -mean * math.log(1.0 - self.random())

    def choice(self, items: list[str]) -> str:
        return items[int(self.random() * len(items))]


@dataclass(order=True)
class Event:
    time: float
    order: int
    kind: str
    customer: int


def _less(a: Event, b: Event) -> bool:
    return a < b


def heappush(heap: list[Event], item: Event) -> None:
    heap.append(item)
    pos = len(heap) - 1
    while pos > 0:
        parent = (pos - 1) >> 1
        if not item < heap[parent]:
            break
        heap[pos] = heap[parent]
        pos = parent
    heap[pos] = item


def heappop(heap: list[Event]) -> Event:
    last = heap.pop()
    if not heap:
        return last
    top = heap[0]
    end = len(heap)
    pos = 0
    child = 1
    while child < end:
        if child + 1 < end and not heap[child] < heap[child + 1]:
            child += 1
        heap[pos] = heap[child]
        pos = child
        child = 2 * pos + 1
    heap[pos] = last
    while pos > 0:
        parent = (pos - 1) >> 1
        if not last < heap[parent]:
            break
        heap[pos] = heap[parent]
        pos = parent
    heap[pos] = last
    return top


@dataclass
class Customer:
    number: int
    arrived: float
    service: str
    started: float = 0.0
    left: float = 0.0

    @property
    def waited(self) -> float:
        return self.started - self.arrived


class Stats:
    def __init__(self) -> None:
        self.count = 0
        self.total = 0.0
        self.squares = 0.0
        self.largest = 0.0

    def add(self, x: float) -> None:
        self.count += 1
        self.total += x
        self.squares += x * x
        self.largest = max(self.largest, x)

    def mean(self) -> float:
        return self.total / self.count if self.count else 0.0

    def deviation(self) -> float:
        if self.count < 2:
            return 0.0
        return math.sqrt(max(0.0, self.squares / self.count - self.mean() ** 2))


SERVICES: dict[str, float] = {"deposit": 2.0, "withdraw": 3.0, "loan": 9.0}


class Bank:
    def __init__(self, tellers: int, seed: int) -> None:
        self.free = tellers
        self.random = Random(seed)
        self.events: list[Event] = []
        self.waiting: deque[int] = deque()
        self.customers: dict[int, Customer] = {}
        self.stats: dict[str, Stats] = {name: Stats() for name in SERVICES}
        self.now = 0.0
        self.made = 0
        self.longest = 0

    def schedule(self, delay: float, kind: str, customer: int) -> None:
        self.made += 1
        heappush(self.events, Event(self.now + delay, self.made, kind, customer))

    def arrive(self, number: int) -> None:
        self.customers[number] = Customer(number, self.now, self.random.choice(list(SERVICES)))
        self.waiting.append(number)
        self.longest = max(self.longest, len(self.waiting))

    def serve(self) -> None:
        while self.free > 0 and self.waiting:
            customer = self.customers[self.waiting.popleft()]
            customer.started = self.now
            self.free -= 1
            self.schedule(self.random.exponential(SERVICES[customer.service]), "leave", customer.number)

    def leave(self, number: int) -> None:
        customer = self.customers.pop(number)
        customer.left = self.now
        self.stats[customer.service].add(customer.waited)
        self.free += 1

    def run(self, customers: int) -> None:
        self.schedule(0.0, "arrive", 1)
        while self.events:
            event = heappop(self.events)
            self.now = event.time
            if event.kind == "arrive":
                self.arrive(event.customer)
                if event.customer < customers:
                    self.schedule(self.random.exponential(1.25), "arrive", event.customer + 1)
            else:
                self.leave(event.customer)
            self.serve()


def main() -> None:
    for tellers in (4, 5, 6):
        bank = Bank(tellers, seed=42)
        bank.run(2000)
        print(f"{tellers} tellers: {bank.now:.1f} minutes, longest queue {bank.longest}")
        for name in sorted(bank.stats):
            stats = bank.stats[name]
            print(f"  {name:<10}{stats.count:>7}{stats.mean():>9.3f}{stats.deviation():>9.3f}{stats.largest:>9.2f}")


if __name__ == "__main__":
    main()
