"""C82: classes with methods and early returns, dataclasses with methods and ==, NamedTuple."""

from dataclasses import dataclass
from typing import NamedTuple


class Account:
    def __init__(self, owner: str, balance: int) -> None:
        self.owner = owner
        self.balance = balance
        self.ops = 0

    def deposit(self, amount: int) -> None:
        self.balance += amount
        self.ops += 1

    def withdraw(self, amount: int) -> bool:
        if amount > self.balance:
            return False
        self.balance -= amount
        self.ops += 1
        return True

    def summary(self) -> str:
        return f"{self.owner}: {self.balance} ({self.ops} ops)"


class Savings:
    def __init__(self, owner: str, balance: int, rate: float) -> None:
        self.owner = owner
        self.balance = balance
        self.ops = 0
        self.rate = rate

    def deposit(self, amount: int) -> None:
        self.balance += amount

    def interest(self) -> float:
        return self.balance * self.rate


@dataclass
class Point:
    x: int
    y: int

    def norm1(self) -> int:
        return abs(self.x) + abs(self.y)


class Pair(NamedTuple):
    a: int
    b: str


def move(p: Point, dx: int) -> Point:
    return Point(p.x + dx, p.y)


def main() -> int:
    acc: Account = Account("ann", 10)
    acc.deposit(5)
    summ: str = acc.summary()
    print(acc.withdraw(100), acc.withdraw(3), summ, acc.ops)
    sv: Savings = Savings("bo", 200, 0.05)
    sv.deposit(100)
    print(sv.balance, sv.interest(), sv.owner)
    p: Point = Point(3, -4)
    q: Point = move(p, 2)
    print(p.x, q.x, q.norm1(), p == Point(3, -4))
    pr: Pair = Pair(1, "one")
    print(pr.a, pr.b)
    return 0


if __name__ == "__main__":
    main()
