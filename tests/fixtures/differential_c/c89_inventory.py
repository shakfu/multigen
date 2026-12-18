"""C89: a dataclass with a method used by a class, dict iteration, FizzBuzz joined, comprehension over items()."""

from dataclasses import dataclass


@dataclass
class Item:
    name: str
    price: float
    qty: int

    def total(self) -> float:
        return self.price * self.qty


class Inventory:
    def __init__(self, label: str) -> None:
        self.label = label
        self.count = 0
        self.value = 0.0

    def add(self, it: Item) -> None:
        self.count += it.qty
        self.value += it.total()

    def report(self) -> str:
        return f"{self.label}: {self.count} items worth {self.value:.2f}"


def cheapest(prices: dict[str, float]) -> str:
    best: str = ""
    best_price: float = 0.0
    for name, p in prices.items():
        if best == "" or p < best_price:
            best = name
            best_price = p
    return best


def fizz(n: int) -> str:
    if n % 15 == 0:
        return "FizzBuzz"
    if n % 3 == 0:
        return "Fizz"
    if n % 5 == 0:
        return "Buzz"
    return str(n)


def main() -> int:
    inv: Inventory = Inventory("store")
    a: Item = Item("pen", 1.25, 4)
    b: Item = Item("book", 12.5, 2)
    inv.add(a)
    inv.add(b)
    print(inv.report(), a.total(), b.name)
    prices: dict[str, float] = {"x": 3.5, "y": 1.25, "z": 2.0}
    print(cheapest(prices))
    out: list[str] = []
    for i in range(1, 16):
        out.append(fizz(i))
    print(" ".join(out))
    squares: dict[int, int] = {i: i * i for i in range(6)}
    evens: list[int] = [v for k, v in squares.items() if k % 2 == 0]
    print(len(evens), sum(evens))
    return 0


if __name__ == "__main__":
    main()
