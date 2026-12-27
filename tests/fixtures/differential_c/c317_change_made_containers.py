"""C317: a container that a call returns is changed without a name; the change shows if another name holds it."""


class Bag:
    def __init__(self, name: str) -> None:
        self.name: str = name
        self.nums: list[int] = [1, 2, 3]
        self.ages: dict[str, int] = {"a": 1}

    def shared(self) -> list[int]:
        return self.nums


def same(xs: list[int]) -> list[int]:
    print("same")
    return xs


def ages(bag: Bag) -> dict[str, int]:
    print("ages")
    return bag.ages


def first(bags: list[Bag]) -> Bag:
    print("first")
    return bags[0]


def new_row(n: int) -> list[int]:
    print("new_row")
    return [n, n]


def value(n: int) -> int:
    print("value", n)
    return n


def replace(bag: Bag) -> int:
    bag.nums = [7, 7, 7]
    return 1


def main() -> None:
    xs = [3, 1, 2]
    same(xs).append(value(4))
    same(xs)[value(0)] = value(9)
    same(xs)[value(1)] += value(5)
    del same(xs)[2]
    same(xs).sort()
    same(xs).extend(new_row(6)[1:])
    print(xs, same(xs).pop(), xs)

    bags = [Bag("p"), Bag("q")]
    first(bags).shared().append(4)
    first(bags).nums[value(0)] = value(8)
    first(bags).name += "!"
    ages(bags[0])["b"] = value(2)
    ages(bags[0])["a"] += value(3)
    ages(bags[0]).update({"c": 5})
    del ages(bags[0])["b"]
    print(bags[0].name, bags[0].nums, bags[0].ages, bags[1].nums)

    held = bags[0].nums
    bags[0].nums[1] += replace(bags[0])
    print(held, bags[0].nums, sum(first(bags).nums), sorted(first(bags).nums)[0])
    new_row(1).append(2)
    new_row(1)[0] = 3


if __name__ == "__main__":
    main()
