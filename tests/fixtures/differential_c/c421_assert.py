"""A failed assert raises AssertionError: it can be caught, runs `finally`, and keeps earlier output."""


class Account:
    def __init__(self, name: str, balance: int) -> None:
        self.name = name
        assert balance >= 0, f"{name} starts at {balance}"
        self.balance = balance

    def withdraw(self, amount: int) -> int:
        assert amount > 0
        assert amount <= self.balance, "not enough"
        self.balance -= amount
        return self.balance


class Node:
    def __init__(self, value: int) -> None:
        self.value = value
        self.next: "Node | None" = None

    def __str__(self) -> str:
        return f"node {self.value}"


def note(text: str) -> str:
    print("message built")
    return text + "!"


def checked(n: int) -> int:
    try:
        assert n % 2 == 0, note("odd")
        return n // 2
    finally:
        print("finally", n)


def second(node: Node) -> int:
    assert node.next is not None, "no next"
    return node.next.value


def find(names: list[str], name: str) -> int:
    assert names, "empty"
    assert name in names, name
    return names.index(name)


def code(n: int) -> int:
    assert n < 3, n
    return n


def shown(node: Node, name: "str | None") -> None:
    assert node.value > 0, node
    assert node.value > 1, (node.value, "low")
    assert node.value > 2, name
    raise ValueError(node)


def main() -> None:
    account = Account("ann", 10)
    print(account.withdraw(4))
    for amount in [0, 7, 6]:
        try:
            print(account.withdraw(amount))
        except AssertionError as error:
            print("refused:", error)
    try:
        Account("bob", -1)
    except Exception as error:
        print(error)
    for n in [4, 5]:
        try:
            print(checked(n))
        except ValueError:
            print("not reached")
        except AssertionError as error:
            print(error)
    node = Node(1)
    try:
        print(second(node))
    except AssertionError as error:
        print(error)
    node.next = Node(2)
    print(second(node))
    groups: list[list[str]] = [[], ["a"], ["b", "a"]]
    for names in groups:
        try:
            print(find(names, "b"))
        except AssertionError as error:
            print("find:", error)
    try:
        print(code(2))
        print(code(3))
    except AssertionError as error:
        print(error)
    for n in range(4):
        try:
            shown(Node(n), None)
        except Exception as error:
            print("shown:", error)
    try:
        raise AssertionError("raised by name")
    except AssertionError as error:
        print(error)
    if account.balance == 0:
        assert True
    else:
        assert False, "balance"
    print("before the end")
    assert account.balance > 0, "nothing left"
    print("not printed")


if __name__ == "__main__":
    main()
