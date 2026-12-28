"""C626: defaults, keywords and *args of a nested function."""


def outer() -> None:
    def helper(a: int, b: int = 2, *, flag: bool = False) -> int:
        return a * b + (100 if flag else 0)

    print(helper(3), helper(3, 4), helper(3, b=5), helper(1, flag=True))

    def total(*xs: int) -> int:
        return sum(xs)

    print(total(1, 2, 3), total())


outer()
