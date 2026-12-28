"""C611: nested functions that call themselves and each other."""


def outer(xs: list[int]) -> int:
    total = 0
    seen: dict[int, int] = {}

    def visit(i: int) -> None:
        nonlocal total
        if i >= len(xs):
            return
        total += xs[i]
        seen[xs[i]] = i
        visit(i + 1)

    def even(n: int) -> bool:
        return n == 0 or odd(n - 1)

    def odd(n: int) -> bool:
        return n != 0 and even(n - 1)

    visit(0)
    print(seen, even(10), odd(7), even(3))
    return total


def perms(items: list[str]) -> list[str]:
    out: list[str] = []

    def go(prefix: str, rest: list[str]) -> None:
        if not rest:
            out.append(prefix)
            return
        for i in range(len(rest)):
            go(prefix + rest[i], rest[:i] + rest[i + 1 :])

    go("", items)
    return out


print(outer([1, 2, 3]))
print(perms(["a", "b", "c"]))
