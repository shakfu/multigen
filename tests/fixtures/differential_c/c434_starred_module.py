"""C434: a starred target at module level."""

xs = [3, 4, 5]
first, *rest = xs
print(first, rest)


def f() -> int:
    return len(rest)


print(f())
