"""C736: a RecursionError that nothing catches ends the program with status 1."""


def f(n: int) -> int:
    return f(n + 1) + 1


print("start")
print(f(0))
