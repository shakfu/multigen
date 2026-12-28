"""C609: module tables of functions, lambdas and builtins, and an alias of Callable."""

from typing import Callable

Op = Callable[[int, int], int]


def add(a: int, b: int) -> int:
    return a + b


def sub(a: int, b: int) -> int:
    return a - b


OPS: dict[str, Op] = {"+": add, "-": sub, "*": lambda a, b: a * b, "max": max, "min": min}


def pick(name: str) -> Op:
    return OPS[name]


def rpn(text: str) -> int:
    stack: list[int] = []
    for word in text.split():
        if word in OPS:
            b = stack.pop()
            a = stack.pop()
            stack.append(OPS[word](a, b))
        else:
            stack.append(int(word))
    return stack.pop()


print(rpn("3 4 + 2 *"), rpn("9 2 - 4 max"))
print(pick("-")(5, 3))
f = pick("+")
print(f(1, 2), OPS["min"](4, 2))
for name, op in OPS.items():
    print(name, op(6, 3))
pairs = [("a", add), ("s", sub)]
for name, op in pairs:
    print(name, op(8, 1))
