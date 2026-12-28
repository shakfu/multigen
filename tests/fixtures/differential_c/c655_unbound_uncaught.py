"""C655: an uncaught UnboundLocalError ends the program with exit code 1."""


def find(xs: list[int], want: int) -> int:
    for i, x in enumerate(xs):
        if x == want:
            at = i
    return at


print(find([1, 2, 3], 3))
print(find([1, 2, 3], 4))
