"""C639: a nested function with two definitions."""


def outer() -> int:
    if True:

        def f() -> int:
            return 1

    else:

        def f() -> int:
            return 2

    return f()


print(outer())
