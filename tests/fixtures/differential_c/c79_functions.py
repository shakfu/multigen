"""C79: recursion, mutual recursion, str building, list parameters mutated in place, None returns."""


def fib(n: int) -> int:
    if n < 2:
        return n
    return fib(n - 1) + fib(n - 2)


def is_even(n: int) -> bool:
    if n == 0:
        return True
    return is_odd(n - 1)


def is_odd(n: int) -> bool:
    if n == 0:
        return False
    return is_even(n - 1)


def greet(name: str, times: int) -> str:
    out: str = ""
    for _ in range(times):
        out += "hi " + name + " "
    return out.strip()


def total(xs: list[int]) -> int:
    t: int = 0
    for x in xs:
        t += x
    return t


def mutate(xs: list[int]) -> None:
    xs.append(99)
    xs[0] = -1


def scale(v: float, factor: float) -> float:
    return v * factor


def nothing() -> None:
    return


def main() -> int:
    print(fib(15), is_even(10), is_odd(7), greet("bob", 2))
    xs: list[int] = [1, 2, 3]
    print(total(xs))
    mutate(xs)
    print(len(xs), xs[0], xs[3], total(xs))
    print(scale(2.0, 3.0), scale(1.5, 1.5))
    nothing()
    print(total([4, 5]), fib(fib(5)))
    return 0


if __name__ == "__main__":
    main()
