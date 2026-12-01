"""H4: a module with no main, but a function whose name contains 'main', still links."""


def domain(x: int) -> int:
    return x + 1


def run_it() -> int:
    return domain(2)
