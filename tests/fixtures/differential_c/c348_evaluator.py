"""C348: an expression evaluator and simplifier over a class hierarchy."""


class Expr:
    def eval(self, env: dict[str, int]) -> int:
        raise NotImplementedError()

    def __str__(self) -> str:
        return "?"


class Num(Expr):
    def __init__(self, v: int) -> None:
        self.v = v

    def eval(self, env: dict[str, int]) -> int:
        return self.v

    def __str__(self) -> str:
        return str(self.v)


class Var(Expr):
    def __init__(self, name: str) -> None:
        self.name = name

    def eval(self, env: dict[str, int]) -> int:
        if self.name not in env:
            raise KeyError(self.name)
        return env[self.name]

    def __str__(self) -> str:
        return self.name


class Bin(Expr):
    def __init__(self, op: str, l: Expr, r: Expr) -> None:
        self.op = op
        self.l = l
        self.r = r

    def eval(self, env: dict[str, int]) -> int:
        a = self.l.eval(env)
        b = self.r.eval(env)
        if self.op == "+":
            return a + b
        if self.op == "*":
            return a * b
        return a // b

    def __str__(self) -> str:
        return f"({self.l} {self.op} {self.r})"


def simplify(e: Expr) -> Expr:
    if isinstance(e, Bin):
        l = simplify(e.l)
        r = simplify(e.r)
        if isinstance(l, Num) and isinstance(r, Num):
            return Num(Bin(e.op, l, r).eval({}))
        return Bin(e.op, l, r)
    return e


def main() -> None:
    e: Expr = Bin("+", Bin("*", Num(3), Num(4)), Var("x"))
    print(e, simplify(e), e.eval({"x": 5}))
    try:
        e.eval({})
    except KeyError as err:
        print("missing", err)
    try:
        Bin("/", Num(1), Num(0)).eval({})
    except ZeroDivisionError as err:
        print("zero")
    try:
        Expr().eval({})
    except NotImplementedError:
        print("abstract")


if __name__ == "__main__":
    main()
