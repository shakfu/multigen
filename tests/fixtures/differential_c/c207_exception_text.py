"""C207: `except X as e` gives str(e), for raised exceptions and for those the runtime raises."""


class Job:
    def __init__(self) -> None:
        self.last: str = ""
        self.log: list[str] = []

    def run(self, n: int) -> None:
        try:
            raise ValueError("job " + str(n))
        except ValueError as e:
            self.last = str(e)
            self.log.append(str(e))


def describe(n: int) -> str:
    try:
        if n == 0:
            raise ValueError(f"zero {n}")
        if n == 1:
            raise KeyError("it's")
        if n == 2:
            raise RuntimeError(n * 2.5)
        if n == 3:
            raise TypeError()
    except ValueError as e:
        return str(e)
    except (KeyError, RuntimeError) as e:
        return f"<{e}>"
    except Exception as e:
        return "[" + str(e) + "]"
    return "none"


def collect() -> str:
    out = ""
    for i in range(5):
        try:
            raise RuntimeError("r" + str(i))
        except RuntimeError as e:
            if i == 1:
                continue
            if i == 3:
                break
            out += str(e)
    return out


def nested() -> None:
    try:
        raise ValueError("outer")
    except ValueError as e:
        try:
            raise KeyError("inner")
        except KeyError as long:
            print(long, e)
        print("still", e)
        raise


def runtime(n: int) -> None:
    xs: list[int] = [1, 2]
    d: dict[str, int] = {"a": 1}
    m: dict[int, int] = {1: 1}
    s: set[int] = {1}
    text: str = "abc"
    try:
        if n == 0:
            print(xs[9])
        elif n == 1:
            xs[9] = 1
        elif n == 2:
            xs.pop(9)
        elif n == 3:
            del xs[9]
        elif n == 4:
            xs.remove(9)
        elif n == 5:
            print(d["it" + chr(39) + "s"])
        elif n == 6:
            del m[-7]
        elif n == 7:
            s.remove(9)
        elif n == 8:
            print(text[9])
        elif n == 9:
            print(int(text + chr(39)))
        elif n == 10:
            print(1 / (n - 10))
        elif n == 11:
            xs.clear()
            xs.pop()
    except Exception as e:
        print(n, e, f"{e}", len(str(e)))


def main() -> None:
    print(describe(0), describe(1), describe(2), describe(3), describe(4), collect())
    job = Job()
    job.run(1)
    job.run(2)
    print(job.last, job.log)
    try:
        nested()
    except ValueError as e:
        print("outer again", e)
    for n in range(12):
        runtime(n)
    try:
        raise ValueError("ab" + "0123456789012345678901234567890123456789" + text(300))
    except ValueError as e:
        print(len(str(e)))


def text(n: int) -> str:
    out = ""
    for _ in range(n):
        out += "y"
    return out


if __name__ == "__main__":
    main()
