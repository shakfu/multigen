"""C391: finally after a return, an exception, a break and a continue."""

from __future__ import annotations


class Conn:
    def __init__(self, name: str) -> None:
        self.name = name
        self.open = True

    def close(self) -> None:
        print("close", self.name)
        self.open = False


def name_of(c: Conn, fail: bool) -> str:
    try:
        if fail:
            raise RuntimeError("no " + c.name)
        return c.name + "!"
    finally:
        c.close()


def loops() -> list[int]:
    out: list[int] = []
    for i in range(6):
        try:
            if i == 1:
                continue
            if i == 4:
                break
            out.append(i)
        finally:
            out.append(100 + i)
    else:
        out.append(-1)
    return out


def override() -> int:
    try:
        return 1
    finally:
        return 2


def swallow() -> int:
    for i in range(3):
        try:
            raise ValueError("x")
        finally:
            if i < 2:
                continue
            return i
    return -1


def nested(n: int) -> str:
    log = ""
    try:
        try:
            log += "a"
            if n == 0:
                return log + "r"
            if n == 1:
                raise KeyError("k")
            log += "b"
        except KeyError as e:
            log += str(e)
            if n == 1:
                return log
        else:
            log += "e"
        finally:
            log += "f"
            print("inner", log)
    finally:
        log += "g"
        print("outer", log)
    return log


def maybe(n: int) -> Conn | None:
    c = Conn("m")
    try:
        if n > 0:
            return c
        return None
    finally:
        c.name = "changed"


def opt(n: int) -> int | None:
    try:
        return n if n > 0 else None
    finally:
        print("opt")


def replaced() -> None:
    try:
        raise ValueError("first")
    finally:
        raise KeyError("second")


def lists(n: int) -> list[str]:
    xs = ["a"]
    try:
        return xs + [str(n)]
    finally:
        xs.append("late")
        print(xs)


def pair() -> tuple[int, str]:
    try:
        return 1, "p"
    finally:
        print("pair")


def noret(n: int) -> None:
    try:
        if n:
            return
        print("noret")
    finally:
        print("cleanup", n)


def main() -> None:
    c = Conn("db")
    print(name_of(c, False), c.open)
    try:
        name_of(c, True)
    except RuntimeError as e:
        print("got", e)
    print(loops(), override(), swallow())
    for i in range(3):
        print(nested(i))
    m = maybe(1)
    if m is not None:
        print(m.name)
    print(maybe(0) is None, opt(1), opt(0))
    try:
        replaced()
    except KeyError as e:
        print(e)
    print(lists(3), pair())
    noret(0)
    noret(1)
    while True:
        try:
            print("w")
            break
        finally:
            print("done")
    try:
        x = [1, 2][5]
        print(x)
    finally:
        print("last")


if __name__ == "__main__":
    main()
