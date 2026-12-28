"""C654: try, finally, methods, nested loops: which paths bind a variable."""


class Box:
    def __init__(self, n: int) -> None:
        self.n = n

    def last(self, xs: list[str]) -> str:
        for x in xs:
            if len(x) > self.n:
                found = x
        return found


def fin(n: int) -> int:
    try:
        if n > 1:
            v = n
        if n > 3:
            raise ValueError("big")
    except ValueError:
        print("caught")
    finally:
        print("finally", n)
    return v


def nested(n: int) -> list[int]:
    out: list[int] = []
    for i in range(n):
        for j in range(i):
            if j == 2:
                hit = [i, j]
                break
        else:
            continue
        break
    out.extend(hit)
    return out


def fin2(n: int) -> int:
    try:
        w = 10 // n
    finally:
        print("w", w)
    return w


def handled(n: int) -> str:
    try:
        if n:
            s = "yes"
        return s
    except NameError as e:
        return "no: " + str(e)


box = Box(2)
print(box.last(["a", "abc", "abcd", "b"]))
for call in range(5):
    try:
        print(fin(call))
    except UnboundLocalError as e:
        print("missing", e)
for call in (2, 5):
    try:
        print(nested(call))
    except NameError as e:
        print("missing", e)
print(fin2(3))
print(handled(0), handled(1))
try:
    print(box.last(["a"]))
except Exception as e:
    print("missing", e)
try:
    print(fin2(0))
except UnboundLocalError as e:
    print(e)
