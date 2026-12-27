"""C393: finally in methods, a property, a static method and around a with statement."""

from __future__ import annotations

log: list[str] = []


class Store:
    limit = 2

    def __init__(self) -> None:
        self.busy = False
        self.saved: dict[str, int] = {}

    @property
    def size(self) -> int:
        try:
            return len(self.saved)
        finally:
            log.append("size")

    @staticmethod
    def parse(text: str) -> int:
        try:
            return int(text)
        except ValueError:
            return -1
        finally:
            log.append(text)

    def put(self, name: str, text: str) -> bool:
        self.busy = True
        try:
            if self.size >= Store.limit:
                raise RuntimeError("full: " + name)
            self.saved[name] = Store.parse(text)
            return True
        finally:
            self.busy = False


def lines(path: str) -> int:
    count = 0
    try:
        with open(path, "w") as f:
            f.write("a\nb\n")
        with open(path) as f:
            for line in f.read().splitlines():
                if line == "b":
                    return count
                count += 1
    finally:
        log.append("closed")
    return -1


def search(rows: list[list[int]], wanted: int) -> str:
    for row in rows:
        try:
            for x in row:
                if x == wanted:
                    break
            else:
                continue
            break
        finally:
            log.append(str(len(row)))
    else:
        return "none"
    return "found"


def last_error(items: list[str]) -> str | None:
    seen: str | None = None
    for item in items:
        try:
            try:
                print(int(item))
            finally:
                seen = item
        except ValueError as e:
            seen = str(e)
    return seen


def main() -> None:
    s = Store()
    print(s.put("a", "1"), s.put("b", "x"), s.busy)
    try:
        s.put("c", "3")
    except RuntimeError as e:
        print(e, s.busy, s.saved)
    print(lines("finally_probe.txt"))
    print(search([[1, 2], [3]], 3), search([[1], [2]], 9))
    print(last_error(["1", "z", "3"]), last_error(["q"]))
    print(log)


if __name__ == "__main__":
    main()
