"""C408: fields typed by locals of the constructor, and a local named obj."""


class Word:
    def __init__(self, obj: str) -> None:
        text = obj + "!"
        size = 0
        for ch in obj:
            size += 1
            last = ch
        self.text = text
        self.size = size
        self.last = last


class Count:
    def __init__(self, xs: list[float]) -> None:
        obj = 0
        for x in xs:
            obj += 1
            top = x
        self.total = obj
        self.top = top
        self.note: str | None = None
        self.note = "set"


def main() -> None:
    w = Word("abc")
    c = Count([1.5, 2.5])
    print(w.text, w.size, w.last, c.total, c.top, c.note)


if __name__ == "__main__":
    main()
