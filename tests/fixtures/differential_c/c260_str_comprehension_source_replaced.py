"""C260: the elements of a comprehension replace the field, element or entry whose text it reads."""


class Box:
    def __init__(self, text: str) -> None:
        self.text: str = text
        self.parts: list[str] = ["first" + text, "second"]
        self.named: dict[str, str] = {}

    def swap(self, c: str) -> str:
        self.text = self.text + c
        self.parts[0] = c + c
        self.named["k"] = c
        return c + str(len(self.text))


def main() -> int:
    b: Box = Box("abc" + str(1))
    print([b.swap(c) for c in b.text], b.text)
    print([b.swap(c) for c in b.parts[0]], b.parts)
    b.named["k"] = "pq" + str(2)
    print([b.swap(c) for c in b.named["k"]], b.named)
    print(any(b.swap(c) == "zz" for c in b.text), b.text)
    print({c: b.swap(c) for c in b.text.upper()}, len(b.text))
    return 0


if __name__ == "__main__":
    main()
