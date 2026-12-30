"""Variables and fields that start as `[]`, `{}`, `set()` or `None` take their type from what they are given."""

LOG = []
TOTALS = {}
last = None


class Animal:
    def __init__(self, name: str):
        self.name = name

    def sound(self) -> str:
        return "..."


class Dog(Animal):
    def sound(self) -> str:
        return "woof"


class Cat(Animal):
    def sound(self) -> str:
        return "meow"


HOUSE = {"rex": Dog("rex"), "tom": Cat("tom")}


class Node:
    def __init__(self, value: int):
        self.value = value
        self.next = None
        self.kids = []
        self.seen = {}

    def add(self, other: "Node") -> None:
        self.kids.append(other)
        self.next = other
        self.seen[other.value] = self.seen.get(other.value, 0) + 1


def note(text: str) -> None:
    global last
    LOG.append(text)
    TOTALS[text] = TOTALS.get(text, 0.5) + 1.5
    last = text


def group(words: list[str]) -> dict[int, list[str]]:
    groups = {}
    for word in words:
        if len(word) not in groups:
            groups[len(word)] = []
        groups[len(word)].append(word)
    return groups


def index(words: list[str]) -> int:
    places = {}
    letters = set()
    for at, word in enumerate(words):
        for letter in word:
            places.setdefault(letter, []).append(at)
            letters.add(letter)
    print(places, sorted(letters))
    return len(places)


def pairs(text: str) -> list[tuple[str, int]]:
    found = []
    for part in text.split(","):
        name, amount = part.split("=")
        found.append((name, int(amount)))
    return found


def longest(words: list[str]) -> str:
    best = size = None
    for word in words:
        if size is None or len(word) > size:
            size = len(word)
            best = word
    return f"{best} {size}"


def highest(xs: list[int]) -> int:
    top = None
    for x in xs:
        top = x if top is None else max(top, x)
    return -1 if top is None else top


def grid(rows: int, cols: int) -> list[list[int]]:
    table = []
    for r in range(rows):
        row = []
        for c in range(cols):
            row.append(r * c)
        table.append(row)
    return table


def main() -> None:
    note("a")
    note("b")
    note("a")
    print(LOG, TOTALS, last)
    print(group(["one", "two", "three"]), index(["ab", "b"]))
    print(pairs("x=1,y=2"), longest(["a", "bcd", "ef"]), longest([]))
    print(highest([3, 9, 4]), highest([]), grid(2, 3))
    pets = []
    pets.append(Dog("fido"))
    pets.append(Cat("kit"))
    print([p.sound() for p in pets], HOUSE["tom"].sound())
    node = Node(1)
    print(node.next is None, node.kids == [])
    node.add(Node(2))
    node.add(Node(2))
    print(len(node.kids), node.seen, node.next.value)
    halves = []
    for n in range(3):
        halves.append(n / 2)
    flags = []
    flags.append(len(halves) == 3)
    print(halves, sum(halves), flags)


if __name__ == "__main__":
    main()
