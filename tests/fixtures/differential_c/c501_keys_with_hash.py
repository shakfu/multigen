"""C501: keys whose class defines __hash__() and __eq__()."""


class Card:
    def __init__(self, suit: str, rank: int) -> None:
        self.suit = suit
        self.rank = rank
        self.uses = 0

    def __eq__(self, other: object) -> bool:
        if not isinstance(other, Card):
            return NotImplemented
        return self.suit == other.suit and self.rank == other.rank

    def __hash__(self) -> int:
        return hash((self.suit, self.rank))

    def __repr__(self) -> str:
        return f"{self.rank}{self.suit}"

    def __lt__(self, other: "Card") -> bool:
        return (self.suit, self.rank) < (other.suit, other.rank)


def main() -> None:
    count: dict[Card, int] = {}
    for i in range(30):
        c = Card("shdc"[i % 4], i % 6)
        count[c] = count.get(c, 0) + 1
        c.uses += 1
    print(count)
    print(sorted(count), max(count.values()))
    s = {Card("s", 1), Card("h", 2)}
    t = {Card("h", 2), Card("d", 3)}
    print(sorted(s & t), sorted(s | t), sorted(s - t), sorted(s ^ t))
    s.add(Card("s", 1))
    s |= t
    print(len(s), sorted(s), min(sorted(s)))
    s.remove(Card("s", 1))
    try:
        s.remove(Card("s", 1))
    except KeyError as e:
        print("gone", e)
    by: dict[Card, list[int]] = {}
    for i in range(6):
        by.setdefault(Card("s", i % 2), []).append(i)
    print(by)
    names = {k: k.suit * k.rank for k in sorted(t)}
    print(names)


if __name__ == "__main__":
    main()
