from collections import Counter


def main() -> None:
    words = "the cat and the dog and the bird".split()
    c = Counter(words)
    print(c.most_common(2), c["the"], c["zz"], len(c))
    print(c)
    for w, n in c.most_common():
        print(w, n)
    for w, n in c.items():
        print(w, n)
    for w in c:
        print(w)
    for w in sorted(c, key=lambda k: (-c[k], k)):
        print(w, c[w])
    letters = Counter("mississippi")
    print(letters, letters.total(), sum(letters.values()), max(letters.values()))
    letters.update("sip")
    letters["z"] += 4
    letters["q"] = 0
    print(letters)
    a = Counter({"a": 3, "b": 1})
    b = Counter(a=1, b=2)
    print(a + b, a - b, a & b, a | b, +a, -a)
    a += b
    print(a)
    a -= b
    print(a, a == Counter(a=3, b=1), a != b)
    a.subtract(b)
    print(a, sorted(a.elements()), list(b.elements()))
    e: Counter[int] = Counter()
    print(e, bool(e))
    e[3] += 1
    e[3] -= 5
    e.update([1, 1, 2])
    e.update({2: 5})
    print(e, 3 in e, 9 in e)
    del e[3]
    del e[77]
    print(e, dict(e), e.get(5, -1), e.pop(1))
    print(Counter(x % 3 for x in range(10)))
    print(Counter([len(w) for w in words]).most_common(1)[0][0])
    print(Counter("listen") == Counter("silent"))


if __name__ == "__main__":
    main()
