class Held:
    def __init__(self) -> None:
        self.text: str = "a"

    def store(self, s: str) -> None:
        self.text = s


STATE = [12345]


def pick(n: int) -> int:
    STATE[0] = (STATE[0] * 1103515245 + 12345) % 2147483648
    return (STATE[0] >> 8) % n


def piece() -> str:
    parts = ["a", "é", "xyz", "日本", "", "𝄞q", "0123456789012345", " "]
    return parts[pick(len(parts))]


def check(s: str, t: str) -> int:
    total = len(s) * 7 + len(t)
    if len(s) > 0:
        i = pick(len(s))
        total += ord(s[i]) + ord(s[-i - 1]) * 3 + ord(s[i // 2])
        total += len(s[i:]) + len(s[: i + 2]) * 5 + s.find(s[i]) * 11
        if s[i] == "a" or s[i] == "é" or s[i] != "日":
            total += 1
    return total


def main() -> None:
    held = Held()
    s = "start"
    t = ""
    total = 0
    for turn in range(6000):
        kind = pick(12)
        if kind < 3:
            s += piece()
        elif kind == 3:
            s += s[pick(len(s) + 1) :]
        elif kind == 4:
            s = t + piece()
        elif kind == 5:
            t = s
        elif kind == 6:
            held.text += piece()
        elif kind == 7:
            held.store(s)
        elif kind == 8:
            held.text = held.text[1:] + held.text[:1]
        elif kind == 9:
            s = held.text
        elif kind == 10:
            t += t[:3] + s[-2:]
        else:
            s = s.strip()
        if len(s) > 60:
            s = s[pick(50) :]
        if len(t) > 60:
            t = t[-5:]
        if len(held.text) > 60:
            held.text = held.text[3:9]
        total = (total * 31 + check(s, t) + check(held.text, s) + check(t, s)) % 1000000007
        if len(s) > 0:
            total += ord(s[len(s) // 2]) + ord(s[-1])
        if len(held.text) > 0:
            total += ord(held.text[len(held.text) - 1])
        if turn % 500 == 0:
            print(turn, total, repr(s), len(t), held.text)
    print(total)


main()
