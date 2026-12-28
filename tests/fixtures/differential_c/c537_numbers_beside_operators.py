"""C537: arithmetic of numbers has no effects where a class has an __add__() and __iadd__() that do."""


class Log:
    def __init__(self) -> None:
        self.lines: list[str] = []
        self.size = 0

    def __iadd__(self, line: str) -> "Log":
        self.lines.append(line)
        self.size += len(line)
        return self

    def __add__(self, other: "Log") -> "Log":
        print("join", self.size, other.size)
        made = Log()
        both = self.lines + other.lines
        for line in both:
            made += line
        return made


def pad(n: int, widths: list[int]) -> int:
    total = n + widths[0]
    total += 1
    return total + n


def main() -> None:
    log = Log()
    log += "one"
    log += "three"
    width = 4
    print(f"{'ab':>{width + log.size}}|", pad(1, [2]) + pad(3, [4]), (log + log).size, (log + log + log).size)
    print(sorted(log.lines, key=lambda s: len(s) + 1, reverse=True), {n + 1 for n in {1, 2}} == {2, 3})
    logs = [log, Log()]
    print((logs[0] + logs[1]).lines, len(logs + logs))


if __name__ == "__main__":
    main()
