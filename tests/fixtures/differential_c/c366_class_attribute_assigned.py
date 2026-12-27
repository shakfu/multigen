"""C366: rebinding strings, lists and numbers of a class."""


class Log:
    text: str = ""
    lines: list[str] = []
    level = 1
    ratio = 0.5
    on = False

    @staticmethod
    def add(s: str) -> None:
        Log.text += s + ";"
        Log.lines.append(Log.text)
        Log.lines = Log.lines[-2:]
        Log.on = not Log.on
        Log.ratio = Log.ratio * 0.5


def main() -> None:
    for i in range(4):
        Log.add("line" + str(i))
    old = Log.lines
    Log.lines = ["z"]
    print(Log.text, old, Log.lines, Log.level, Log.on, Log.ratio)
    Log.level = 7
    print(Log.level)


if __name__ == "__main__":
    main()
