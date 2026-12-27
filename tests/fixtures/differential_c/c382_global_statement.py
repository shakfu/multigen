"""C382: functions that assign module variables with `global`."""

counter: int = 0
last: str = ""
log: list[str] = []


def bump(n: int) -> int:
    global counter, last
    counter += n
    last = f"n{n}"
    log.append(last)
    return counter


def reset() -> None:
    global log
    log = []


def main() -> None:
    print(counter + bump(3), bump(4) + counter)
    print(counter, last, log)
    reset()
    print(log)


if __name__ == "__main__":
    main()
