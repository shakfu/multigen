"""C18: file methods inside with open(), and the file closes on every exit.

f.write() and f.read() compiled to undeclared f_write()/f_read(). A return or an
exception inside the body skipped fclose, so a later read missed buffered writes.
"""


def save(path: str, text: str) -> int:
    with open(path, "w") as f:
        f.write(text)
        return len(text)


def fail_while_writing(path: str) -> None:
    with open(path, "w") as f:
        f.write("partial\n")
        raise ValueError("stop")


def main() -> int:
    n: int = 0
    with open("a.txt", "w", encoding="utf-8") as f:
        n = f.write("héllo\n")
        f.write("two\r\nthree\rfour\n")
    print(n)
    with open("a.txt", "a") as f:
        f.write("last")
    with open("a.txt") as f:
        first: str = f.readline()
        print(first.strip())
        line: str = f.readline()
        while line != "":
            print(f"[{line.strip()}] {len(line)}")
            line = f.readline()
    print(save("b.txt", "saved"))
    with open("b.txt", "r") as g:
        print(g.read())
    try:
        fail_while_writing("c.txt")
    except ValueError:
        print("caught")
    with open("c.txt") as g:
        data = g.read()
    print(data.strip())
    return 0


if __name__ == "__main__":
    main()
