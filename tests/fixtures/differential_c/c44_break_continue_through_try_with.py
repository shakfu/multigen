"""C44: break and continue inside try, except and with leave the frame and file as Python does.

MGEN_TRY is a do-while, which would capture a plain break or continue, and the exception frame
and file must be released first. A later try checks that the frame stack is balanced.
"""


def in_try() -> None:
    for i in range(6):
        try:
            if i == 1:
                continue
            if i == 4:
                break
            print(10 // (i - 2))
        except ZeroDivisionError:
            print("zero")
            continue
        print("after", i)
    try:
        x: int = 1 // (i - i)
    except ZeroDivisionError:
        print("outer frame still works")


def in_with() -> None:
    for i in range(3):
        with open("f.txt", "w") as f:
            f.write("line\n")
            if i == 1:
                break
    with open("f.txt") as g:
        print(g.read())
    n: int = 0
    while n < 3:
        n += 1
        with open("g.txt", "w") as h:
            h.write("x")
            continue
    with open("g.txt") as r:
        print(r.read(), n)
    try:
        y: int = 1 // (n - n)
    except ZeroDivisionError:
        print("frames balanced")


def nested_try() -> None:
    i: int = 0
    while i < 5:
        i += 1
        try:
            try:
                if i == 2:
                    continue
                if i == 4:
                    break
                print("body", i)
            except ValueError:
                print("never")
        except KeyError:
            print("never")
    print("done", i)
    try:
        z: int = 1 // (i - i)
    except ZeroDivisionError:
        print("balanced")


def main() -> int:
    in_try()
    in_with()
    nested_try()
    return 0


if __name__ == "__main__":
    main()
