def scan(text: str) -> int:
    i = 0
    found = 0
    while i < len(text):
        if text[i].isdigit():
            found += 1
        i += 1
    return found


def main() -> None:
    # Reading each character from the start of the text would take minutes.
    print(scan("abc 123\n" * 75000), scan("abé 123\n" * 75000))
    s = ""
    for i in range(600000):
        s += "x"
        if len(s) % 200000 == 0:
            print(len(s), s[-1])


main()
