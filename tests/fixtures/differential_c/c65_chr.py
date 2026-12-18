"""C65: chr() across UTF-8 widths, its ValueError, and use in str operations."""


def letters(n: int) -> str:
    out: str = ""
    for i in range(n):
        out = out + chr(97 + i)
    return out


def safe_chr(code: int) -> str:
    try:
        return chr(code)
    except ValueError:
        return "bad"


def main() -> int:
    print(chr(65), chr(0x3B1), chr(0x20AC), chr(0x1F600))
    print(letters(5), len(letters(3)))
    s: str = chr(0x4E2D) + chr(0x6587)
    print(s, len(s), ord(chr(0x10FFFF)) == 0x10FFFF)
    print(safe_chr(-1), safe_chr(0x110000), safe_chr(48))
    print(chr(0) == "\x00")
    return 0


if __name__ == "__main__":
    main()
