"""C22: str positions and lengths count code points, and str methods follow Python.

len, indexing, slicing and find counted UTF-8 bytes. split(sep) used strtok, which
dropped empty fields and split on any byte of sep. strip used ASCII isspace.
lstrip and rstrip did not compile; find and replace took no optional arguments.
"""


def main() -> int:
    s: str = "héllo wörld"
    print(len(s), s[1], s[0:3], s[-5:], s.find("l"), s.find("ö"))
    print(s.find("o", 6), s.find("l", 2, 4), s.find("", 20), len("日本語"))
    p: list[str] = "a,,b,".split(",")
    e: list[str] = "".split(",")
    d: list[str] = "a--b--c".split("--")
    f: list[str] = "a-b".split("--")
    print(len(p), "[" + p[1] + "]", p[2], len(e), len(d), d[2], len(f), f[0])
    q: list[str] = "  a \u00a0b\tc\u3000 ".split()
    print(len(q), q[1])
    t: str = " \t\u00a0 x y \u3000\n"
    print("[" + t.strip() + "]", "[" + t.lstrip() + "]", "[" + t.rstrip() + "]")
    u: str = "xxhéxyx"
    print(u.strip("x"), u.lstrip("xy"), u.rstrip("yx"), "ééaé".strip("é"))
    v: str = "aaa bab"
    print(v.replace("a", "xy"), v.replace("a", "z", 2), "abc".replace("", "-"), "abc".replace("", "-", 2))
    return 0


if __name__ == "__main__":
    main()
