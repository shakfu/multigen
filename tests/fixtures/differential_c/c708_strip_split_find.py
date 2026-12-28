def show(s: str) -> str:
    return "<" + s + ">"


def main() -> None:
    texts = [
        "",
        " ",
        "  a b  ",
        "\u00a0é x\u3000 ",
        "日本\n",
        "\t\n",
        "é",
        "xxabcxx",
        "ééaéé",
        "a,b,,c",
        "日,本,",
        "a\x1cb \x85c",
    ]
    for t in texts:
        print([t.strip(), t.lstrip(), t.rstrip(), t.strip("x"), t.rstrip("é"), t.lstrip("éx"), t.strip("éa")])
        print(t.split(), t.split(","), t.split(", "), t.split("é"))
        print([t.find(w) for w in ["", "a", "b", "é", "本", ",", "xx", "zz"]], t.find("", 3), t.find("", 99))
        print([t.find(w, 1) for w in ["", "a", "é", "本", "xx"]], [t.find(w, -2) for w in ["", "a", "é", "xx"]])
        print([t.find(w, 1, 4) for w in ["", "a", "é", "xx"]], t.rfind("a"), t.rfind("é"), t.find("a", 50))
        n = len(t)
        print(f"{t}{n}|{t}", f"100% {t}", f"{n}{n}", f"{t}", f"{n:>5}%{t:<4}|", f"{t!r} {1.5} {True}")
    try:
        print("abc".index("d", 1))
    except ValueError as e:
        print(e)
    print("éabc".index("c"), "éabcé".index("é", 1), show("x"))


if __name__ == "__main__":
    main()
