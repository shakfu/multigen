"""C68: a store into a copied list[str] leaves the original intact (heap-sized strings)."""


def main() -> int:
    ss: list[str] = ["abcdefghijklmnopqrstuvwxyz0123456789", "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789", "ef"]
    t: list[str] = ss[0:2]
    t[0] = "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz"
    t[1] = "q"
    r: list[str] = ss[::-1]
    r[2] = "p"
    c4: list[str] = []
    for s in ss:
        c4.append(s)
    c4[1] = "v"
    c5: list[str] = [s for s in ss]
    c5[0] = "u"
    print(ss[0], ss[1], ss[2])
    print(t[0], t[1], r[2], c4[1], c5[0])
    return 0


if __name__ == "__main__":
    main()
