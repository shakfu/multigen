"""C91: dicts passed and returned, nested lists grown in a callee, branch-bound locals, escapes, int64 extremes."""

LIMIT: int = 3


def merge(a: dict[str, int], b: dict[str, int]) -> dict[str, int]:
    out: dict[str, int] = {}
    for k, v in a.items():
        out[k] = v
    for k, v in b.items():
        if k in out:
            out[k] = out[k] + v
        else:
            out[k] = v
    return out


def bump_all(m: dict[str, int]) -> None:
    for k in m:
        m[k] = m[k] + 1


def grow(rows: list[list[int]]) -> None:
    rows.append([len(rows)])
    rows.append([7])


def label(n: int) -> str:
    if n > LIMIT:
        kind = "big"
    else:
        kind = "small"
    return kind + "!"


def scan(text: str) -> int:
    count: int = 0
    i: int = 0
    while i < len(text):
        if text[i] == "\t" or text[i] == "\n":
            count += 1
        i += 1
    return count


def main() -> int:
    a: dict[str, int] = {"a": 1, "b": 2}
    b: dict[str, int] = {"b": 10, "c": 5}
    m: dict[str, int] = merge(a, b)
    bump_all(m)
    for k, v in m.items():
        print(k, v)
    rows: list[list[int]] = [[1], [2, 3]]
    grow(rows)
    print(len(rows), len(rows[0]), rows[3][0], rows[2][0])
    print(label(1), label(9))
    print(scan("a\tb\nc\t"), "tab\there", 'quote"s', "single's", "back\\slash", "\u00e9\u00e8")
    total: int = 0
    for r in rows:
        for x in r:
            total += x
    lens: list[int] = [len(rows[i]) for i in range(len(rows))]
    print(total, lens[1])
    big: int = 9223372036854775807
    small: int = -9223372036854775807 - 1
    print(big, small, big // 2, small // 3, small % 7)
    return 0


if __name__ == "__main__":
    main()
