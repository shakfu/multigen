"""C596: text parsed to a dict of dicts, a match on one, and a state machine."""


def main() -> None:
    d: dict[str, dict[str, int]] = {}
    text = "a.b=1;a.c=2;d.e=3"
    for part in text.split(";"):
        path, value = part.split("=")
        outer, inner = path.split(".")
        d.setdefault(outer, {})[inner] = int(value)
    print(d)
    match d:
        case {"a": {"b": n}}:
            print("matched", n)
        case _:
            print("no")
    state = {"on": {"flip": "off"}, "off": {"flip": "on"}}
    s = "on"
    for _ in range(3):
        s = state[s]["flip"]
    print(s, state[state["on"]["flip"]]["flip"])
    while d:
        k = list(d)[0]
        row = d.pop(k)
        print(k, row)


if __name__ == "__main__":
    main()
