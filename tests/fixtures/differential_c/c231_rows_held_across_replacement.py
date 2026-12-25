def main() -> None:
    f: dict[str, list[int]] = {"x": [1, 2, 3]}
    for x in f["x"]:
        f["x"] = [x * 10]
        print(x)
    print(f["x"])
    g: list[list[int]] = [[1, 2], [3, 4]]
    for row in g:
        g[0] = [8]
        g[1] = [9, 9]
        print(row)
    h: dict[str, list[str]] = {"x": ["a string longer than the inline buffer", "b"]}
    n: int = 0
    while n < 3:
        w: list[str] = h["x"]
        n += len(w)
        h["x"] = [str(n), "another string longer than the inline buffer"]
    print(h["x"], n)


if __name__ == "__main__":
    main()
