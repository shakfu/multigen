"""C222: `d.get(k, [])` may return the stored list, so changing the result changes the dict."""


def main() -> int:
    d: dict[str, list[int]] = {"a": [1]}
    xs: list[int] = d.get("a", [])
    xs.append(2)
    print(d)
    return 0


if __name__ == "__main__":
    main()
