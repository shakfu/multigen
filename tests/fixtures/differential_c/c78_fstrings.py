"""C78: f-strings with expressions, format specs, alignment and escaped braces."""


def main() -> int:
    n: int = 42
    x: float = 3.14159
    s: str = "hi"
    b: bool = True
    print(f"{n} {x} {s} {b} {n + 1} {x * 2} {s + s} {not b}")
    print(f"{x:.2f} {n:d} {n:x} {n:X} {n:o} {x:e} {x:E} {0.25:%} {n:5d}|{n:<5}|{n:>5}|{n:^5}|")
    print(f"{n:05d} {x:10.3f}| {-n:d} {255:b} {len(s)} {s.upper()} {'q'}")
    print(f"{{literal}} {n}%")
    items: list[int] = [1, 2]
    print(f"count={len(items)} first={items[0]}")
    print(f"{1e20} {0.1 + 0.2} {2.0} {-0.0}")
    return 0


if __name__ == "__main__":
    main()
