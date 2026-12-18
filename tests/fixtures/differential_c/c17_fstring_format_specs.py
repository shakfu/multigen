"""C17: f-string format specs follow Python's format(), not printf.

printf read `%` as a literal, `d`/`x` as 32-bit, and gave negative hex in two's complement.
"""


def main() -> int:
    big: int = 1099511627776
    neg: int = -255
    flag: bool = True
    x: float = 0.125
    y: float = -2.5
    name: str = "héllo"
    print(f"{big:d} {big:x} {neg:d} {neg:x} {neg:X} {neg:o} {neg:b}")
    print(f"{x:.1%} {x:%} {y:.3f} {y:e} {y:E} {x:.2e} {big:.1f} {neg:%}")
    print(f"a{x:.0%}b {big:d}%")
    print(f"[{neg:08d}] [{neg:>8x}] [{big:<16}] [{neg:^9}] [{flag:>4}] [{flag:d}]")
    print(f"[{y:012.3f}] [{x:>10}] [{y:^12e}] [{1e308:.0f}]")
    print(f"[{name:>8}] [{name:<8}] [{name:^9}] [{name:.2}]")
    return 0


if __name__ == "__main__":
    main()
