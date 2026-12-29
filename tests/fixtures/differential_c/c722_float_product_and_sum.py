def mix(a: float, b: float, c: float) -> float:
    return a * b + c


def main() -> None:
    x = 0.1
    total = 0.0
    for i in range(1, 400):
        x = mix(x, 1.7, 0.3) / 1.9 - x * 0.01
        total += x * x - x / 3.0
    print(x, total)
    print(mix(3.414213562373095, -3.0, 1.7071067811865475), 0.1 * 3.0 - 0.3)


main()
