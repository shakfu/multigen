def main() -> None:
    xs: list[int] = [1, 2, 3, 4]
    for x in reversed(xs):
        xs[0:1] = [9, 9]
        print(x)
        if len(xs) > 8:
            break
    for i, x in enumerate(xs):
        xs[i:] = xs[i + 1 :]
        print(i, x)
    ys: list[int] = [1, 2, 3]
    ys[:] = reversed(ys)
    ys[1:1] = map(abs, [-1, -2])
    print(ys)


if __name__ == "__main__":
    main()
