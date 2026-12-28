"""C703: REFUSED: assigning a dict to a slice."""

d: dict[int, int] = {5: 1}
xs = [1, 2, 3]
xs[1:3] = d
print(xs)
