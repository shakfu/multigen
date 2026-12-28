"""C704: REFUSED: an augmented assignment to a slice."""

xs = [1, 2, 3]
xs[1:3] += [4]
print(xs)
