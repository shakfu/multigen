"""C670: REFUSED: assigning to a slice."""

xs = [1, 2, 3, 4, 5]
xs[1:3] = [9]
print(xs)
del xs[::2]
print(xs)
