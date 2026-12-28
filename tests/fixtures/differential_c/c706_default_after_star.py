"""C706: REFUSED: max(*xs, default=v), which Python takes only when xs has one element."""

xs = [[1, 2]]
print(max(*xs, default=0))
