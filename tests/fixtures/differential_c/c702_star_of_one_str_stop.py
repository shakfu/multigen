"""C702: max(*xs) of one str reads its characters, which C cannot tell from the list."""

xs: list[str] = ["abc"]
print(max(*xs, "b"))
print(max(*xs))
