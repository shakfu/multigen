"""C668: REFUSED: a default= whose values need names, in a lambda."""

f = sorted([[1], []], key=lambda v: max((x for x in v if x), default=0))
print(f)
