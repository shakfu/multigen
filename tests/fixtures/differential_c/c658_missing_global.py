"""C658: REFUSED: a function that changes a module variable without `global`."""

count = 0


def bump() -> None:
    count += 1


bump()
