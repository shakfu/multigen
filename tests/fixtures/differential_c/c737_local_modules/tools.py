__all__ = ["tool", "PUBLIC"]
PUBLIC = "public"
hidden = 1


def tool(xs: list[int]) -> int:
    total = hidden
    for x in xs:
        total += x
    return total
