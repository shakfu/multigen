"""C436: match: lists, captures, stars, guards and alternatives."""


def command(line: str) -> str:
    match line.split():
        case []:
            return "nothing"
        case ["quit" | "exit"]:
            return "bye"
        case ["go", ("north" | "south") as way]:
            return f"go {way}"
        case ["go", other]:
            return f"cannot go {other}"
        case ["drop", *things] if len(things) > 2:
            return f"too many: {len(things)}"
        case ["drop", first, *rest]:
            return f"drop {first}, then {rest}"
        case [*_, "please"]:
            return "polite"
        case _:
            return "what?"


def ints(xs: list[int]) -> int:
    match xs:
        case [x, 0] | [0, x] if x > 5:
            return x
        case [a, b]:
            return a * 100 + b
        case [a, *middle, b]:
            return a + b + len(middle)
        case _:
            return -1


def grid(rows: list[list[int]]) -> int:
    match rows:
        case [[a, b], [c, d]]:
            return a * d - b * c
        case [[a]]:
            return a
    return 0


for text in ["", "quit", "exit", "go north", "go up", "drop a b c d", "drop a", "drop a b", "a b please", "x y"]:
    print(command(text))
print(ints([9, 0]), ints([0, 9]), ints([0, 3]), ints([1, 2, 3, 4]), ints([1]), ints([0, 0]))
print(grid([[1, 2], [3, 4]]), grid([[7]]), grid([[1, 2]]), grid([]))
