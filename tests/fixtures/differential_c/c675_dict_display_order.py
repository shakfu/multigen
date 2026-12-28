"""C675: a dict display copies each part before it evaluates the next."""

A = {"x": 1}


def g(n: int) -> int:
    A["new"] = n
    A["x"] += 10
    if n > 5:
        raise ValueError("g")
    return n


def h(n: int) -> dict[str, int]:
    A["h"] = g(n)
    return {"r": n}


print({**A, "k": g(1)}, A)
print({**A, **h(2), "z": g(3), **A}, A)
print(A | {"k": g(4)}, A)
print(A | {"j": 0} | h(5), A)
for i in range(3):
    try:
        print({**A, "s": 1, "t": g(5 + i)})
    except ValueError as e:
        print(e)
words = {str(i): "w" * i for i in range(3)}
print({**words, **{"1": words["2"] + "!"}, "9": words["1"]})
print({"a": 1, **{}}, {**{}, "b": 2} | {} | {"c": 3}, {} | A)
