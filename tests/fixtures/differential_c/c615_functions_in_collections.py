"""C615: function values in a defaultdict and a dict."""

from collections import defaultdict
from typing import Callable


def main() -> None:
    table: defaultdict[str, list[Callable[[float], float]]] = defaultdict(list)
    scale = 2.5
    table["a"].append(lambda v: v * scale)
    table["a"].append(lambda v: v - 1)
    table["b"].append(abs)
    for k in table:
        v = -2.0
        for f in table[k]:
            v = f(v)
        print(k, v)
    pipeline: list[Callable[[str], str]] = [str.strip, str.lower, lambda s: s.replace(" ", "_")]
    text = "  Hello World "
    for step in pipeline:
        text = step(text)
    print(text)
    acts: dict[str, Callable[[], None]] = {"hi": lambda: print("hi"), "bye": lambda: print("bye", scale)}
    for key in sorted(acts):
        acts[key]()
    if "no" not in acts:
        f2: Callable[[], None] | None = acts.get("hi")
        if f2 is not None:
            f2()


main()
