"""Help."""

from __future__ import annotations

import math
from dataclasses import dataclass

import settings

print("helper begins", __name__, settings.level)
NAME = "helper"
limit: int = 10
table: dict[str, int] = {"a": 1}


class BadValue(ValueError):
    pass


def twice(n: int) -> int:
    global limit
    limit += 1
    return 2 * n + limit + math.floor(1.5)


def check(n: int) -> None:
    if n < 0:
        raise BadValue(f"negative: {n}")


def read() -> int:
    return sum(v for v in table.values()) + settings.level


def main() -> str:
    return "helper main"


if __name__ == "__main__":
    print("not here")
    undefined(1)
