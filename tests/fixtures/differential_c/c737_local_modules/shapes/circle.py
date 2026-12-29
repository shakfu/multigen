import math
from dataclasses import dataclass
from . import base

print("circle begins", __name__)


@dataclass
class Circle(base.Shape):
    r: float

    def area(self) -> float:
        return math.pi * self.r**2


def unit() -> Circle:
    return Circle(1.0)
