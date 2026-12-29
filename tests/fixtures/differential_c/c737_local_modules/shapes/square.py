from dataclasses import dataclass
from shapes.base import Shape


@dataclass
class Square(Shape):
    side: float

    def area(self) -> float:
        return self.side**2
