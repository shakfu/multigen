from abc import ABC, abstractmethod


class Shape(ABC):
    @abstractmethod
    def area(self) -> float: ...


def area_of(s: Shape) -> float:
    return s.area()
