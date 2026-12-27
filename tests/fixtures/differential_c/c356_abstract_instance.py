"""C356: an abstract class cannot be instantiated."""

from abc import ABC, abstractmethod


class A(ABC):
    @abstractmethod
    def f(self) -> int:
        pass


def main() -> None:
    A()


if __name__ == "__main__":
    main()
