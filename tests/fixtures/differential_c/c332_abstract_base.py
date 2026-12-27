"""C332: dataclasses that implement an abstract method."""

from abc import ABC, abstractmethod
from dataclasses import dataclass


class Animal(ABC):
    @abstractmethod
    def speak(self) -> str:
        ...

    def twice(self) -> str:
        return self.speak() + self.speak()


@dataclass
class Dog(Animal):
    name: str

    def speak(self) -> str:
        return self.name + " woof "


@dataclass
class Cat(Animal):
    lives: int = 9

    def speak(self) -> str:
        return "meow " + str(self.lives) + " "


def main() -> None:
    zoo: list[Animal] = [Dog("rex"), Cat(), Cat(3)]
    for a in zoo:
        print(a.twice())
    print(Dog("a") == Dog("a"), Dog("a") == Dog("b"))


if __name__ == "__main__":
    main()
