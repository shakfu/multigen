"""C361: a base's method reads the attribute of the instance's own class."""


class Animal:
    sound = "..."
    legs: int = 4

    def __init__(self, name: str) -> None:
        self.name = name

    def speak(self) -> str:
        return f"{self.name} says {self.sound} on {self.legs}"


class Dog(Animal):
    sound = "woof"


class Bird(Animal):
    sound = "tweet"
    legs = 2


def main() -> None:
    xs: list[Animal] = [Animal("a"), Dog("d"), Bird("b")]
    for x in xs:
        print(x.speak(), x.sound, x.legs)
    print(Animal.sound, Dog.sound, Dog.legs, Bird.legs)
    d = Dog("z")
    print(d.sound, len(d.sound), d.legs + 1, [x.legs for x in xs], sorted(xs, key=lambda q: q.legs)[0].name)


if __name__ == "__main__":
    main()
