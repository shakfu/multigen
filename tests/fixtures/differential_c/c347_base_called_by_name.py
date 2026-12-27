"""C347: Base.method(self) runs the base's method, and a call result is used directly."""


class Animal:
    def __init__(self, name: str) -> None:
        self.name = name

    def noise(self) -> str:
        return "..."

    def say(self, times: int = 1, sep: str = ",") -> str:
        parts = [self.noise() for _ in range(times)]
        return self.name + ":" + sep.join(parts)


class Dog(Animal):
    def noise(self) -> str:
        return "woof"


class Puppy(Dog):
    def __init__(self, name: str) -> None:
        Dog.__init__(self, name + "y")

    def noise(self) -> str:
        return Dog.noise(self) + "!" + Animal.noise(self)


def make(k: int, name: str) -> Animal:
    return Animal(name) if k == 0 else (Dog(name) if k == 1 else Puppy(name))


def main() -> None:
    for k in range(3):
        print(make(k, "x").say(2, sep="-"))
    print(Puppy("z").say(), Dog("d").name.upper())
    names = {make(k, "n").name for k in range(3)}
    print(sorted(names))
    a = make(2, "q")
    if isinstance(a, Puppy):
        a.name = "changed"
        a = make(0, "w")
    print(a.say())


if __name__ == "__main__":
    main()
