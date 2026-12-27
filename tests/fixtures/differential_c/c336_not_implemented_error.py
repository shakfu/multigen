"""C336: NotImplementedError, which `except RuntimeError` also catches."""


class Base:
    def run(self, n: int) -> int:
        raise NotImplementedError

    def go(self) -> int:
        return self.run(3)


class Good(Base):
    def run(self, n: int) -> int:
        return n * 2


def attempt(b: Base) -> None:
    try:
        print(b.go())
    except NotImplementedError:
        print("not implemented")


def main() -> None:
    attempt(Base())
    attempt(Good())
    try:
        Base().run(1)
    except RuntimeError:
        print("runtime")
    raise NotImplementedError("bye")


if __name__ == "__main__":
    main()
