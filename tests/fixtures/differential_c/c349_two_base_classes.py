"""C349: two base classes are refused."""


class A:
    pass


class B:
    pass


class C(A, B):
    pass


def main() -> None:
    C()


if __name__ == "__main__":
    main()
