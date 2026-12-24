"""C212: reading a text that varies between CPython versions stops the program."""


def main() -> None:
    try:
        print(len([1]) // len(""))
    except ZeroDivisionError as e:
        print("caught")
        print(e)


if __name__ == "__main__":
    main()
