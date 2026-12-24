"""C209: a caught exception used as an object is refused; C keeps only its type and text."""


def main() -> None:
    try:
        raise ValueError("a")
    except ValueError as e:
        print(e.args)


if __name__ == "__main__":
    main()
