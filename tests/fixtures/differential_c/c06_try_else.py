"""C6: the else clause of try runs outside the handlers."""


def main() -> int:
    try:
        x: int = 1
    except ValueError:
        print("h")
    else:
        raise ValueError("e")
    return 0


if __name__ == "__main__":
    main()
