"""C57: a bare raise re-raises the exception its own handler caught, after a nested handler ran.

The runtime kept one current exception, which the nested handler replaced: C re-raised KeyError.
"""


def inner() -> None:
    try:
        raise KeyError("inner")
    except KeyError:
        print("caught inner")


def outer() -> None:
    try:
        raise ValueError("outer")
    except ValueError:
        inner()
        raise


def nested_in_handler() -> None:
    try:
        raise ValueError("first")
    except ValueError:
        try:
            raise KeyError("second")
        except KeyError:
            print("caught second")
        raise


def main() -> int:
    try:
        outer()
    except ValueError:
        print("outer re-raised ValueError")
    except KeyError:
        print("wrong: KeyError")
    try:
        nested_in_handler()
    except ValueError:
        print("nested re-raised ValueError")
    except KeyError:
        print("wrong: KeyError")
    return 0


if __name__ == "__main__":
    main()
