"""C459: OSError, its subclasses and their text, and EOFError."""

import os


class ConfigError(OSError):
    pass


def size(path: str) -> int:
    try:
        with open(path) as f:
            return len(f.read())
    except FileNotFoundError as e:
        print("missing", e)
    except OSError as e:
        print("os", e)
    return -1


def main() -> None:
    print(size("it's not.txt"))
    os_dir: str = "."
    print(size(os_dir))
    try:
        raise ConfigError("cfg")
    except IOError as e:
        print("io", e)
    try:
        raise PermissionError("p")
    except (ValueError, OSError) as e:
        print("perm", e)
    try:
        with open("nodir/x", "w") as f:
            f.write("a")
    except Exception as e:
        print(e)
    with open("m.txt", "w") as f:
        f.write("a")
    try:
        with open("m.txt", "x") as f:
            f.write("a")
    except FileNotFoundError:
        print("no")
    except OSError as e:
        print(e)
    raise EOFError("last")


main()
