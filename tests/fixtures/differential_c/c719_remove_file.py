import os
import os.path


def drop(path: str) -> bool:
    try:
        os.remove(path)
        return True
    except FileNotFoundError:
        return False


def main() -> None:
    for n in range(3):
        with open("a" + str(n), "w") as f:
            f.write("x")
    print(drop("a" + "0"), drop("a0"), os.path.isfile("a1"))
    os.unlink("a1")
    print(os.path.isfile("a1"), drop("é"))
    try:
        os.remove("no/such é'")
    except OSError as e:
        print(e)
    os.remove("a2")
    os.remove("gone")


main()
