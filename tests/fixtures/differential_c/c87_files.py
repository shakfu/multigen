"""C87: file write, read, append and readline inside with, and os.path.exists."""

import os


def main() -> int:
    path: str = "probe_tmp.txt"
    with open(path, "w") as f:
        f.write("line one\n")
        f.write("line two\n")
    with open(path, "r") as f:
        text: str = f.read()
    print(len(text), text.count("\n"))
    with open(path, "a") as f:
        f.write("three\n")
    with open(path) as f:
        first: str = f.readline()
        print(first.strip())
    print(os.path.exists(path))
    return 0


if __name__ == "__main__":
    main()
