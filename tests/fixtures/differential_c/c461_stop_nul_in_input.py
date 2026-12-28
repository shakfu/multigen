"""C461: a str cannot hold a NUL character in C, so reading one stops the program."""

import sys

print("first")
print(len(sys.stdin.read()))
