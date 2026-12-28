"""C456: names imported from sys, and streams used by the module's statements."""

from sys import argv, stderr, stdin, stdout

rows = [[int(x) for x in line.split()] for line in stdin]
print(rows, len(argv))
print("to err", 1, sep="-", file=stderr)
print("out", flush=True, file=stdout)
stdout.write("w\n")
stdout.flush()
