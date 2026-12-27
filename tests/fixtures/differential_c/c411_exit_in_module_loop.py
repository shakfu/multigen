"""C411: sys.exit() inside a loop of the module."""

import sys

total: int = 0
for i in range(5):
    total += i
    if total > 5:
        print("stop", total)
        sys.exit(total)
print("no")
