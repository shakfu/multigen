"""C455: main(argv) with a default of None."""

import sys
from typing import Optional


def main(argv: Optional[list[str]] = None) -> int:
    if argv is None:
        argv = sys.argv[1:]
    print(argv)
    return len(argv)


if __name__ == "__main__":
    raise SystemExit(main())
