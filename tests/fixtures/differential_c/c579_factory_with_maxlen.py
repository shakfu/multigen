from collections import deque
from dataclasses import dataclass, field


@dataclass
class P:
    q: deque[int] = field(default_factory=lambda: deque(maxlen=2))


def main() -> None:
    print(P())


main()
