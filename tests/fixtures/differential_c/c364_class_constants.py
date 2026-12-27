"""C364: class attributes that hold numbers, lists and dicts."""

import math

SCALE: int = 3


class Config:
    WIDTH = 10 * SCALE
    HALF = WIDTH // 2
    NAMES = ["a", "b"]
    TABLE: dict[str, int] = {"x": 1, "y": WIDTH}
    PI = 3.5
    ON = True
    DELTAS = [(0, 1), (1, 0)]

    def area(self) -> float:
        return self.WIDTH * self.PI + math.pi * 0


def main() -> None:
    c = Config()
    print(Config.WIDTH, Config.HALF, Config.NAMES, Config.TABLE["y"], c.area(), Config.ON, c.PI)
    for n in Config.NAMES:
        print(n)
    for dx, dy in Config.DELTAS:
        print(dx, dy)
    for i in range(Config.HALF):
        if i > 12:
            print(i)
    print(c.NAMES[0], c.TABLE, "a" in Config.NAMES)


if __name__ == "__main__":
    main()
