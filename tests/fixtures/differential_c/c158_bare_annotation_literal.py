"""C158: a bare list, dict or set annotation takes its type from a literal value; C read it as holding int."""


def main() -> int:
    fs: list = [1.5, 2.5]
    names: list = ["a", "b"]
    grid: list = [[1.5], [2.5]]
    tags: set = {"p", "q"}
    prices: dict = {"a": 1.5}
    print(fs[1], names[0], grid[1][0], len(tags), "p" in tags, prices["a"])
    return 0


if __name__ == "__main__":
    main()
