"""C587: == of a dataclass whose fields are dicts of dicts and of sets."""

from dataclasses import dataclass, field


@dataclass
class Config:
    name: str
    opts: dict[str, dict[str, str]] = field(default_factory=dict)
    tags: dict[str, set[str]] = field(default_factory=dict)
    nums: dict[str, int] = field(default_factory=dict)


def main() -> None:
    a = Config("a")
    b = Config("a")
    print(a == b)
    a.opts["net"] = {"host": "h"}
    a.opts["net"]["port"] = "80"
    a.tags.setdefault("x", set()).add("one")
    a.nums["n"] = 1
    print(a == b, a != b)
    b.opts = {"net": {"port": "80", "host": "h"}}
    b.tags = {"x": {"one"}}
    b.nums = {"n": 1}
    print(a == b, [a] == [b], a in [b])
    c = Config("c", {"q": {}}, {}, {"z": 2})
    print(c.name, c.opts["q"] == {}, {} == c.tags)


if __name__ == "__main__":
    main()
