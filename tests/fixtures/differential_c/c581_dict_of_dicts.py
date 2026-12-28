"""C581: reads, loops, changes and copies of the dicts that a dict holds."""


def main() -> None:
    d: dict[str, dict[str, int]] = {"a": {"x": 1, "y": 2}, "b": {"z": 3}}
    for k, v in d["a"].items():
        print(k, v)
    for k in d["a"]:
        print(k, d["a"][k])
    for v in d["b"].values():
        print(v)
    print(sorted(d["a"].items()), len(d["a"]), sum(d["a"].values()), max(d["a"].values()))
    print({v: k for k, v in d["a"].items()}, [k + "!" for k in d["a"]])
    print("x" in d["a"], "x" not in d["b"], list(d["a"]), sorted(d["a"], reverse=True))
    print(max(d["a"], key=lambda k: d["a"][k]))
    del d["a"]["x"]
    d["a"]["w"] = 5
    d["b"].clear()
    print(d, f"{d['a']}", str(d["a"]) + "|", dict(d["a"]))
    d["b"].update(d["a"])
    d["a"]["w"] -= 2
    print(d["b"], d["a"].pop("w"), d["a"].pop("none", -1), d["a"].get("none", 7), d)
    copied = {k: dict(v) for k, v in d.items()}
    copied["a"]["y"] = 99
    print(d["a"]["y"], copied["a"]["y"], {k: len(v) for k, v in d.items()})
    print(all(v for v in d.values()), any(not v for v in d.values()))


if __name__ == "__main__":
    main()
