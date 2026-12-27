"""C318: dict views read at once: printed, searched, joined and measured."""


def main() -> None:
    ages = {"ann": 3, "bob": 5}
    print(ages.keys(), ages.values(), str(ages.keys()), f"{ages.values()}")
    print("ann" in ages.keys(), len(ages.values()), ",".join(ages.keys()), not ages.keys())
    print(list(ages.keys())[0], list(ages.items())[1], sorted(ages.values())[-1])
    names = ["cy"]
    names.extend(ages.keys())
    print(names == ["cy", "ann", "bob"], ("ann", 3) in ages.items())


if __name__ == "__main__":
    main()
