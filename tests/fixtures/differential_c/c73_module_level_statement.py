"""C73: a module-level statement runs before main()."""

print("loaded")


def main() -> int:
    print("main")
    return 0


if __name__ == "__main__":
    main()
