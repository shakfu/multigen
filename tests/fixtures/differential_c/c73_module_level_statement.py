"""C73: a module-level statement other than a constant is refused, not dropped."""

print("loaded")


def main() -> int:
    print("main")
    return 0


if __name__ == "__main__":
    main()
