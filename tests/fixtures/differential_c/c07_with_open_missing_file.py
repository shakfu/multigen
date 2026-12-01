"""C7: with open() on a missing file raises instead of skipping the body."""


def main() -> int:
    with open("/nonexistent/zz") as f:
        print("inside")
    print("after")
    return 0


if __name__ == "__main__":
    main()
