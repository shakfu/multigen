from collections import deque


def main() -> None:
    q = deque([1])
    try:
        q.remove(2)
    except ValueError as e:
        print(e)


main()
