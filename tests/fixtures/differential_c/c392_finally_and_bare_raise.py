"""C392: finally with `raise`, a global counter and a return from main."""

count: int = 0


def gen(n: int) -> int:
    global count
    i = 0
    total = 0
    while i < n:
        i += 1
        try:
            if i % 5 == 0:
                raise ValueError(f"bad {i}")
            if i % 3 == 0:
                continue
            total += i
        except ValueError as e:
            total += len(str(e))
        finally:
            count += 1
    return total


def reraise() -> None:
    try:
        try:
            raise ValueError("v")
        except ValueError:
            try:
                raise
            finally:
                print("mid")
    finally:
        try:
            raise KeyError("in")
        except KeyError as k:
            print("k", k)


def raise_in_finally(n: int) -> None:
    try:
        raise IndexError("handled")
    except IndexError:
        try:
            if n:
                raise KeyError("pending")
        finally:
            raise


def main() -> None:
    for n in range(2):
        try:
            raise_in_finally(n)
        except Exception as e:
            print(e)
    print(gen(20), count)
    try:
        reraise()
    except ValueError as e:
        print("out", e)
    try:
        print("in main")
        return
    finally:
        print("bye")


if __name__ == "__main__":
    main()
