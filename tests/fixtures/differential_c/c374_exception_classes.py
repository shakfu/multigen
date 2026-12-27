"""C374: handlers catch subclasses; the last exception is not caught."""


class AppError(Exception):
    pass


class NotFound(AppError):
    pass


class BadValue(ValueError):
    pass


class BadKey(KeyError):
    pass


def f(n: int) -> int:
    if n == 0:
        raise NotFound("nf")
    if n == 1:
        raise BadValue("bv")
    if n == 2:
        raise BadKey("bk")
    if n == 3:
        raise AppError(42)
    if n == 4:
        raise NotFound()
    if n == 5:
        raise ValueError("plain")
    return n


def main() -> None:
    for i in range(7):
        try:
            print(f(i))
        except (NotFound, BadKey) as e:
            print("A", e)
        except ValueError as e:
            print("V", e)
        except Exception as e:
            print("E", e)
    for i in range(4):
        try:
            try:
                f(i)
            except AppError as e:
                print("inner", e)
                raise
        except KeyError as e:
            print("key", e)
        except Exception as e:
            print("outer", e)
    raise NotFound("end")


if __name__ == "__main__":
    main()
