"""C375: fields, methods and __str__ of exceptions, kept after the handler and raised again."""


class HttpError(Exception):
    default = 500

    def __init__(self, status: int, reason: str, tags: list[str]) -> None:
        super().__init__(f"{status} {reason}")
        self.status = status
        self.reason = reason
        self.tags = tags

    def retry(self) -> bool:
        return self.status >= self.default


class Missing(HttpError):
    def __init__(self, path: str) -> None:
        super().__init__(404, "missing " + path, [path])
        self.path = path


class Coded(ValueError):
    def __init__(self, code: int) -> None:
        self.code = code

    def __str__(self) -> str:
        return f"code<{self.code}>"


def get(i: int) -> str:
    if i == 0:
        raise Missing("/x" + str(i))
    if i == 1:
        raise HttpError(503, "busy", ["a", "b"])
    if i == 2:
        raise Coded(7)
    return "ok"


def wrap(i: int) -> str:
    try:
        return get(i)
    except Missing as e:
        print("log", e.path, e)
        raise
    except Coded as e:
        raise HttpError(e.code, str(e), []) from e


def main() -> None:
    for i in range(4):
        try:
            print(wrap(i))
        except HttpError as err:
            print(err.status, err.reason, err.tags, err.retry(), err, f"{err}!", isinstance(err, Missing))
            if isinstance(err, Missing):
                print(err.path)
    kept: list[HttpError] = []
    for i in range(2):
        try:
            get(i)
        except HttpError as err:
            kept.append(err)
    print([k.status for k in kept], kept[0].tags)
    try:
        get(2)
    except ValueError as e:
        print("as value", e)
    raise Coded(9)


if __name__ == "__main__":
    main()
