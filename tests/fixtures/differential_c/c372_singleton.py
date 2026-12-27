"""C372: a class attribute that is None until first used."""


class Config:
    _instance: "Config | None" = None

    def __init__(self) -> None:
        self.v = 1

    @classmethod
    def get(cls) -> "Config":
        if cls._instance is None:
            print("make")
            cls._instance = Config()
        return cls._instance


def main() -> None:
    a = Config.get()
    a.v = 5
    print(Config.get().v, Config.get() is a)


if __name__ == "__main__":
    main()
