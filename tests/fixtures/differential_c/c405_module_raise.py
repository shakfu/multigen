"""C405: an exception of the module that its own statements raise, caught and not."""


class E2(ValueError):
    def __init__(self, code: int) -> None:
        super().__init__("code " + str(code))
        self.code = code


print("a")
try:
    raise E2(4)
except E2 as e:
    print(e.code, e)
raise E2(40)
