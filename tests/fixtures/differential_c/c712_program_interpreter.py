"""A tokenizer, parser and evaluator for a small language."""

from dataclasses import dataclass, field
from enum import Enum


class Kind(Enum):
    NUMBER = "number"
    NAME = "name"
    OP = "op"
    END = "end"


@dataclass
class Token:
    kind: Kind
    text: str
    line: int


class ParseError(Exception):
    pass


KEYWORDS = {"let", "while", "if", "print", "end"}
PRECEDENCE: dict[str, int] = {"<": 1, "==": 1, "+": 2, "-": 2, "*": 3, "/": 3, "%": 3}


def tokenize(source: str) -> list[Token]:
    tokens: list[Token] = []
    line = 1
    i = 0
    while i < len(source):
        c = source[i]
        if c == "\n":
            line += 1
            i += 1
        elif c.isspace():
            i += 1
        elif c.isdigit():
            start = i
            while i < len(source) and source[i].isdigit():
                i += 1
            tokens.append(Token(Kind.NUMBER, source[start:i], line))
        elif c.isalpha():
            start = i
            while i < len(source) and (source[i].isalnum() or source[i] == "_"):
                i += 1
            tokens.append(Token(Kind.NAME, source[start:i], line))
        elif source[i : i + 2] == "==":
            tokens.append(Token(Kind.OP, "==", line))
            i += 2
        elif c in "+-*/%<=();":
            tokens.append(Token(Kind.OP, c, line))
            i += 1
        else:
            raise ParseError(f"line {line}: unexpected {c!r}")
    tokens.append(Token(Kind.END, "", line))
    return tokens


class Expr:
    def evaluate(self, env: dict[str, int]) -> int:
        raise NotImplementedError


class Number(Expr):
    def __init__(self, value: int) -> None:
        self.value = value

    def evaluate(self, env: dict[str, int]) -> int:
        return self.value


class Name(Expr):
    def __init__(self, name: str) -> None:
        self.name = name

    def evaluate(self, env: dict[str, int]) -> int:
        if self.name not in env:
            raise NameError(f"unknown name {self.name}")
        return env[self.name]


class Binary(Expr):
    def __init__(self, op: str, left: Expr, right: Expr) -> None:
        self.op = op
        self.left = left
        self.right = right

    def evaluate(self, env: dict[str, int]) -> int:
        a = self.left.evaluate(env)
        b = self.right.evaluate(env)
        if self.op == "+":
            return a + b
        if self.op == "-":
            return a - b
        if self.op == "*":
            return a * b
        if self.op == "/":
            return a // b
        if self.op == "%":
            return a % b
        if self.op == "<":
            return 1 if a < b else 0
        return 1 if a == b else 0


@dataclass
class Statement:
    kind: str
    name: str
    value: Expr
    body: list["Statement"] = field(default_factory=list)


class Parser:
    def __init__(self, tokens: list[Token]) -> None:
        self.tokens = tokens
        self.at = 0

    def peek(self) -> Token:
        return self.tokens[self.at]

    def take(self) -> Token:
        token = self.tokens[self.at]
        self.at += 1
        return token

    def expect(self, text: str) -> None:
        token = self.take()
        if token.text != text:
            raise ParseError(f"line {token.line}: expected {text!r}, got {token.text!r}")

    def primary(self) -> Expr:
        token = self.take()
        if token.kind == Kind.NUMBER:
            return Number(int(token.text))
        if token.kind == Kind.NAME:
            return Name(token.text)
        if token.text == "(":
            inner = self.expression(1)
            self.expect(")")
            return inner
        raise ParseError(f"line {token.line}: unexpected {token.text!r}")

    def expression(self, least: int) -> Expr:
        left = self.primary()
        while PRECEDENCE.get(self.peek().text, 0) >= least:
            op = self.take().text
            right = self.expression(PRECEDENCE[op] + 1)
            left = Binary(op, left, right)
        return left

    def block(self) -> list[Statement]:
        body: list[Statement] = []
        while self.peek().kind != Kind.END and self.peek().text != "end":
            body.append(self.statement())
        return body

    def statement(self) -> Statement:
        word = self.take()
        if word.text not in KEYWORDS:
            raise ParseError(f"line {word.line}: expected a statement, got {word.text!r}")
        name = ""
        if word.text == "let":
            name = self.take().text
            self.expect("=")
        value = self.expression(1)
        self.expect(";")
        made = Statement(word.text, name, value)
        if word.text in ("while", "if"):
            made.body = self.block()
            self.expect("end")
        return made


class Machine:
    def __init__(self) -> None:
        self.env: dict[str, int] = {}
        self.output: list[str] = []
        self.steps = 0

    def run(self, body: list[Statement]) -> None:
        for statement in body:
            self.steps += 1
            if statement.kind == "let":
                self.env[statement.name] = statement.value.evaluate(self.env)
            elif statement.kind == "print":
                self.output.append(str(statement.value.evaluate(self.env)))
            elif statement.kind == "if":
                if statement.value.evaluate(self.env):
                    self.run(statement.body)
            else:
                while statement.value.evaluate(self.env):
                    self.run(statement.body)


PROGRAM = """
let n = 1;
let best = 0;
let which = 0;
while n < 300;
  let x = n;
  let count = 0;
  while 1 < x;
    let odd = x % 2;
    if odd == 1;
      let x = 3 * x + 1;
    end
    if odd == 0;
      let x = x / 2;
    end
    let count = count + 1;
  end
  if best < count;
    let best = count;
    let which = n;
  end
  let n = n + 1;
end
print which;
print best * (2 + 3) - 1;
"""


def main() -> None:
    machine = Machine()
    machine.run(Parser(tokenize(PROGRAM)).block())
    print("\n".join(machine.output), machine.steps)
    total = 0
    for _ in range(5):
        total += len(Parser(tokenize(PROGRAM)).block())
    print(total)
    for bad in ["let 1 = 2;", "print (1;", "print $;", "print y;"]:
        try:
            Machine().run(Parser(tokenize(bad)).block())
        except (ParseError, NameError) as e:
            print("error:", e)


if __name__ == "__main__":
    main()
