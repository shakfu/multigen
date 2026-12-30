"""Rewrite generated C so that call arguments run right to left, as gcc runs them on x86-64.

C leaves the order unspecified, and clang and arm64 gcc run arguments left to right, so on those a
program that depends on the order still prints the right answer.
"""

import re

_TEXT = r'"(?:[^"\\]|\\.)*"|\'(?:[^\'\\]|\\.)*\''
_CALL = re.compile(rf"{_TEXT}|(?<![\w.>])([A-Za-z_]\w*)\(")
_COMMENT = re.compile(rf"({_TEXT})|//[^\n]*|/\*.*?\*/", re.DOTALL)
_DEFINED = re.compile(r"^[A-Za-z_][\w ]*\*?\s+\**([A-Za-z_]\w*)\([^;{}]*\)\s*[;{]", re.MULTILINE)
_NOT_CALLS = {"if", "for", "while", "switch", "return", "sizeof", "__typeof__", "assert"}


def _split_arguments(code: str, start: int) -> tuple[list[str], int]:
    """Return the arguments of the call whose `(` ends at `start`, and the position after its `)`."""
    args, begin, depth, quote, at = [], start, 1, "", start
    while depth:
        char = code[at]
        if quote:
            if char == "\\":
                at += 1
            elif char == quote:
                quote = ""
        elif char in "\"'":
            quote = char
        elif char in "([{":
            depth += 1
        elif char in ")]}":
            depth -= 1
            if not depth:
                args.append(code[begin:at])
        elif char == "," and depth == 1:
            args.append(code[begin:at])
            begin = at + 1
        at += 1
    return args, at


def right_to_left(code: str) -> str:
    """Bind the arguments of each call that holds a call to a user function, last argument first."""
    code = _COMMENT.sub(lambda m: m[1] or " ", code)  # An apostrophe in one would begin a literal.
    user = {name for name in _DEFINED.findall(code) if name != "main"}
    user.add("multigen_check_arguments")  # The arguments after it read the list that it checks.
    count = 0

    def calls_user(text: str) -> bool:
        return any(name in user for name in _CALL.findall(text))

    def movable(arg: str) -> bool:
        # An address, a literal and a scratch buffer have no order; a buffer would also leave scope.
        return not re.match(r"\s*(&|\"|'|\(char\[|-?\d|true\b|false\b|NULL\b)", arg)

    def rewrite(text: str) -> str:
        nonlocal count
        out, at = [], 0
        while match := _CALL.search(text, at):
            if match[1] is None:  # A literal, such as "P(x=".
                out.append(text[at : match.end()])
                at = match.end()
                continue
            args, end = _split_arguments(text, match.end())
            out.append(text[at : match.start()])
            name = match[1]
            args = [rewrite(arg) for arg in args]
            moved = [i for i, arg in enumerate(args) if movable(arg)]
            if name in _NOT_CALLS or name.startswith("MGEN_") or len(moved) < 2 or not any(map(calls_user, args)):
                out.append(f"{name}({','.join(args)})")
            else:
                count += 1
                binds = " ".join(f"__auto_type rtl_{count}_{i} = {args[i]};" for i in reversed(moved))
                held = [f"rtl_{count}_{i}" if i in moved else arg for i, arg in enumerate(args)]
                out.append(f"({{ {binds} {name}({','.join(held)}); }})")
            at = end
        return "".join(out) + text[at:]

    return rewrite(code)
