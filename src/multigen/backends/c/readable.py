"""The last pass over the generated C: names, parentheses, casts, comments and layout, for a person who reads it.

It changes tokens that make no difference to a compiler, so the program compiles to the same instructions as before;
`tests/test_c_readable.py` compares them.
"""

from __future__ import annotations

import ast
import io
import re
import tokenize

from .reserved_names import C_RESERVED_NAMES

_TOKEN = re.compile(
    r"""(?P<space>[ \t]+|\\\n)|(?P<newline>\n)
    |(?P<comment>/\*.*?\*/|//[^\n]*)
    |(?P<directive>\#(?:[^\n\\]|\\\n|\\.)*)
    |(?P<text>"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')
    |(?P<name>[A-Za-z_]\w*)
    |(?P<number>\.?\d(?:[eEpP][+-]|[\w.])*)
    |(?P<mark>->|\+\+|--|<<=|>>=|\.\.\.|<<|>>|&&|\|\||[-+*/%&|^=!<>]=|.)""",
    re.X | re.S,
)
_NAME = re.compile(r"[A-Za-z_]\w*")
_MARKER = re.compile(r"/\*@(\d+)\*/")
_RUNTIME_LOCALS = (
    "__mgen_call",
    "__mgen_new",
    "__mgen_old",
    "__mgen_scope",
    "__mgen_slot",
    "__mgen_some",
    "__mgen_try",
)
_MADE_BY_MACROS = ("__mgen_kept_", "__mgen_own_")  # MGEN_KEEP(x) declares __mgen_kept_x.
_KEYWORDS = frozenset(
    "auto break case char const continue default do double else enum extern float for goto if inline int long register "
    "restrict return short signed sizeof static struct switch typedef union unsigned void volatile while bool true false "
    "NULL main".split()
)
_BEFORE_VALUE = {"(", ",", "=", "return", "[", ";", "+=", "-=", "*=", "/=", "%=", "|=", "&=", "^="}
_AFTER_VALUE = {")", ",", ";", "]"}
_AFTER_NAME = _AFTER_VALUE | {"==", "!=", "<=", ">=", "<", ">", "?", ":", "&&", "||", "->", ".", "[", "/", "%", "}"}
_POSTFIX = {".", "->", "[", "(", "++", "--"}
_ASSIGNS = {"=", "+=", "-=", "*=", "/=", "%=", "|=", "&=", "^=", "<<=", ">>=", "++", "--"}
_TYPES = {"long", "double", "size_t", "int", "char", "void", "bool", "const", "unsigned", "intptr_t", "*"}
_CLOSED_BY = {"(": ")", "[": "]", "{": "}"}


class _Token:
    __slots__ = ("kind", "text")

    def __init__(self, kind: str, text: str) -> None:
        self.kind = kind
        self.text = text


def _tokens(code: str) -> list[_Token]:
    return [_Token(m.lastgroup or "mark", m[0]) for m in _TOKEN.finditer(code)]


# Names.


def _names_in(tokens: list[_Token]) -> set[str]:
    """Return the names of the tokens. The parameters of a macro are local to it."""
    found: set[str] = set()
    for token in tokens:
        if token.kind == "name":
            found.add(token.text)
        elif token.kind == "directive":
            given = re.match(r"#define \w+\(([^)]*)\)", token.text)
            found |= set(_NAME.findall(token.text)) - set(_NAME.findall(given[1]) if given else ())
    return found


def _functions(tokens: list[_Token]) -> tuple[list[_Token], list[list[_Token]]]:
    """Return the tokens outside functions, and those of each block at the top level."""
    outside: list[_Token] = []
    blocks: list[list[_Token]] = []
    start = 0  # Of the declaration that a block belongs to, so that parameters count as inside.
    depth = 0
    for at, token in enumerate(tokens):
        if token.kind == "directive" and not depth:
            outside += tokens[start : at + 1]
            start = at + 1
        elif token.kind == "mark" and token.text in "{}":
            depth += 1 if token.text == "{" else -1
            if not depth:
                blocks.append(tokens[start : at + 1])
                start = at + 1
        elif token.text == ";" and token.kind == "mark" and not depth:
            outside += tokens[start : at + 1]
            start = at + 1
    return outside + tokens[start:], blocks


def _shorter_names(tokens: list[_Token]) -> None:
    """Give each temporary `__mgen_x1_` a name that nothing else in its function has, such as `x`."""
    outside, blocks = _functions(tokens)
    everywhere = _names_in(outside) | C_RESERVED_NAMES | _KEYWORDS
    everywhere |= {t.text for block in blocks for t in block[: next(i for i, t in enumerate(block) if t.text == "{")]}
    for block in blocks:
        _rename(block, everywhere | _names_in(block), {n for n in everywhere if n.startswith("__mgen_")})


def _rename(tokens: list[_Token], taken: set[str], kept: set[str]) -> None:
    made: dict[str, str] = {}

    def shorter(name: str) -> str:
        for prefix in _MADE_BY_MACROS:
            if name.startswith(prefix):
                return prefix + (shorter(rest) if (rest := name[len(prefix) :]).startswith("__mgen_") else rest)
        if not name.startswith("__mgen_") or name in _RUNTIME_LOCALS or name in kept:
            return name
        if name not in made:
            base = re.sub(r"\d+$", "", name.replace("__mgen_", "").strip("_")).strip("_") or "value"
            chosen, count = base, 1
            while chosen in taken or not chosen.isidentifier():
                count += 1
                chosen = f"{base}{count}"
            taken.add(chosen)
            made[name] = chosen
        return made[name]

    for token in tokens:
        if token.kind == "name":
            token.text = shorter(token.text)


# Parentheses and casts.


class _Expressions:
    """Removes parentheses and casts that change nothing. `code` holds the tokens without space and comments."""

    def __init__(self, tokens: list[_Token]) -> None:
        self._code = [t for t in tokens if t.kind not in ("space", "newline", "comment", "directive")]
        self._gone: set[int] = set()

    def simplify(self) -> None:
        while self._pass():
            self._code = [t for i, t in enumerate(self._code) if i not in self._gone]
            self._gone = set()

    def _pass(self) -> bool:
        self._ends = self._pairs()
        self._starts = {end: start for start, end in self._ends.items()}
        self._numbers = self._declared()
        for at, token in enumerate(self._code):
            if token.text == "(" and at in self._ends and at not in self._gone:
                if self._is_one_value(at, self._ends[at]):
                    end = self._ends[at]
                    self._drop(*range(at + 1, at + 7), end - 2, end - 1)  # `({ (void)__mgen_scope; x; })` is `(x)`.
                    continue
                if self._is_statement(at, self._ends[at]):
                    self._drop(at, self._ends[at], self._ends[at] + 1)  # `({ f(); });` is a block.
                    continue
                self._at(at, self._ends[at])
        return bool(self._gone)

    def _pairs(self) -> dict[int, int]:
        ends, waiting = {}, []
        for at, token in enumerate(self._code):
            if token.kind == "mark" and token.text in "([{":
                waiting.append(at)
            elif token.kind == "mark" and token.text in ")]}" and waiting:
                ends[waiting.pop()] = at
        return ends

    def _text(self, at: int) -> str:
        return self._code[at].text if 0 <= at < len(self._code) else ""

    def _drop(self, *places: int) -> None:
        for at in places:
            self._gone.add(at)
            self._code[at].text = ""

    def _is_chain(self, start: int, end: int) -> bool:
        """Report whether the tokens are a name, a call or a member, such as `a->b` or `f(x)`."""
        at = start
        if at >= end or self._code[at].kind != "name" or self._text(at) in _KEYWORDS - {"NULL", "true", "false"}:
            return False
        at += 1
        while at < end:
            if self._text(at) in ("->", ".") and at + 1 < end:
                at += 2
            elif self._text(at) in ("(", "[") and at in self._ends:
                at = self._ends[at] + 1
            else:
                return False
        return at == end

    def _outermost(self, start: int, end: int) -> set[str]:
        """Return the tokens that stand in no inner bracket."""
        found, at = set(), start
        while at < end:
            if self._code[at].kind == "mark":
                found.add(self._text(at))
            at = self._ends.get(at, at) + 1
        return found

    def _caller(self, at: int) -> str:
        """Return the name before the bracket around a token, as `f` for a token of `f(...)`."""
        depth = 0
        while at > 0:
            at -= 1
            if at in self._starts:
                at = self._starts[at]
            elif self._text(at) in ("(", "[", "{"):
                return self._text(at - 1) if self._text(at) == "(" else ""
            elif self._text(at) == ";" and not depth:
                return ""
        return ""

    def _is_cast(self, end: int) -> bool:
        start = self._starts.get(end)
        return start is not None and all(self._text(i) in _TYPES for i in range(start + 1, end)) and end > start + 1

    def _at(self, start: int, end: int) -> None:
        before, after = self._text(start - 1), self._text(end + 1)
        if any(i in self._gone for i in (start - 1, start + 1, end - 1, end + 1)):
            return
        if self._is_cast(end):
            self._cast(start, end)
            return
        points = self._text(start + 1) == "*" and self._is_chain(start + 2, end)
        if points and before == "&" and after not in _POSTFIX and not self._is_operand(start - 2):
            self._drop(start - 1, start, start + 1, end)  # &(*xs)
            return
        if points and after == ".":
            self._drop(start, start + 1, end)  # (*x).y
            self._code[end + 1].text = "->"
            return
        if (
            self._text(start + 1) == "{"
            or self._caller(start).isupper()
            or self._caller(start) in ("__typeof__", "__attribute__")
        ):
            return
        if self._is_chain(start + 1, end):
            cast = before == ")" and self._is_cast(start - 1)
            free = not self._is_operand(start - 1) or cast
            if free and after in _AFTER_NAME and not (cast and after in _POSTFIX):
                self._drop(start, end)
        elif before in _BEFORE_VALUE and after in _AFTER_VALUE:
            if not self._outermost(start + 1, end) & (_ASSIGNS | {","}):
                self._drop(start, end)

    def _is_statement(self, start: int, end: int) -> bool:
        block = self._text(start + 1) == "{" and self._ends.get(start + 1) == end - 1
        if not block or self._text(end + 1) != ";" or self._text(start - 1) not in ("{", "}", ";"):
            return False
        around = self._starts.get(end + 2)
        return around is None or self._text(around - 1) != "("  # Else it is the value of `({ ...; })`.

    def _is_one_value(self, start: int, end: int) -> bool:
        """Report whether the tokens are `({ (void)__mgen_scope; x; })`, which the converter writes to need a scope."""
        begins = [self._text(i) for i in range(start + 1, start + 7)] == ["{", "(", "void", ")", "__mgen_scope", ";"]
        return begins and self._text(end - 2) == ";" and ";" not in self._outermost(start + 7, end - 2)

    def _is_operand(self, at: int) -> bool:
        """Report whether a value ends at this token, so that what follows is a call or a binary operator."""
        if at < 0:
            return False
        return self._text(at) in (")", "]") or (
            self._code[at].kind in ("name", "number", "text") and self._text(at) not in ("return", "else", "case")
        )

    def _declared(self) -> dict[str, str]:
        """Return the names that every declaration in the file gives one type, `long long` or `double`."""
        found: dict[str, str] = {}
        for at, token in enumerate(self._code):
            if token.kind != "name" or token.text in _KEYWORDS:
                continue
            before = self._text(at - 1)
            if before == "double" or (before == self._text(at - 2) == "long" and self._text(at - 3) != "unsigned"):
                kind = "double" if before == "double" else "long long"
            elif before == "*" or (at and self._code[at - 1].kind == "name" and before not in ("return", "else")):
                kind = ""
            else:
                continue
            found[token.text] = kind if found.get(token.text, kind) == kind else ""
        return found

    def _cast(self, start: int, end: int) -> None:
        """Drop `(long long)` before a name or a call that has the type already."""
        kind = " ".join(self._text(i) for i in range(start + 1, end))
        if kind not in ("long long", "double") or self._code[end + 1].kind != "name":
            return
        last, at = end + 1, end + 2
        if self._text(at) == "->":
            last, at = end + 3, end + 4
        if self._text(at) == "(" and at in self._ends:
            at = self._ends[at] + 1
        if self._text(at) in _AFTER_VALUE and self._numbers.get(self._text(last)) == kind:
            self._drop(start, *range(start + 1, end), end)


# Comments.


def comments_of(source: str) -> dict[int, list[str]]:
    """Return the comments of a Python program by the line of the statement that each belongs to."""
    lines: dict[int, int] = {}  # The line of each statement, and its column.
    spans: list[tuple[int, int]] = []
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, ast.stmt):
            first = min([node.lineno, *(d.lineno for d in getattr(node, "decorator_list", []))])
            lines.setdefault(node.lineno, node.col_offset)
            body = getattr(node, "body", None)
            last = body[0].lineno - 1 if isinstance(body, list) and body else node.end_lineno or node.lineno
            spans.append((first, max(last, node.lineno)))
    found: dict[int, list[str]] = {}
    for token in tokenize.generate_tokens(io.StringIO(source).readline):
        text = re.sub(r"(\\|\?\?/|\s)+$", "", token.string.lstrip("#!"))  # Either joins the next line to the comment.
        text = text.strip()
        if token.type != tokenize.COMMENT or not text or re.match(r"(type:|noqa|pragma|fmt:|pylint|-\*-)", text):
            continue
        line, column = token.start
        if token.line[:column].strip():  # It follows code.
            within = [first for first, last in spans if first <= line <= last]
            place = max(within, default=0)
            place = next((n for n in sorted(lines) if n >= place), 0) if place else 0
        else:
            place = next((n for n in sorted(lines) if n > line), 0)
            if place and lines[place] < column:
                continue  # It ends a block, so it says nothing about the next statement.
        if place:
            found.setdefault(place, []).append(text)
    return found


def _with_comments(code: str, comments: dict[int, list[str]]) -> str:
    """Write the comments of each marked statement, once."""
    left = dict(comments)

    def shown(match: re.Match[str]) -> str:
        return "".join(f"// {text}\n" for text in left.pop(int(match[1]), []))

    return re.sub(_MARKER.pattern + r"\n?", shown, code)


# Layout.


class _Layout:
    """Writes one statement on each line, indented by the brackets around it."""

    def __init__(self, tokens: list[_Token]) -> None:
        self._tokens = [t for t in tokens if t.text]
        self._lines: list[str] = []
        self._line: list[str] = []
        self._open: list[tuple[str, int]] = []  # Each open bracket, and the indent of its line.
        self._indent = 0
        self._ended = False  # A line ended before the generated text had a line end.

    def write(self) -> str:
        for at, token in enumerate(self._tokens):
            text = token.text
            if token.kind == "newline":
                self._newline()
                continue
            if token.kind == "space":
                if self._line and not self._line[-1].endswith(" "):
                    self._line.append(" ")
                continue
            if token.kind == "directive" and not self._line:
                self._lines.append(text.rstrip())
                self._ended = True
                continue
            if token.kind == "mark" and text in ")]}":
                kind = self._open.pop() if self._open else ("(", 0)
                if kind[0] == "{" and self._line:
                    self._end_line()
                if not self._line:
                    self._indent = kind[1]
                self._line.append(text)
                if kind[0] == "{" and self._ends_line(at):
                    self._end_line()
                continue
            if not self._line:
                self._begin_line()
            self._line.append(text)
            if token.kind == "mark" and text in "([{":
                block = text == "{" and self._is_block(at)
                self._open.append(("{" if block else "(" if text != "[" else "[", self._indent))
                if block:
                    self._end_line()
            elif text == ";" and self._open[-1:] and self._open[-1][0] == "{" or (text == ";" and not self._open):
                if not self._comment_follows(at):
                    self._end_line()
            elif token.kind == "comment" and text.startswith("//"):
                self._end_line()
        self._end_line()
        return "\n".join(self._lines).strip("\n") + "\n"

    def _begin_line(self) -> None:
        self._indent = self._open[-1][1] + 4 if self._open else 0

    def _end_line(self) -> None:
        text = "".join(self._line).strip()
        self._line = []
        if text:
            self._lines.append(" " * self._indent + text)
            self._ended = True

    def _newline(self) -> None:
        """End the line as the generated text does; a second line end is an empty line."""
        if self._line:
            self._end_line()
        elif not self._ended and self._lines and self._lines[-1] and not self._lines[-1].endswith("{"):
            self._lines.append("")
        self._ended = False

    def _next(self, at: int) -> _Token | None:
        return next((t for t in self._tokens[at + 1 :] if t.kind not in ("space", "newline")), None)

    def _comment_follows(self, at: int) -> bool:
        for token in self._tokens[at + 1 :]:
            if token.kind != "space":
                return token.kind == "comment"
        return False

    def _previous(self, at: int) -> int:
        at -= 1
        while at >= 0 and self._tokens[at].kind in ("space", "newline", "comment"):
            at -= 1
        return at

    def _is_block(self, at: int) -> bool:
        """Report whether a `{` begins statements or members, and not an initializer."""
        before = self._previous(at)
        if before < 0:
            return True
        text = self._tokens[before].text
        if text in ("=", ",", "{", "return", "["):
            return text == "{" and self._open[-1:] != [] and self._open[-1][0] == "{"
        if text != ")":
            return True
        depth = 0
        while before >= 0:  # `(char[32]){0}` has no name before the `(`, unlike `if (x) {`.
            depth += {")": 1, "(": -1}.get(self._tokens[before].text, 0) if self._tokens[before].kind == "mark" else 0
            if not depth:
                break
            before -= 1
        return self._tokens[self._previous(before)].kind == "name"

    def _ends_line(self, at: int) -> bool:
        """Report whether the line ends after a `}` of a block."""
        after = self._next(at)
        if after is None or after.kind == "comment":
            return True
        if after.text in (")", ";", ",", "else", "]") or after.text.startswith(
            ("MGEN_CATCH", "MGEN_END", "MGEN_FINALLY")
        ):
            self._line.append("" if after.text in (")", ";", ",", "]") else " ")
            return False
        return after.text != "while" and not self._names_a_type(at)

    def _names_a_type(self, at: int) -> bool:
        """Report whether `} Name;` follows, which ends a typedef."""
        after = [t for t in self._tokens[at + 1 : at + 6] if t.kind not in ("space", "newline")]
        return len(after) > 1 and after[0].kind == "name" and after[1].text == ";" and bool(self._line)


def _without_unused(code: str) -> str:
    """Remove repeated includes, and the containers that nothing names."""
    seen: set[str] = set()
    lines = []
    for line in code.split("\n"):
        if line.startswith("#include") and "/" not in line and "multigen_odict" not in line and "_str_map" not in line:
            if line in seen:
                continue
            seen.add(line)
        lines.append(line)
    blocks = "\n".join(lines).split("\n\n")
    for at, block in enumerate(blocks):
        if made := re.match(r"\s*#define (?:i_type|MGEN_STR_MAP_T) (\w+?)(?:_index)?\n", block):
            if not re.search(rf"\b{made[1]}(?:_|\b)", "\n\n".join(blocks[:at] + blocks[at + 1 :])):
                blocks[at] = ""
    return "\n\n".join(b for b in blocks if b)


_MACROS = (  # Of multigen_scope.h, for code that the converter writes out.
    (r"mgen_temps_release\(__mgen_scope\.mark\);", r"MGEN_FREE_TEMPS();"),
    (r"\(\{ __mgen_kept_(\w+) = NULL; \1; \}\)", r"MGEN_MOVE_KEPT(\1)"),
    (r"\(\{ __auto_type (\w+) = (\w+); \2 = NULL; \1; \}\)", r"MGEN_MOVE(\2)"),
)


_HEADS = (
    (r"^(static [^\n;{]*\));\n(?=\1 \{)", ""),  # A prototype right before its definition.
    (r"^([A-Za-z_][^\n;]*\))\n\{$", r"\1 {"),
)


def _with_macros(code: str) -> str:
    for pattern, text in (*_MACROS, *_HEADS):
        code = re.sub(pattern, text, code, flags=re.M)
    return code


def readable(code: str, comments: dict[int, list[str]]) -> str:
    """Return generated C as a person would lay it out, with the comments of the Python program."""
    tokens = _tokens(_with_comments(_with_macros(_without_unused(code)), comments))
    _shorter_names(tokens)
    _Expressions(tokens).simplify()
    return _Layout(tokens).write()
