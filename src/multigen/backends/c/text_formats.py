"""Text formatting: `%`, `str.format`, `!r`, `format()`, `hex()`, `oct()` and `bin()`, as f-strings.

The converter translates only f-strings, so each form becomes one. A template must be a literal or a module constant:
C has no types at run time to choose a conversion by. `pow()` and `divmod()` become operators.
"""

from __future__ import annotations

import ast
import re
import string
from typing import NoReturn, TypeVar

from .inheritance import refusal
from .tuple_values import called

POW_MOD = "multigen_pow_mod"
_BASES = {"hex": "#x", "oct": "#o", "bin": "#b"}
_BUILTINS = frozenset({*_BASES, "format", "pow", "divmod", "str", "repr"})
_PURE = frozenset({"abs", "float", "int", "len", "max", "min", "ord", "repr", "round", "str", "sum"})
_DIRECTIVE = re.compile(
    r"%(?P<key>\([^)]*\))?(?P<flags>[-+ #0]*)(?P<width>\d+|\*)?(?:\.(?P<prec>\d+|\*)?)?[hlL]?(?P<type>.?)"
)
_Node = TypeVar("_Node", bound=ast.AST)


def _copied(new: _Node, old: ast.AST) -> _Node:
    return ast.fix_missing_locations(ast.copy_location(new, old))


def _call(name: str, *args: ast.expr) -> ast.Call:
    return ast.Call(ast.Name(name, ast.Load()), list(args), [])


def _spec(text: str) -> ast.JoinedStr | None:
    return ast.JoinedStr([ast.Constant(text)]) if text else None


def is_truncated(field: ast.FormattedValue) -> bool:
    """Report whether a field is a `%d`, which makes a float an int."""
    return getattr(field, "truncated", False)


def is_lone(field: ast.FormattedValue) -> bool:
    """Report whether a field holds all that follows `%`, which would be the operands if it were a tuple."""
    return getattr(field, "lone", False)


class _Formats(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        stored = [n.id for n in ast.walk(tree) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)]
        stored += [n.arg for n in ast.walk(tree) if isinstance(n, ast.arg)]
        stored += [n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))]
        stored += [
            a.asname or a.name for n in ast.walk(tree) if isinstance(n, (ast.Import, ast.ImportFrom)) for a in n.names
        ]
        self._builtins = _BUILTINS - set(stored)
        self._pure = _PURE - set(stored)
        self._templates: dict[str, str] = {}
        for stmt in tree.body:
            targets = stmt.targets if isinstance(stmt, ast.Assign) else []
            if isinstance(stmt, ast.AnnAssign):
                targets = [stmt.target]
            value = getattr(stmt, "value", None)
            if isinstance(value, ast.Constant) and isinstance(value.value, str) and len(targets) == 1:
                if isinstance(targets[0], ast.Name) and stored.count(targets[0].id) == 1:
                    self._templates[targets[0].id] = value.value
        self._count = 0

    def _template(self, node: ast.expr) -> str | None:
        if isinstance(node, ast.Name):
            return self._templates.get(node.id)
        return node.value if isinstance(node, ast.Constant) and isinstance(node.value, str) else None

    def visit_FormattedValue(self, node: ast.FormattedValue) -> ast.FormattedValue:
        self.generic_visit(node)
        self._convert(node, node.conversion)
        return node

    def _convert(self, field: ast.FormattedValue, conversion: int) -> None:
        """Apply `!r` or `!s` to a field."""
        if isinstance(field.format_spec, ast.JoinedStr) and not field.format_spec.values:
            field.format_spec = None
        if conversion == ord("a"):
            raise refusal(field, f"{ast.unparse(field.value)}!a is not supported: use !r")
        name = "repr" if conversion == ord("r") else "str"
        if conversion != -1 and name not in self._builtins:
            raise refusal(
                field, f"the module defines {name}, so a conversion of {ast.unparse(field.value)} is not supported"
            )
        if conversion == ord("r") or (conversion == ord("s") and field.format_spec is not None):
            field.value = _copied(_call(name, field.value), field.value)
        field.conversion = -1

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if isinstance(node.func, ast.Attribute):
            text = self._template(node.func.value) if node.func.attr == "format" else None
            return node if text is None else self._format(node, text)
        name = called(node)
        if name not in self._builtins or name in ("str", "repr"):
            return node
        if node.keywords or any(isinstance(a, ast.Starred) for a in node.args):
            raise refusal(node, f"{ast.unparse(node)}: use positional arguments")
        given = len(node.args)
        if name in _BASES and given == 1:
            return self._joined([ast.FormattedValue(node.args[0], -1, _spec(_BASES[name]))], node)
        if name == "format" and given in (1, 2):
            text = self._template(node.args[1]) if given == 2 else ""
            if text is None:
                raise refusal(
                    node, f"{ast.unparse(node)}: the format must be a literal; f-strings take a computed width"
                )
            return self._joined([ast.FormattedValue(node.args[0], -1, _spec(text))], node)
        if name == "pow" and given == 2:
            return _copied(ast.BinOp(node.args[0], ast.Pow(), node.args[1]), node)
        if name == "pow" and given == 3:
            return _copied(_call(POW_MOD, *node.args), node)
        if name == "divmod" and given == 2:
            pairs = [self._read_twice(a) for a in node.args]
            quotient = ast.BinOp(pairs[0][0], ast.FloorDiv(), pairs[1][0])
            return _copied(ast.Tuple([quotient, ast.BinOp(pairs[0][1], ast.Mod(), pairs[1][1])], ast.Load()), node)
        raise refusal(node, f"{ast.unparse(node)}: {name} does not take {given} arguments")

    def _read_twice(self, expr: ast.expr) -> tuple[ast.expr, ast.expr]:
        """Return an operand and an expression that reads it again."""
        if isinstance(expr, (ast.Name, ast.Constant)):
            return expr, expr
        self._count += 1
        name = f"__mgen_operand_{self._count}"
        return ast.NamedExpr(ast.Name(name, ast.Store()), expr), ast.Name(name, ast.Load())

    def _joined(self, parts: list[ast.expr], old: ast.AST) -> ast.expr:
        """Return an f-string of fields and constants, or a constant if it has no field."""
        merged: list[ast.expr] = []
        for part in parts:
            last = merged[-1] if merged else None
            if isinstance(part, ast.Constant) and isinstance(last, ast.Constant):
                merged[-1] = ast.Constant(str(last.value) + str(part.value))
            elif not (isinstance(part, ast.Constant) and part.value == ""):
                merged.append(part)
        if all(isinstance(p, ast.Constant) for p in merged):
            return _copied(merged[0] if merged else ast.Constant(""), old)
        return _copied(ast.JoinedStr(merged), old)

    def visit_BinOp(self, node: ast.BinOp) -> ast.expr:
        self.generic_visit(node)
        text = self._template(node.left) if isinstance(node.op, ast.Mod) else None
        return node if text is None else self._percent(node, text)

    def _percent(self, node: ast.BinOp, text: str) -> ast.expr:
        """Rewrite `text % values`."""

        def refuse(why: str) -> NoReturn:
            raise refusal(node, f"{ast.unparse(node)}: {why}")

        values = node.right.elts if isinstance(node.right, ast.Tuple) else [node.right]
        if any(isinstance(v, ast.Starred) for v in values):
            refuse("`*` is not supported here")
        named = isinstance(node.right, ast.Dict) and re.search(r"%\(", text)
        if named:
            assert isinstance(node.right, ast.Dict)
            keys = [k.value if isinstance(k, ast.Constant) else None for k in node.right.keys]
            values = [*node.right.values]
        parts: list[ast.expr] = []
        used: list[int] = []
        end = 0
        for match in _DIRECTIVE.finditer(text):
            parts.append(ast.Constant(text[end : match.start()]))
            end = match.end()
            kind, flags, width, prec = match["type"], match["flags"], match["width"] or "", match["prec"]
            if match[0] == "%%":
                parts.append(ast.Constant("%"))
                continue
            if bool(match["key"]) != bool(named):
                refuse("use a tuple, or `%(name)s` with a dict written out")
            if named and match["key"][1:-1] not in keys:
                refuse(f"the dict has no key '{match['key'][1:-1]}'")
            used.append(keys.index(match["key"][1:-1]) if named else len(used))
            if used[-1] >= len(values):
                refuse(f"it gives {len(values)} value(s) and the text takes more; write a tuple of them")
            precise = "." in match[0]
            if kind not in tuple("diuxXofFeEgGsr") or "*" in (width, prec) or (precise and kind in tuple("diuxXo")):
                refuse(f"'{match[0]}' is not supported")
            if "#" in flags and kind in tuple("fFeEgG"):
                refuse(f"'{match[0]}' is not supported")
            field = ast.FormattedValue(values[used[-1]], -1, None)
            align = "<" if "-" in flags else ">" if width else ""
            size = width + (f".{prec or 0}" if precise else "")
            if kind in ("s", "r"):
                field.format_spec = _spec(align + size)
                self._convert(_copied(field, node), ord(kind))
            else:
                sign = "+" if "+" in flags else " " if " " in flags else ""
                zero = "0" if "0" in flags and "-" not in flags and width else ""
                form = "d" if kind in ("i", "u") else kind
                field.format_spec = _spec(
                    f"{'' if zero else align}{sign}{'#' if '#' in flags else ''}{zero}{size}{form}"
                )
                setattr(field, "truncated", form == "d")  # noqa: B010
            setattr(field, "lone", not named and not isinstance(node.right, ast.Tuple))  # noqa: B010
            parts.append(field)
        parts.append(ast.Constant(text[end:]))
        if not named and len(used) != len(values):
            refuse(f"it gives {len(values)} value(s); the text takes {len(used)}")
        self._check_reads(node, values, used)
        return self._joined(parts, node)

    def _format(self, node: ast.Call, text: str) -> ast.expr:
        """Rewrite `text.format(values)`."""

        def refuse(why: str) -> NoReturn:
            raise refusal(node, f"{ast.unparse(node)}: {why}")

        if any(isinstance(a, ast.Starred) for a in node.args) or any(k.arg is None for k in node.keywords):
            refuse("`*` and `**` are not supported here")
        values = [*node.args, *(k.value for k in node.keywords)]
        names = {k.arg: len(node.args) + i for i, k in enumerate(node.keywords)}
        used: list[int] = []
        counted: set[bool] = set()  # Whether each field is numbered by its position.

        def field_of(name: str) -> ast.expr:
            first, rest = re.fullmatch(r"([^.\[]*)(.*)", name, re.S).groups()  # type: ignore[union-attr]
            if first == "" or first.isdecimal():
                counted.add(first == "")
                if len(counted) > 1:
                    refuse("it mixes `{}` and `{0}`")
                at = sum(1 for u in used if u < len(node.args)) if first == "" else int(first)
                if at >= len(node.args):
                    refuse(f"it has no value {at}")
            elif first in names:
                at = names[first]
            else:
                refuse(f"it has no value '{first}'")
            used.append(at)
            read = values[at]
            for attribute, key in re.findall(r"\.([^.\[]+)|\[([^\]]+)\]", rest):
                if attribute:
                    read = ast.Attribute(read, attribute, ast.Load())
                else:
                    read = ast.Subscript(read, ast.Constant(int(key) if key.isdecimal() else key), ast.Load())
            return read

        def parts_of(template: str, nested: bool) -> list[ast.expr]:
            parts: list[ast.expr] = []
            try:
                pieces = list(string.Formatter().parse(template))
            except ValueError as e:
                refuse(str(e))
            for literal, name, spec, conversion in pieces:
                parts.append(ast.Constant(literal))
                if name is None:
                    continue
                if nested and (spec or conversion):
                    refuse("a field inside a format cannot have its own")
                field = ast.FormattedValue(field_of(name), -1, None)
                if spec:
                    inner = [p for p in parts_of(spec, True) if not (isinstance(p, ast.Constant) and not p.value)]
                    field.format_spec = ast.JoinedStr(inner)
                self._convert(_copied(field, node), ord(conversion) if conversion else -1)
                parts.append(field)
            return parts

        made = parts_of(text, False)
        self._check_reads(node, values, used)
        return self._joined(made, node)

    def _check_reads(self, node: ast.expr, values: list[ast.expr], used: list[int]) -> None:
        """Refuse a call among the values, unless each value is read once and in order as Python evaluates them."""
        if used == list(range(len(values))):
            return
        for value in values:
            for n in ast.walk(value):
                if isinstance(n, ast.NamedExpr) or (isinstance(n, ast.Call) and called(n) not in self._pure):
                    raise refusal(
                        node, f"{ast.unparse(node)}: bind {ast.unparse(value)} to a name first, as the text reorders it"
                    )


def rewrite_formats(tree: ast.Module) -> None:
    """Rewrite each form in place."""
    _Formats(tree).visit(tree)
