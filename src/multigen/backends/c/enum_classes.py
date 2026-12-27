"""`Enum` classes, rewritten as an ordinary class with one instance per member.

The members of an IntEnum, StrEnum, (int, Enum) and (str, Enum) are ints and strings too. They stay instances,
as their repr() is not that of the value; OptionalValues reads `.value` where the program needs an int or str.

`class Color(Enum): RED = 1` becomes a class with the fields `name` and `value`, and the module variable
`Color__RED__member = Color("RED", 1)`. Members are then compared, stored and counted as any instance is.
The class gets a prefix by which the converter knows that its instances may be dict keys and set elements.
"""

from __future__ import annotations

import ast
import copy
import re

from ..errors import UnsupportedFeatureError
from .inheritance import refusal
from .module_state import ENUM_PREFIX, MEMBER, literal_type

_ALL, _OF_VALUE, _OF_NAME = "__all_members", "__of_value", "__of_name"
_KINDS = {"Enum", "IntEnum", "StrEnum", "Flag", "IntFlag", "ReprEnum"}
# Kind -> the type of its values, and whether str() of a member is that of its value.
_VALUED = {"IntEnum": ("int", True), "StrEnum": ("str", True), "int": ("int", False), "str": ("str", False)}

_CLASS = """
class {held}:
    def __init__(self, name: str, value: {type}) -> None:
        self.name: str = name
        self.value: {type} = value
    def __str__(self) -> str:
        return {text}
    def __repr__(self) -> str:
        return "<{name}." + self.name + ": " + repr(self.value) + ">"
"""


def is_enum_class(name: str) -> bool:
    """Report whether a class is a rewritten Enum."""
    return name.startswith(ENUM_PREFIX)


def readable_members(message: str) -> str:
    """Return a diagnostic with the names of the source for those of enum members and classes."""
    message = re.sub(rf"\b(\w+?)__(\w+){MEMBER}\b", r"\1.\2", message)
    return re.sub(rf"\b{ENUM_PREFIX}|(?:{_ALL}|{_OF_VALUE}|{_OF_NAME})\b", "", message)


def _enum_kind(node: ast.ClassDef, enums: dict[str, str]) -> str:
    """Return the kind of Enum a class is: a class of the module `enum`, or the int or str it joins with Enum."""
    names = [ast.unparse(b) for b in node.bases]
    bases = [enums.get(n, "") for n in names]
    if not any(bases):
        return ""
    if len(bases) == 1 and bases[0] in ("Enum", "IntEnum", "StrEnum"):
        return bases[0]
    if len(bases) == 2 and names[0] in ("int", "str") and bases[1] == "Enum":
        return names[0]
    raise refusal(
        node,
        f"class {node.name}({', '.join(names)}): the supported enum classes are Enum, IntEnum, StrEnum, "
        "(int, Enum) and (str, Enum)",
    )


class _Enum:
    """One Enum class: its members in order, and which of them are other names for an earlier one."""

    def __init__(self, node: ast.ClassDef, kind: str, autos: set[str]) -> None:
        from .converter import _fold_constant

        if "__" in node.name:
            raise refusal(
                node, f"the name of the Enum {node.name} has two underscores in a row, which is not supported"
            )
        self.node = node
        self.kind = kind
        self.members: dict[str, str] = {}  # name -> the first member with its value
        self.values: dict[str, ast.expr] = {}
        self.uses: set[str] = set()  # the lookups that the module calls
        self.type: ast.expr | None = None
        self.methods: list[ast.stmt] = []
        known: dict[str, object] = {}
        for stmt in node.body:
            target = stmt.targets[0] if isinstance(stmt, ast.Assign) and len(stmt.targets) == 1 else None
            if isinstance(stmt, ast.FunctionDef):
                if stmt.name in ("__init__", "__new__", "__eq__", "__hash__", "_missing_", "_generate_next_value_"):
                    raise refusal(stmt, f"{node.name}.{stmt.name}() is not supported: an Enum's members are its values")
                special = stmt.name.startswith("__") and stmt.name not in ("__str__", "__repr__")
                if stmt.name == "__format__" or (special and kind in _VALUED):
                    raise refusal(
                        stmt, f"{node.name}.{stmt.name}() is not supported: the program uses that of the value"
                    )
                self.methods.append(stmt)
            elif isinstance(target, ast.Name) and isinstance(stmt, ast.Assign):
                if target.id.startswith("_"):
                    raise refusal(stmt, f"{node.name}.{target.id}: a member's name that starts with _ is not supported")
                value = stmt.value
                is_auto = isinstance(value, ast.Call) and ast.unparse(value.func) in autos and not value.args
                if is_auto and kind == "StrEnum":
                    value = ast.copy_location(ast.Constant(target.id.lower()), value)
                elif is_auto:
                    before = list(known.values())
                    if not all(type(v) is int for v in before) or (before and max(before) != before[-1]):  # type: ignore[type-var]
                        raise refusal(stmt, f"{node.name}.{target.id}: auto() must follow the highest int so far")
                    value = ast.copy_location(ast.Constant(before[-1] + 1 if before else 1), value)  # type: ignore[operator]
                try:
                    held = literal_type(value, lambda e: _fold_constant(e, known))
                    folded = _fold_constant(value, known) if not isinstance(value, ast.Tuple) else ast.unparse(value)
                except UnsupportedFeatureError:
                    held = None
                if held is None:
                    raise refusal(stmt, f"{node.name}.{target.id}: a member's value must be a constant")
                if self.type is not None and ast.unparse(held) != ast.unparse(self.type):
                    raise refusal(
                        stmt, f"{node.name} has values of the types {ast.unparse(self.type)} and {ast.unparse(held)}"
                    )
                if kind in _VALUED and ast.unparse(held) != _VALUED[kind][0]:
                    raise refusal(
                        stmt, f"{node.name}.{target.id}: a member of this Enum needs a value of type {_VALUED[kind][0]}"
                    )
                self.type = held
                self.members[target.id] = next((n for n, v in known.items() if v == folded), target.id)
                known[target.id] = folded
                self.values[target.id] = value if isinstance(value, ast.Tuple) else ast.Constant(folded)  # type: ignore[arg-type]
            elif not isinstance(stmt, ast.Pass) and not (
                isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Constant)
            ):
                raise refusal(stmt, f"{ast.unparse(stmt)}: only NAME = value and methods are supported in an Enum")
        if self.type is None:
            raise refusal(node, f"{node.name} has no members")

    @property
    def own(self) -> list[str]:
        """The members without the other names for them."""
        return [n for n, first in self.members.items() if n == first]

    def variable(self, member: str) -> str:
        """Return the module variable that holds a member."""
        return f"{self.node.name}__{self.members[member]}{MEMBER}"

    def statements(self) -> list[ast.stmt]:
        """Return the class, its members, and the lookups that the module uses."""
        name, held = self.node.name, ENUM_PREFIX + self.node.name
        assert self.type is not None
        kind = ast.unparse(self.type)
        text = "str(self.value)" if _VALUED.get(self.kind, ("", False))[1] else f'"{name}." + self.name'
        code = _CLASS.format(name=name, held=held, type=kind, text=text)
        for member in self.own:
            code += f"{self.variable(member)}: {held} = {held}({member!r}, {ast.unparse(self.values[member])})\n"
        if _ALL in self.uses:
            code += f"{name}{_ALL}: list[{held}] = [{', '.join(map(self.variable, self.own))}]\n"
        if _OF_VALUE in self.uses:
            code += f"def {name}{_OF_VALUE}(value: {kind}) -> {held}:\n"
            for member in self.own:
                code += f"    if value == {ast.unparse(self.values[member])}:\n        return {self.variable(member)}\n"
            code += f'    raise ValueError(repr(value) + " is not a valid {name}")\n'
        if _OF_NAME in self.uses:
            code += f"def {name}{_OF_NAME}(name: str) -> {held}:\n"
            for member in self.members:
                code += f"    if name == {member!r}:\n        return {self.variable(member)}\n"
            code += "    raise KeyError(name)\n"
        made = ast.parse(code).body
        for stmt in made:
            for sub in ast.walk(stmt):
                if hasattr(sub, "lineno"):
                    ast.copy_location(sub, self.node)
        cls = made[0]
        assert isinstance(cls, ast.ClassDef)
        named = {m.name for m in self.methods if isinstance(m, ast.FunctionDef)}
        cls.body = [s for s in cls.body if not (isinstance(s, ast.FunctionDef) and s.name in named)] + self.methods
        return made


class _Uses(ast.NodeTransformer):
    """Rewrites what the module does with its Enum classes."""

    def __init__(self, enums: dict[str, _Enum], builtins: set[str]) -> None:
        self._enums = enums
        self._builtins = builtins
        self._class = ""  # the Enum whose class method is being rewritten

    def _named(self, node: ast.AST) -> _Enum | None:
        if not isinstance(node, ast.Name) or not isinstance(node.ctx, ast.Load):
            return None
        return self._enums.get(self._class if node.id == "cls" and self._class else node.id)

    def rewrite(self, node: ast.stmt, inside: str = "") -> ast.stmt:
        """Rewrite one statement of the module, or one method of the Enum `inside`."""
        shown = [ast.unparse(d) for d in getattr(node, "decorator_list", [])]
        self._class = inside if "classmethod" in shown else ""
        return self.visit(node)  # type: ignore[no-any-return]

    def _load(self, name: str, at: ast.expr) -> ast.expr:
        return ast.copy_location(ast.Name(name, ast.Load()), at)

    def _members(self, node: ast.expr) -> ast.expr:
        """Return the list of the members where an Enum is iterated over."""
        if (enum := self._named(node)) is None:
            return node
        enum.uses.add(_ALL)
        return self._load(enum.node.name + _ALL, node)

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if (enum := self._named(node)) is None:
            if node.id in self._enums:
                raise refusal(node, f"'{node.id}' names an Enum and something else; use another name")
            return node
        return self._load(ENUM_PREFIX + enum.node.name, node)

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        if (enum := self._named(node.value)) is None:
            if node.attr in ("name", "value") and isinstance(node.ctx, ast.Load):
                enum = self._named(getattr(node.value, "value", None) or node)
                member = getattr(node.value, "attr", "")
                if enum is not None and isinstance(node.value, ast.Attribute) and member in enum.members:
                    first = enum.members[member]
                    known = ast.Constant(first) if node.attr == "name" else copy.deepcopy(enum.values[first])
                    return ast.copy_location(known, node)
            self.generic_visit(node)
            return node
        if node.attr in enum.members:
            if not isinstance(node.ctx, ast.Load):
                raise refusal(
                    node, f"{ast.unparse(node)}: Python raises AttributeError, as an Enum's members are fixed"
                )
            return self._load(enum.variable(node.attr), node)
        if node.attr == "__members__":
            raise refusal(node, f"{ast.unparse(node)} is not supported: iterate over {enum.node.name}")
        self.generic_visit(node)
        return node

    def visit_Subscript(self, node: ast.Subscript) -> ast.expr:
        if (enum := self._named(node.value)) is not None:
            key = node.slice
            if isinstance(key, ast.Constant) and key.value in enum.members:
                return self._load(enum.variable(str(key.value)), node)
            enum.uses.add(_OF_NAME)
            call = ast.Call(self._load(enum.node.name + _OF_NAME, node), [self.visit(key)], [])
            return ast.copy_location(call, node)
        self.generic_visit(node)
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        if (enum := self._named(node.func)) is not None:
            if len(node.args) != 1 or node.keywords:
                raise refusal(node, f"{ast.unparse(node)}: give one value, to find the member that has it")
            enum.uses.add(_OF_VALUE)
            node.func = self._load(enum.node.name + _OF_VALUE, node.func)
        elif isinstance(node.func, ast.Name) and node.func.id in self._builtins:
            node.args = [self._members(a) for a in node.args]
        elif isinstance(node.func, ast.Attribute) and node.func.attr == "join":
            node.args = [self._members(a) for a in node.args]
        self.generic_visit(node)
        return node

    def visit_For(self, node: ast.For) -> ast.stmt:
        node.iter = self._members(node.iter)
        self.generic_visit(node)
        return node

    def visit_comprehension(self, node: ast.comprehension) -> ast.comprehension:
        node.iter = self._members(node.iter)
        self.generic_visit(node)
        return node

    def _member_value(self, node: ast.expr) -> ast.expr:
        """Return the constant that a member of an IntEnum, StrEnum and so on stands for; any other operand as it is."""
        if isinstance(node, ast.Attribute) and (enum := self._named(node.value)) is not None:
            if enum.kind in _VALUED and node.attr in enum.members:
                return ast.copy_location(copy.deepcopy(enum.values[enum.members[node.attr]]), node)
        return node

    def visit_BinOp(self, node: ast.BinOp) -> ast.expr:
        node.left = self._member_value(node.left)
        if not isinstance(node.op, ast.Mod):  # "%s" % member shows its str().
            node.right = self._member_value(node.right)
        self.generic_visit(node)
        return node

    def visit_Compare(self, node: ast.Compare) -> ast.expr:
        if isinstance(node.ops[0], (ast.In, ast.NotIn)):
            node.comparators = [self._members(c) for c in node.comparators]
        self.generic_visit(node)
        return node


def rewrite_enums(tree: ast.Module) -> dict[str, tuple[bool, bool]]:
    """Rewrite the Enum classes of a module in place.

    Returns the classes whose members are ints or strings, each with whether a member's value takes its format
    specifications, and whether str() of a member is that of its value.
    """
    names: dict[str, str] = {}
    for stmt in tree.body:
        if isinstance(stmt, ast.Import):
            names |= {f"{a.asname or a.name}.{k}": k for a in stmt.names if a.name == "enum" for k in {*_KINDS, "auto"}}
            names |= {f"{a.asname or a.name}.unique": "unique" for a in stmt.names if a.name == "enum"}
        elif isinstance(stmt, ast.ImportFrom) and stmt.module == "enum":
            names |= {a.asname or a.name: a.name for a in stmt.names}
    kinds = {n: k for n, k in names.items() if k in _KINDS}
    found: dict[str, _Enum] = {}
    for stmt in tree.body:
        if isinstance(stmt, ast.ClassDef) and (
            base := next((b for b in map(ast.unparse, stmt.bases) if b in found), "")
        ):
            raise refusal(stmt, f"{stmt.name}: Python does not allow a class to extend the Enum {base}")
        if isinstance(stmt, ast.ClassDef) and (kind := _enum_kind(stmt, kinds)):
            made = _Enum(stmt, kind, {n for n, k in names.items() if k == "auto"})
            for decorator in stmt.decorator_list:
                if names.get(ast.unparse(decorator)) != "unique":
                    raise refusal(stmt, f"@{ast.unparse(decorator)} on the Enum {stmt.name} is not supported")
                if len(made.own) < len(made.members):
                    raise refusal(stmt, f"{stmt.name} is @unique but two of its members have one value")
            found[stmt.name] = made
    if not found:
        return {}
    defined = {s.name for s in tree.body if isinstance(s, (ast.FunctionDef, ast.ClassDef))}
    iterates = {"list", "tuple", "set", "len", "enumerate", "zip", "sorted", "min", "max", "reversed", "iter", "sum"}
    uses = _Uses(found, iterates - defined)
    for enum in found.values():
        enum.methods = [uses.rewrite(m, enum.node.name) for m in enum.methods]
    body = [s if isinstance(s, ast.ClassDef) and s.name in found else uses.rewrite(s) for s in tree.body]
    tree.body = [
        s
        for stmt in body
        for s in (found[stmt.name].statements() if isinstance(stmt, ast.ClassDef) and stmt.name in found else [stmt])
    ]
    ast.fix_missing_locations(tree)
    valued = {}
    for name, enum in found.items():
        if enum.kind in _VALUED:
            by_value = _VALUED[enum.kind][1]
            own_text = any(isinstance(m, ast.FunctionDef) and m.name == "__str__" for m in enum.methods)
            valued[ENUM_PREFIX + name] = (by_value, by_value and not own_text)
    return valued
