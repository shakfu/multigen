"""Operators, builtins and comparisons of class instances, rewritten as calls of the methods that Python runs for them.

`a + b` becomes `a.__add__(b)`, or `b.__radd__(a)` where only the right operand has a method for it, and `len(x)`
becomes `x.__len__()`. The types decide, so OptionalValues rewrites each statement as it is converted. Evaluation
order, references and None then follow the rules for any other call.

- `prepare` runs first, on the whole module: it refuses the special methods that C would ignore, and adds the
  methods of `@total_ordering`.
- `implicit_methods` names the methods that a node may call, for analyses that run before the types are known.
"""

from __future__ import annotations

import ast
import copy
from typing import TYPE_CHECKING

from ..converter_utils import escape_string_for_c_family
from ..errors import UnsupportedFeatureError
from .collection_types import DATA, SHARED
from .inheritance import Hierarchy, refusal
from .module_state import ENUM_PREFIX
from .tuple_values import Substitute, called

if TYPE_CHECKING:
    from .converter import MultiGenPythonToCConverter

_BINARY: dict[type[ast.operator], tuple[str, str]] = {
    ast.Add: ("add", "+"),
    ast.Sub: ("sub", "-"),
    ast.Mult: ("mul", "*"),
    ast.MatMult: ("matmul", "@"),
    ast.Div: ("truediv", "/"),
    ast.FloorDiv: ("floordiv", "//"),
    ast.Mod: ("mod", "%"),
    ast.Pow: ("pow", "** or pow()"),
    ast.LShift: ("lshift", "<<"),
    ast.RShift: ("rshift", ">>"),
    ast.BitAnd: ("and", "&"),
    ast.BitOr: ("or", "|"),
    ast.BitXor: ("xor", "^"),
}
_UNARY: dict[type[ast.unaryop], tuple[str, str]] = {
    ast.USub: ("__neg__", "-"),
    ast.UAdd: ("__pos__", "+"),
    ast.Invert: ("__invert__", "~"),
}
# Operator -> its method, the method of the right operand that answers for it, and its symbol.
ORDERINGS: dict[type[ast.cmpop], tuple[str, str, str]] = {
    ast.Lt: ("__lt__", "__gt__", "<"),
    ast.LtE: ("__le__", "__ge__", "<="),
    ast.Gt: ("__gt__", "__lt__", ">"),
    ast.GtE: ("__ge__", "__le__", ">="),
}
_BUILTINS = {"len": "__len__", "abs": "__abs__", "int": "__int__", "float": "__float__"}
_OPERATORS = {f"__{prefix}{name}__" for name, _ in _BINARY.values() for prefix in ("", "r", "i")}
_ORDER_METHODS = [method for method, _, _ in ORDERINGS.values()]
_CALLED = {
    *_OPERATORS,
    *(method for method, _ in _UNARY.values()),
    *_ORDER_METHODS,
    *_BUILTINS.values(),
    *("__getitem__", "__setitem__", "__delitem__", "__contains__", "__call__", "__iter__", "__bool__"),
}
# These are defined but only used where a refusal says so: `with`, hash(), and reversed().
_REFUSED_AT_USE = {"__enter__", "__exit__", "__hash__", "__reversed__", "__index__"}
_SUPPORTED = _CALLED | _REFUSED_AT_USE | {"__init__", "__post_init__", "__str__", "__repr__", "__eq__", "__ne__"}
# What `iter(...)` in a one-line __iter__ may call: nothing that changes an object.
_ITER_CALLS = {"range", "len", "sorted", "reversed", "keys", "values", "items", "mgen_rest"}

# functools.total_ordering: the method a class defines -> the others, in terms of it.
_TOTAL = {
    "__lt__": {
        "__gt__": "not self.__lt__({o}) and self != {o}",
        "__le__": "self.__lt__({o}) or self == {o}",
        "__ge__": "not self.__lt__({o})",
    },
    "__le__": {
        "__ge__": "not self.__le__({o}) or self == {o}",
        "__lt__": "self.__le__({o}) and self != {o}",
        "__gt__": "not self.__le__({o})",
    },
    "__gt__": {
        "__lt__": "not (self.__gt__({o}) or self == {o})",
        "__ge__": "self.__gt__({o}) or self == {o}",
        "__le__": "not self.__gt__({o})",
    },
    "__ge__": {
        "__le__": "not self.__ge__({o}) or self == {o}",
        "__gt__": "self.__ge__({o}) and self != {o}",
        "__lt__": "not self.__ge__({o})",
    },
}


def _is_special(name: str) -> bool:
    return name.startswith("__") and name.endswith("__")


def _methods(node: ast.ClassDef) -> dict[str, ast.FunctionDef]:
    return {m.name: m for m in node.body if isinstance(m, ast.FunctionDef)}


def dataclass_option(node: ast.ClassDef, option: str) -> bool:
    """Return the value of an option of `@dataclass(...)`, its default if not given; False for another class."""
    for decorator in node.decorator_list:
        call = decorator if isinstance(decorator, ast.Call) else None
        if ast.unparse(call.func if call else decorator).split(".")[-1] != "dataclass":
            continue
        given = {(k.arg or "").removeprefix("__mgen_kw_"): k.value for k in call.keywords} if call else {}
        value = given.get(option)
        if value is not None and not isinstance(value, ast.Constant):
            raise refusal(node, f"@dataclass({option}={ast.unparse(value)}): write True or False")
        return bool(value.value) if isinstance(value, ast.Constant) else option in ("repr", "eq", "init")
    return False


def field_option(value: ast.expr | None, option: str) -> bool:
    """Return whether `init`, `repr` or `compare` holds for the dataclass field with this default."""
    if not isinstance(value, ast.Call) or ast.unparse(value.func).split(".")[-1] != "field":
        return True
    for keyword in value.keywords:
        if (keyword.arg or "").removeprefix("__mgen_kw_") == option:
            if not isinstance(keyword.value, ast.Constant):
                raise refusal(value, f"{ast.unparse(value)}: write {option}=True or {option}=False")
            return bool(keyword.value.value)
    return True


def prepare(tree: ast.Module) -> None:
    """Refuse the special methods that C would ignore, and write out what Python adds to a class."""
    functools = {
        (alias.asname or alias.name): alias.name
        for stmt in tree.body
        if isinstance(stmt, ast.ImportFrom) and stmt.module == "functools"
        for alias in stmt.names
    }
    total = {"functools.total_ordering", *(name for name, of in functools.items() if of == "total_ordering")}
    for stmt in tree.body:
        if isinstance(stmt, ast.ClassDef):
            for method in _methods(stmt).values():
                if _is_special(method.name) and method.name not in _SUPPORTED:
                    raise refusal(method, f"'{stmt.name}' defines {method.name}(), which is not supported")
            if any(ast.unparse(d) in total for d in stmt.decorator_list):
                stmt.decorator_list = [d for d in stmt.decorator_list if ast.unparse(d) not in total]
                _add_orderings(stmt)
        elif isinstance(stmt, ast.ImportFrom) and stmt.module == "functools":
            stmt.names = [a for a in stmt.names if a.name != "total_ordering"]
    tree.body = [s for s in tree.body if not (isinstance(s, ast.ImportFrom) and not s.names)]
    _FrozenStores().visit(tree)


def _add_orderings(node: ast.ClassDef) -> None:
    """Add the comparisons that `@total_ordering` derives from the one that a class defines."""
    defined = _methods(node)
    root = next((m for m in _TOTAL if m in defined), None)
    if root is None:
        raise refusal(node, f"@total_ordering: '{node.name}' defines none of __lt__, __le__, __gt__ and __ge__")
    given = defined[root].args.args[-1]
    kind = given.annotation
    if kind is None or ast.unparse(kind) == "object":
        kind = ast.Constant(node.name)
    for name, text in _TOTAL[root].items():
        if name not in defined:
            source = (
                f"def {name}(self, {given.arg}: {ast.unparse(kind)}) -> bool:\n    return {text.format(o=given.arg)}"
            )
            made = ast.parse(source).body[0]
            for sub in ast.walk(made):
                if hasattr(sub, "lineno"):
                    ast.copy_location(sub, node)
            node.body.append(made)


class _FrozenStores(ast.NodeTransformer):
    """Rewrite `object.__setattr__(self, "x", v)`, by which a frozen class sets its own field, as that store."""

    def visit_Expr(self, node: ast.Expr) -> ast.stmt:
        call = node.value
        if not isinstance(call, ast.Call) or ast.unparse(call.func) != "object.__setattr__" or len(call.args) != 3:
            return node
        held, name, value = call.args
        if not isinstance(name, ast.Constant) or not isinstance(name.value, str):
            return node
        target = ast.Attribute(held, name.value, ast.Store())
        setattr(target, "thaws", True)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(ast.Assign([target], value), node))


def operands(node: ast.AST) -> list[ast.expr]:
    """Return the operands whose types decide whether a node calls one of its implicit_methods."""
    if isinstance(node, ast.BinOp):
        return [node.left, node.right]
    if isinstance(node, ast.AugAssign):
        return [node.target, node.value]
    if isinstance(node, ast.UnaryOp):
        return [node.operand]
    if isinstance(node, ast.Compare):
        return [node.left, *node.comparators]
    if isinstance(node, ast.Subscript):
        return [node.value]
    return node.args if isinstance(node, ast.Call) else []


def implicit_methods(node: ast.AST) -> tuple[str, ...]:
    """Return the special methods that an expression or statement may call, whatever its types are."""
    if isinstance(node, ast.BinOp):
        name = _BINARY[type(node.op)][0]
        return f"__{name}__", f"__r{name}__"
    if isinstance(node, ast.AugAssign):
        name = _BINARY[type(node.op)][0]
        stores = ("__getitem__", "__setitem__") if isinstance(node.target, ast.Subscript) else ()
        return (f"__i{name}__", f"__{name}__", f"__r{name}__", *stores)
    if isinstance(node, ast.UnaryOp) and type(node.op) in _UNARY:
        return (_UNARY[type(node.op)][0],)
    if isinstance(node, ast.Compare):
        found: list[str] = []
        for op in node.ops:
            found += ORDERINGS[type(op)][:2] if type(op) in ORDERINGS else ["__contains__", "__eq__", "__iter__"]
        return tuple(found)
    if isinstance(node, ast.Subscript):
        return ("__getitem__",) if isinstance(node.ctx, ast.Load) else ("__setitem__",)
    if isinstance(node, ast.Call):
        name = called(node)
        return (
            (_BUILTINS[name],) if name in _BUILTINS else ("__delitem__",) if getattr(node, "is_delete", False) else ()
        )
    return ()


def _hashed_fields(method: ast.FunctionDef) -> list[str] | None:
    """Return the fields of `return hash((self.x, self.y))`, `return hash(self.x)` or `return self.x`, else None."""
    body = [s for s in method.body if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))]
    value = body[0].value if len(body) == 1 and isinstance(body[0], ast.Return) else None
    if isinstance(value, ast.Constant) and isinstance(value.value, int):
        return []
    if isinstance(value, ast.Call) and called(value) == "hash" and len(value.args) == 1:
        value = value.args[0]
    fields = value.elts if isinstance(value, ast.Tuple) else [value] if value else []
    own = method.args.args[0].arg if method.args.args else ""
    names = [f.attr for f in fields if isinstance(f, ast.Attribute) and ast.unparse(f.value) == own]
    return names if value and len(names) == len(fields) else None


class ClassOperators:
    """Finds the method that an operator, a builtin or a store calls, from the types of its operands."""

    def __init__(self, converter: MultiGenPythonToCConverter, hierarchy: Hierarchy) -> None:
        self._converter = converter
        self._hierarchy = hierarchy
        self._defined = {m for c in hierarchy.classes for m in hierarchy.methods(c)} & _CALLED
        self._ordered = {c for c, node in hierarchy.classes.items() if dataclass_option(node, "order")}
        self._iterated: dict[str, ast.expr] = {}
        self._made: list[tuple[ast.AST, ast.AST]] = []  # Each call made, and what it stands for.
        for name in hierarchy.classes:
            if (method := hierarchy.methods(name).pop("__iter__", None)) is not None:
                self._iterated[name] = self._source_of(name, method)
                hierarchy.classes[name].body.remove(method)
                if not hierarchy.classes[name].body:
                    hierarchy.classes[name].body.append(ast.copy_location(ast.Pass(), method))
        self._hashed: dict[str, list[str] | None] = {}  # Class -> the fields its __hash__ reads, None if unsupported.
        for name, node in hierarchy.classes.items():
            if (method := hierarchy.methods(name).pop("__hash__", None)) is not None:
                self._hashed[name] = _hashed_fields(method)
                node.body.remove(method)
                if not node.body:
                    node.body.append(ast.copy_location(ast.Pass(), method))
        self._frozen = {c for c, node in hierarchy.classes.items() if dataclass_option(node, "frozen")}
        self._operates = bool(self._defined - {"__iter__"} or self._ordered)
        self.stores: list[tuple[str, str, ast.stmt]] = []  # The class and name of each field set after construction.
        hashed = any(dataclass_option(node, "unsafe_hash") for node in hierarchy.classes.values())
        self.active = bool(self._operates or self._iterated or self._frozen or self._hashed or hashed)

    def key_fields(self, name: str) -> list[str] | None:
        """Return the fields that the hash of an instance reads, or None if it is that of its address.

        Raises UnsupportedFeatureError for an instance that Python cannot hash, or whose __hash__ is not supported.
        """
        related = [*self._hierarchy.line(name), *self._hierarchy.subclasses(name)]
        compared = [
            c
            for c in related
            if "__eq__" in self._hierarchy.methods(c) or dataclass_option(self._hierarchy.classes[c], "eq")
        ]
        deciding = [c for c in related if c in compared or c in self._hashed]
        if not deciding:
            return None
        if len(deciding) > 1 or deciding[0] not in self._hierarchy.line(name):
            raise UnsupportedFeatureError("only one class of a hierarchy may define __eq__() or __hash__(), the base")
        of = deciding[0]
        node = self._hierarchy.classes[of]
        if len(related) > 1 and dataclass_option(node, "eq"):
            raise UnsupportedFeatureError("a dataclass with subclasses or a base is not supported as a key")
        if of in self._hashed:
            if (fields := self._hashed[of]) is None:
                raise UnsupportedFeatureError(
                    "its __hash__() must be `return hash(self.x)` or `return hash((self.x, self.y))`"
                )
            return fields
        if dataclass_option(node, "eq") and (dataclass_option(node, "frozen") or dataclass_option(node, "unsafe_hash")):
            return self.compared_fields(of)
        if dataclass_option(node, "eq"):
            raise UnsupportedFeatureError("Python cannot hash it: a dataclass needs frozen=True")
        raise UnsupportedFeatureError("Python cannot hash it: it defines __eq__() and no __hash__()")

    def compared_fields(self, name: str) -> list[str]:
        """Name the fields that the generated __eq__ of a dataclass compares."""
        return [
            s.target.id
            for s in self._hierarchy.classes[name].body
            if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name) and field_option(s.value, "compare")
        ]

    @staticmethod
    def _source_of(name: str, method: ast.FunctionDef) -> ast.expr:
        """Return the `xs` of an `__iter__` that is `return iter(xs)`."""
        body = [s for s in method.body if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))]
        value = body[0].value if len(body) == 1 and isinstance(body[0], ast.Return) else None
        own = method.args.args[0].arg if method.args.args else ""
        if isinstance(value, ast.Call) and called(value) == "iter" and len(value.args) == 1:
            source = value.args[0]
            calls = [n.func for n in ast.walk(source) if isinstance(n, ast.Call)]
            if all((f.attr if isinstance(f, ast.Attribute) else ast.unparse(f)) in _ITER_CALLS for f in calls):
                made: ast.expr = Substitute({own: ast.Name("self", ast.Load())}).visit(source)
                return made
        raise refusal(method, f"__iter__ of '{name}' is only supported as `return iter(xs)`, for a list, dict or str")

    def _class(self, expr: ast.expr) -> str:
        """Return the class that an expression is an instance of, else ''."""
        try:
            held = self._converter._known_type(expr) or ""
        except UnsupportedFeatureError:
            return ""
        name = held[:-1]
        known = held.endswith("*") and name in self._hierarchy.classes and not name.startswith(ENUM_PREFIX)
        return name if known else ""

    def _has(self, name: str, method: str) -> bool:
        """Report whether instances held as `name` have a method; refuse one that only a subclass has."""
        if not name or method not in self._defined:
            return False
        if self._hierarchy.owner(name, method) is not None:
            return True
        for c in self._hierarchy.subclasses(name):
            if method in self._hierarchy.methods(c):
                raise UnsupportedFeatureError(f"'{c}' defines {method}(), but its base '{name}' does not")
        return False

    def _family(self, name: str) -> list[str]:
        root = self._hierarchy.line(name)[-1]
        return [root, *self._hierarchy.subclasses(root)]

    def _shown_class(self, expr: ast.expr) -> tuple[str, bool]:
        """Return the name Python gives the type of an operand in a message, and whether it is certain."""
        if isinstance(expr, ast.Constant) and expr.value is None:
            return "NoneType", True
        if name := self._class(expr):
            sure = not self._hierarchy.subclasses(name) and not self._converter._may_be_none(expr)
            return name.removeprefix("__mgen_kw_"), sure
        kinds = {"int": "int", "double": "float", "bool": "bool", "char*": "str"}
        try:
            kind = kinds.get(self._converter._known_type(expr) or "", "")
        except UnsupportedFeatureError:
            kind = ""
        return kind, bool(kind)

    def _call(
        self,
        expr: ast.AST,
        held: ast.expr,
        method: str,
        args: list[ast.expr],
        reads: tuple[int, ...],
        text: str,
        sure: bool = True,
    ) -> ast.Call:
        """Return `held.method(*args)`: `reads` gives Python's order of the operands, -1 for `held`; `text` the TypeError for None."""
        func = ast.Attribute(held, method, ast.Load())
        setattr(func, "reads", reads)  # noqa: B010
        raised = "mgen_raise" if sure else "mgen_throw"
        setattr(func, "failure", f'{raised}(MGEN_ERROR_TYPE, "{escape_string_for_c_family(text)}")')  # noqa: B010
        made = ast.copy_location(ast.Call(func, args, []), expr)
        ast.copy_location(func, expr)
        self._made.append((made, expr))
        return ast.fix_missing_locations(made)

    def readable(self, message: str) -> str:
        """Return a diagnostic with the operators of the program for the calls made of them."""
        for made, stands_for in reversed(self._made):
            message = message.replace(ast.unparse(made), ast.unparse(stands_for))
        return message

    def missing(self, expr: ast.expr) -> str:
        """Name the operator method that an instance within an expression lacks, or return ''."""
        for node in ast.walk(expr):
            if isinstance(node, ast.BinOp) and (name := self._class(node.left)):
                return f"{ast.unparse(node)}: '{name}' defines no __{_BINARY[type(node.op)][0]}__()"
        return ""

    # Expressions

    def call(self, expr: ast.expr) -> ast.expr | None:
        """Return the call that an expression makes on a class instance, or None for any other expression."""
        if not self._operates:
            return None
        if isinstance(expr, ast.BinOp):
            return self._binary(expr)
        if isinstance(expr, ast.UnaryOp) and type(expr.op) in _UNARY:
            method, symbol = _UNARY[type(expr.op)]
            if self._has(self._class(expr.operand), method):
                return self._call(
                    expr, expr.operand, method, [], (-1,), f"bad operand type for unary {symbol}: 'NoneType'"
                )
        elif isinstance(expr, ast.Compare) and len(expr.ops) == 1:
            return self._compared(expr, expr.left, expr.ops[0], expr.comparators[0])
        elif isinstance(expr, ast.Subscript) and isinstance(expr.ctx, ast.Load):
            if self._has(self._class(expr.value), "__getitem__"):
                self._check_index(expr)
                return self._call(
                    expr, expr.value, "__getitem__", [expr.slice], (-1, 0), "'NoneType' object is not subscriptable"
                )
        elif isinstance(expr, ast.Call):
            return self._called(expr)
        return None

    @staticmethod
    def _check_index(expr: ast.Subscript) -> None:
        if isinstance(expr.slice, ast.Slice):
            raise UnsupportedFeatureError(f"{ast.unparse(expr)}: a slice of a class instance is not supported")

    def _binary(self, expr: ast.BinOp) -> ast.expr | None:
        name, symbol = _BINARY[type(expr.op)]
        method, reflected = f"__{name}__", f"__r{name}__"
        if not {method, reflected} & self._defined:
            return None
        left, right = self._class(expr.left), self._class(expr.right)
        own, answers = self._has(left, method), self._has(right, reflected)
        if own and answers and right in self._family(left):
            # Python asks a right operand of a subclass first if it has its own reflected method.
            if len({self._hierarchy.owner(c, reflected) for c in self._family(left)}) > 1:
                raise UnsupportedFeatureError(
                    f"{ast.unparse(expr)}: a subclass has its own {reflected}(), which Python calls first"
                )
        shown = [self._shown_class(side) for side in (expr.left, expr.right)]
        if own:
            text = f"unsupported operand type(s) for {symbol}: 'NoneType' and '{shown[1][0]}'"
            sure = shown[1][1] and not answers
            return self._call(expr, expr.left, method, [expr.right], (-1, 0), text, sure)
        if answers:
            text = f"unsupported operand type(s) for {symbol}: '{shown[0][0]}' and 'NoneType'"
            return self._call(expr, expr.right, reflected, [expr.left], (0, -1), text, shown[0][1])
        return None

    def _compared(self, expr: ast.expr, left: ast.expr, op: ast.cmpop, right: ast.expr) -> ast.expr | None:
        if isinstance(op, (ast.In, ast.NotIn)):
            if not self._has(holder := self._class(right), "__contains__"):
                return None
            self._returns_bool(holder, "__contains__")
            text = "argument of type 'NoneType' is not iterable"
            found = self._call(expr, right, "__contains__", [left], (0, -1), text, sure=False)
            return ast.copy_location(ast.UnaryOp(ast.Not(), found), expr) if isinstance(op, ast.NotIn) else found
        if type(op) not in ORDERINGS:
            return None
        method, reflected, symbol = ORDERINGS[type(op)]
        first, second = self._class(left), self._class(right)
        if first and first == second and self.is_ordered(first) and self._hierarchy.owner(first, method) is None:
            function = self._converter._field_comparison(first, method.strip("_"))
            made = ast.Call(ast.Name(function, ast.Load()), [left, right], [])
            return ast.fix_missing_locations(ast.copy_location(made, expr))
        own, answers = self._has(first, method), self._has(second, reflected)
        if own and answers and second in self._family(first) and len(self._family(first)) > 1:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)}: for an operand of a subclass Python calls {reflected}() first"
            )
        shown = [self._shown_class(side) for side in (left, right)]
        for holds, holder, name in ((own, first, method), (answers, second, reflected)):
            if holds:
                self._returns_bool(holder, name)
                break
        text = f"'{symbol}' not supported between instances of"
        if own:
            sure = shown[1][1] and not answers
            return self._call(expr, left, method, [right], (-1, 0), f"{text} 'NoneType' and '{shown[1][0]}'", sure)
        if answers:
            return self._call(
                expr, right, reflected, [left], (0, -1), f"{text} '{shown[0][0]}' and 'NoneType'", shown[0][1]
            )
        return None

    def _returns_bool(self, name: str, method: str) -> None:
        owner = self._hierarchy.owner(name, method) or name
        returned = self._hierarchy.methods(owner)[method].returns
        if returned is None or ast.unparse(returned) != "bool":
            raise UnsupportedFeatureError(f"{method}() of '{owner}' must be declared to return bool")

    def _called(self, expr: ast.Call) -> ast.expr | None:
        func, name = expr.func, called(expr)
        known = self._converter.function_return_types
        if name and (name in known or name in self._hierarchy.classes):
            return None
        if name in _BUILTINS and len(expr.args) == 1 and not expr.keywords:
            method = _BUILTINS[name]
            if not self._has(held := self._class(expr.args[0]), method):
                return None
            texts = {
                "len": "object of type 'NoneType' has no len()",
                "abs": "bad operand type for abs(): 'NoneType'",
            }
            if name in ("len", "int", "float"):
                returned = self._hierarchy.methods(self._hierarchy.owner(held, method) or "")[method].returns
                wanted = "float" if name == "float" else "int"
                if returned is None or ast.unparse(returned) != wanted:
                    raise UnsupportedFeatureError(f"{method}() of '{held}' must be declared to return {wanted}")
            return self._call(
                expr, expr.args[0], method, [], (-1,), texts.get(name, f"{name}() of None"), name in texts
            )
        if isinstance(func, ast.Attribute):
            holder = self._class(func.value)
            if holder and (store := getattr(expr, "splice", None)):
                raise UnsupportedFeatureError(
                    f"{ast.unparse(store)}: assigning to a slice of '{holder}' is not supported"
                )
            if getattr(expr, "is_delete", False) and holder:
                if not self._has(holder, "__delitem__"):
                    raise UnsupportedFeatureError(
                        f"del {ast.unparse(func.value)}[...]: '{holder}' does not define __delitem__()"
                    )
                if func.attr == "clear":
                    raise UnsupportedFeatureError(f"del of a slice of {ast.unparse(func.value)}, a '{holder}'")
                text = "'NoneType' object doesn't support item deletion"
                return self._call(expr, func.value, "__delitem__", expr.args, (-1, 0), text)
            if not holder or self._hierarchy.owner(holder, func.attr) is not None:
                return None
            collections = self._converter._collections
            if collections is not None and collections.has_data(holder) and func.attr in SHARED:
                func.value = ast.copy_location(ast.Attribute(func.value, DATA, ast.Load()), func.value)
                return expr
        if "__call__" not in self._defined or name in ("print", "str", "repr"):
            return None
        if not self._has(self._class(func), "__call__"):
            return None
        reads = (-1, *range(len(expr.args)))
        made = self._call(expr, func, "__call__", expr.args, reads, "'NoneType' object is not callable")
        made.keywords = expr.keywords
        return made

    def items(self, expr: ast.expr) -> ast.expr | None:
        """Return what a loop over a class instance runs over, or None for another value."""
        converter = self._converter
        held = converter._known_type(expr) or ""
        if not (name := self._class(expr)) or converter._is_generated_class(held) or converter.is_row(held):
            return None
        family = [c for c in self._hierarchy.line(name) if c in self._iterated]
        if any(c in self._iterated for c in self._hierarchy.subclasses(name)):
            raise UnsupportedFeatureError(
                f"a loop over {ast.unparse(expr)}: a subclass of '{name}' has its own __iter__"
            )
        if not family:
            raise UnsupportedFeatureError(
                f"{ast.unparse(expr)} is a '{name}', which has no `def __iter__` that is `return iter(xs)`"
            )
        root = expr
        while isinstance(root, ast.Attribute):
            root = root.value
        if not isinstance(root, ast.Name) or self._converter._may_be_none(expr):
            raise UnsupportedFeatureError(f"a loop over {ast.unparse(expr)}: bind the instance to a variable first")
        source: ast.expr = Substitute({"self": expr}).visit(copy.deepcopy(self._iterated[family[0]]))
        for node in ast.walk(source):
            ast.copy_location(node, expr) if hasattr(node, "lineno") else None
        return source

    # Statements

    def statement(self, stmt: ast.stmt) -> ast.stmt | None:
        """Return the statement that calls the method of a store such as `x[k] = v` or `x += v`, or None."""
        if isinstance(stmt, (ast.Assign, ast.AugAssign, ast.AnnAssign)):
            self._check_fields(stmt)
        if not self._operates:
            return None
        if isinstance(stmt, ast.Assign) and len(stmt.targets) == 1 and isinstance(stmt.targets[0], ast.Subscript):
            return self._store(stmt, stmt.targets[0], stmt.value)
        return self._augmented(stmt) if isinstance(stmt, ast.AugAssign) else None

    def _check_fields(self, stmt: ast.Assign | ast.AugAssign | ast.AnnAssign) -> None:
        """Refuse a store in a frozen dataclass, and note any other that does not construct the instance."""
        running = self._converter.current_function_ast
        building = running is not None and running.name in ("__init__", "__post_init__")
        for target in stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]:
            if isinstance(target, ast.Attribute) and not getattr(target, "thaws", False):
                name = self._class(target.value)
                if name and self._frozen & set(self._hierarchy.line(name)):
                    named = name in self._converter.named_tuples
                    why = "a NamedTuple" if named else "frozen"
                    error = "AttributeError" if named else "FrozenInstanceError"
                    raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: '{name}' is {why}, so Python raises {error}")
                if name and not (building and ast.unparse(target.value) == "self"):
                    self.stores.append((name, target.attr, stmt))

    def _store(self, stmt: ast.stmt, target: ast.Subscript, value: ast.expr) -> ast.stmt | None:
        if not self._has(self._class(target.value), "__setitem__"):
            return None
        self._check_index(target)
        text = "'NoneType' object does not support item assignment"
        call = self._call(stmt, target.value, "__setitem__", [target.slice, value], (1, -1, 0), text)
        return ast.copy_location(ast.Expr(call), stmt)

    def _augmented(self, stmt: ast.AugAssign) -> ast.stmt | None:
        name, _ = _BINARY[type(stmt.op)]
        methods = {f"__{prefix}{name}__" for prefix in ("", "r", "i")}
        target = stmt.target
        read = copy.copy(target)
        read.ctx = ast.Load()
        result: ast.expr = ast.copy_location(ast.BinOp(read, stmt.op, stmt.value), stmt)
        through = isinstance(target, ast.Subscript) and self._has(self._class(target.value), "__setitem__")
        if through:
            assert isinstance(target, ast.Subscript)
            if not self._has(self._class(target.value), "__getitem__"):
                raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: the class does not define __getitem__()")
        elif not methods & self._defined:
            return None
        if self._has(self._class(read), f"__i{name}__"):
            _, symbol = _BINARY[type(stmt.op)]
            text = f"unsupported operand type(s) for {symbol}="
            result = self._call(stmt, read, f"__i{name}__", [stmt.value], (-1, 0), text, sure=False)
        elif not through and self.call(result) is None:
            return None
        if isinstance(target, (ast.Attribute, ast.Subscript)):
            parts = [target.value, target.slice] if isinstance(target, ast.Subscript) else [target.value]
            simple = all(isinstance(p, (ast.Name, ast.Constant)) for p in parts)
            if any(map(self._converter._has_effects, parts)) or (
                self._converter._has_effects(stmt.value) and not simple
            ):
                # The path to the store is evaluated again after the value.
                raise UnsupportedFeatureError(f"{ast.unparse(stmt)}: bind the object and the value to variables first")
        if through:
            assert isinstance(target, ast.Subscript)
            return self._store(stmt, target, result)
        return ast.copy_location(ast.Assign([target], result), stmt)

    # Order

    def is_ordered(self, name: str) -> bool:
        """Report whether a class is a dataclass whose fields order its instances."""
        if name not in self._ordered:
            return False
        if self._hierarchy.subclasses(name):
            raise UnsupportedFeatureError(f"The order of '{name}': a dataclass with subclasses is not supported")
        return True

    def has_several(self, name: str, method: str) -> bool:
        """Report whether the instances held as `name` have several definitions of a comparison, or of its reverse."""
        methods = {method, next(back for of, back, _ in ORDERINGS.values() if of == method)}
        return any(m in self._hierarchy.methods(c) for m in methods for c in self._hierarchy.subclasses(name))

    def order(self, name: str, greater: bool = False) -> tuple[str, bool] | None:
        """Return the method that sorts instances, and whether it takes the operands swapped; None if none does."""
        methods = [("__lt__", False), ("__gt__", True)]
        if greater:
            methods = [("__gt__", False), ("__lt__", True)]
        for method, swapped in methods:
            if self._has(name, method):
                self._returns_bool(name, method)
                return method, swapped
        return None
