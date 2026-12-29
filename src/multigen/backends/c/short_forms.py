"""`default=` of min and max, `d.popitem()`, `{**a}` and `xs[i:j] = ys`, rewritten before the conversion.

`max(xs, default=v)` becomes `max(xs) if xs else v`. Values that are not plain names are bound with `:=` first, so each
runs once and in Python's order. `{**a, "k": v}` and `dict(a, k=v)` become `a | {"k": v}`. `d.popitem()` becomes the pair `(<last key>, d.pop(<last key>))`.
`xs[i:j] = ys` becomes a call of `xs.extend(ys, ...)` that is marked `splice`, so it reads `ys` as extend() does.
"""

from __future__ import annotations

import ast
import copy

from .inheritance import refusal
from .tuple_values import called
from .unbound_names import RAN

IN_TURN = "in_turn"  # Marks a `|` made from a dict display, which stores each part before it evaluates the next.
LAST_KEY = "last_key"  # Marks `list(d)[-1]`, which is read from the end of the dict, without the list.
_LAZY = {"range", "enumerate", "zip", "map", "filter", "reversed"}
_VIEWS = {"keys", "values", "items"}


def is_plain(expr: ast.expr) -> bool:
    """Report whether an expression can be evaluated twice, or not at all, without a difference."""
    if isinstance(expr, ast.UnaryOp):
        return is_plain(expr.operand)
    if isinstance(expr, ast.Tuple):
        return all(map(is_plain, expr.elts))
    if called(expr) == "float" and isinstance(expr, ast.Call):
        return all(isinstance(a, ast.Constant) and a.value in ("inf", "-inf", "nan") for a in expr.args)
    return isinstance(expr, ast.Constant) or _is_path(expr)


def _is_path(expr: ast.expr) -> bool:
    while isinstance(expr, ast.Attribute):
        expr = expr.value
    return isinstance(expr, ast.Name)


class _ShortForms(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self._defined = {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}
        self._count = 0
        imports = {a.name for n in ast.walk(tree) if isinstance(n, ast.Import) for a in n.names}
        imports |= {n.module or "" for n in ast.walk(tree) if isinstance(n, ast.ImportFrom)}
        self._collections = "collections" in imports  # A dict may be a Counter, whose `|` differs.
        self._unnamed = 0  # Greater than 0 where Python or the backend does not take `:=`.

    def _visit_unnamed(self, node: ast.AST) -> ast.AST:
        self._unnamed += 1
        self.generic_visit(node)
        self._unnamed -= 1
        return node

    visit_Lambda = visit_arguments = _visit_unnamed  # noqa: N815

    def visit_comprehension(self, node: ast.comprehension) -> ast.AST:
        self._unnamed += 1
        node.iter = self.visit(node.iter)
        self._unnamed -= 1
        node.ifs = [self.visit(test) for test in node.ifs]
        return node

    def visit_Expr(self, node: ast.Expr) -> ast.stmt:
        if self._pops_item(node.value):
            assert isinstance(node.value, ast.Call)
            node.value = self._popped(node.value)[1]
            return ast.fix_missing_locations(node)
        self.generic_visit(node)
        return node

    def visit_Assign(self, node: ast.Assign) -> ast.stmt:
        self.generic_visit(node)
        target, value = node.targets[0], node.value
        if len(node.targets) > 1 or not isinstance(target, ast.Subscript) or not isinstance(target.slice, ast.Slice):
            return node
        shown = copy.deepcopy(node)
        part = target.slice
        if isinstance(value, ast.Tuple):
            value = ast.List(value.elts, ast.Load())
        elif isinstance(value, ast.GeneratorExp):
            value = ast.ListComp(value.elt, value.generators)
        elif called(value) in _LAZY or isinstance(value, (ast.Set, ast.Dict)) or self._whole(value) is not value:
            value = ast.Call(ast.Name("list", ast.Load()), [value], [])
        given: list[ast.expr] = [value]
        for bound in (part.lower, part.upper):  # Whether it is given, and its value.
            given += [ast.Constant(bound is not None), bound or ast.Constant(0)]
        given.append(part.step or ast.Constant(1))
        func = ast.Attribute(target.value, "extend", ast.Load())
        setattr(func, "reads", (0, -1, 2, 4, 5))  # noqa: B010 - Python reads the value first.
        call = ast.Call(func, given, [])
        setattr(call, "splice", shown)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(ast.Expr(call), node))

    def visit_Dict(self, node: ast.Dict) -> ast.expr:
        self.generic_visit(node)
        return self._merged(node, node)

    def _merged(self, node: ast.Dict, shown: ast.expr) -> ast.expr:
        """Return `{**a, "k": v}` as `a | {"k": v}`."""
        if None not in node.keys:
            return node
        parts: list[ast.expr] = []
        for key, value in zip(node.keys, node.values):
            if key is None and not isinstance(value, ast.Dict):
                parts.append(ast.Call(ast.Name("dict", ast.Load()), [value], []) if self._collections else value)
                continue
            entries = value if key is None and isinstance(value, ast.Dict) else ast.Dict([key], [value])
            if parts and isinstance(parts[-1], ast.Dict):
                parts[-1].keys += entries.keys
                parts[-1].values += entries.values
            else:
                parts.append(entries)
        made = parts[0]
        if len(parts) == 1 and not isinstance(made, (ast.Dict, ast.Call)):
            made = ast.Call(ast.Name("dict", ast.Load()), [made], [])
        for part in parts[1:]:
            made = ast.BinOp(made, ast.BitOr(), part)
        setattr(made, "shown", shown)  # noqa: B010
        if isinstance(made, ast.BinOp):
            setattr(made, IN_TURN, True)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if called(node) == "dict" and "dict" not in self._defined and node.keywords and len(node.args) < 2:
            keys = [None if k.arg is None else ast.Constant(k.arg) for k in node.keywords]
            whole = ast.Dict([*(None for _ in node.args), *keys], [*node.args, *(k.value for k in node.keywords)])
            return ast.fix_missing_locations(ast.copy_location(self._merged(whole, node), node))
        if self._pops_item(node):
            pair = ast.Tuple(list(self._popped(node)), ast.Load())
            return ast.fix_missing_locations(ast.copy_location(pair, node))
        if (
            called(node) in ("sorted", "min", "max")
            and not self._defined & {"items", called(node)}
            and self._pairs(node)
        ):
            # Its keys differ, so Python never compares two values, which may have no order.
            first = ast.Subscript(ast.Name("item", ast.Load()), ast.Constant(0), ast.Load())
            names = ast.arguments([], [ast.arg("item")], None, [], [], None, [])
            node.keywords.insert(0, ast.keyword("key", ast.Lambda(names, first)))
            ast.fix_missing_locations(node)
        given = [k for k in node.keywords if k.arg == "default"]
        if called(node) not in ("min", "max") or called(node) in self._defined or not given or len(node.args) != 1:
            return node
        if isinstance(node.args[0], ast.Starred):
            raise refusal(node, f"{ast.unparse(node)}: Python takes default= only with one iterable, without `*`")
        if self._unnamed and not (is_plain(given[0].value) and _is_path(self._whole(node.args[0]))):
            text = f"{ast.unparse(node)}: bind the values to variables first, or compute this in a function"
            raise refusal(node, text)
        shown = copy.deepcopy(node)
        made = self._with_default(node, node.args[0], given[0].value)
        setattr(made, "shown", shown)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(made, node))

    @staticmethod
    def _pairs(node: ast.Call) -> bool:
        """Report whether a call orders `d.items()` without a key."""
        source = node.args[0] if len(node.args) == 1 else None
        view = isinstance(source, ast.Call) and isinstance(source.func, ast.Attribute) and source.func.attr == "items"
        return view and not source.args and all(k.arg != "key" for k in node.keywords)  # type: ignore[union-attr]

    def _pops_item(self, node: ast.expr) -> bool:
        return (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr == "popitem"
            and "popitem" not in self._defined
        )

    @staticmethod
    def _popped(node: ast.Call) -> tuple[ast.expr, ast.expr]:
        """Return the last key of a dict, and the call that removes it and returns its value."""
        assert isinstance(node.func, ast.Attribute)
        held = node.func.value
        if node.args or node.keywords:
            raise refusal(node, f"{ast.unparse(node)}: popitem() takes no arguments here")
        if any(isinstance(n, (ast.Call, ast.NamedExpr)) for n in ast.walk(held)):
            raise refusal(node, f"{ast.unparse(node)}: bind {ast.unparse(held)} to a variable first")

        def key() -> ast.expr:
            keys = ast.Call(ast.Name("list", ast.Load()), [copy.deepcopy(held)], [])
            last = ast.Subscript(keys, ast.UnaryOp(ast.USub(), ast.Constant(1)), ast.Load())
            setattr(last, LAST_KEY, True)  # noqa: B010
            return last

        return key(), ast.Call(ast.Attribute(held, "pop", ast.Load()), [key()], [])

    def _bound(self, value: ast.expr, tests: list[ast.expr]) -> ast.expr:
        """Bind a value to a new name in a test that is always true, and return the name."""
        self._count += 1
        name = f"__mgen_given{self._count}"
        named = ast.NamedExpr(ast.Name(name, ast.Store()), value)
        tests.append(ast.Call(ast.Name(RAN, ast.Load()), [named], []))
        return ast.Name(name, ast.Load())

    @staticmethod
    def _whole(source: ast.expr) -> ast.expr:
        """Return the dict of `d.values()`, or the source itself."""
        view = isinstance(source, ast.Call) and isinstance(source.func, ast.Attribute) and source.func.attr in _VIEWS
        return source.func.value if view and not source.args else source  # type: ignore[attr-defined]

    def _with_default(self, node: ast.Call, source: ast.expr, default: ast.expr) -> ast.expr:
        tests: list[ast.expr] = []
        plain = is_plain(default)
        whole = self._whole(source)
        if not (_is_path(whole) and plain):
            if isinstance(source, ast.GeneratorExp):
                source = ast.ListComp(source.elt, source.generators)
            elif whole is not source or called(source) in _LAZY:
                source = ast.Call(ast.Name("list", ast.Load()), [source], [])
            whole = source = self._bound(source, tests)
        if not plain:
            default = self._bound(default, tests)
        node.args = [source]
        node.keywords = [k for k in node.keywords if k.arg != "default"]
        tests.append(copy.deepcopy(whole))
        test = tests[0] if len(tests) == 1 else ast.BoolOp(ast.And(), tests)
        return ast.IfExp(test, node, default)


def rewrite_short_forms(tree: ast.Module) -> ast.Module:
    """Rewrite the module in place."""
    made: ast.Module = _ShortForms(tree).visit(tree)
    return made
