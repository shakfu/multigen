"""`default=` of min and max, and `d.popitem()`, rewritten as other Python before the conversion.

`max(xs, default=v)` becomes `max(xs) if xs else v`. Values that are not plain names are bound with `:=` first, so each
runs once and in Python's order. `d.popitem()` becomes the pair `(<last key>, d.pop(<last key>))`.
"""

from __future__ import annotations

import ast
import copy

from .inheritance import refusal
from .tuple_values import called
from .unbound_names import RAN

LAST_KEY = "last_key"  # Marks `list(d)[-1]`, which is read from the end of the dict, without the list.
_LAZY = {"range", "enumerate", "zip", "map", "filter", "reversed"}
_VIEWS = {"keys", "values", "items"}


def _is_plain(expr: ast.expr) -> bool:
    """Report whether an expression can be evaluated twice, or not at all, without a difference."""
    if isinstance(expr, ast.UnaryOp):
        return _is_plain(expr.operand)
    if isinstance(expr, ast.Tuple):
        return all(map(_is_plain, expr.elts))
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

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if self._pops_item(node):
            pair = ast.Tuple(list(self._popped(node)), ast.Load())
            return ast.fix_missing_locations(ast.copy_location(pair, node))
        given = [k for k in node.keywords if k.arg == "default"]
        if called(node) not in ("min", "max") or called(node) in self._defined or not given or len(node.args) != 1:
            return node
        if self._unnamed and not (_is_plain(given[0].value) and _is_path(self._whole(node.args[0]))):
            text = f"{ast.unparse(node)}: bind the values to variables first, or compute this in a function"
            raise refusal(node, text)
        shown = copy.deepcopy(node)
        made = self._with_default(node, node.args[0], given[0].value)
        setattr(made, "shown", shown)  # noqa: B010
        return ast.fix_missing_locations(ast.copy_location(made, node))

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
        plain = _is_plain(default)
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
