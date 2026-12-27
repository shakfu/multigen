"""Rewrite `a < b < c` as `a < b and b < c`, with each operand evaluated once."""

from __future__ import annotations

import ast
import copy

from .named_expressions import assigned_names


class Once(ast.BoolOp):
    """An `and` whose operands read, by `name`, the value of `bound`, which is evaluated once and first."""

    _fields = ("name", "bound", "op", "values")
    name: str
    bound: ast.expr


class _Chains(ast.NodeTransformer):
    def __init__(self, changing: set[str]) -> None:
        self._changing = changing  # Names that a call may rebind.
        self._count = 0

    def visit_Compare(self, node: ast.Compare) -> ast.expr:
        self.generic_visit(node)
        return node if len(node.ops) == 1 else ast.fix_missing_locations(self._chain(node))

    def _chain(self, node: ast.Compare) -> ast.expr:
        if len(node.ops) == 1:
            return node
        middle = node.comparators[0]
        if self._is_fixed(middle):
            first = ast.Compare(node.left, node.ops[:1], [middle])
            others = ast.Compare(copy.deepcopy(middle), node.ops[1:], node.comparators[1:])
            tests = [ast.copy_location(first, node), self._chain(ast.copy_location(others, node))]
            return ast.copy_location(ast.BoolOp(ast.And(), tests), node)
        # The left operand runs before the middle one.
        early = not self._is_fixed(node.left)
        self._count += 1
        name = f"__mgen_chained{self._count}_"
        read = ast.copy_location(ast.Name(name, ast.Load()), node.left if early else middle)
        rest = ast.Compare(node.left, node.ops, [read, *node.comparators[1:]])
        if early:
            rest = ast.Compare(read, node.ops, node.comparators)
        bound = node.left if early else middle
        values = [self._chain(ast.copy_location(rest, node))]
        made = Once(name=name, bound=bound, op=ast.And(), values=values)  # type: ignore[call-arg]
        return ast.copy_location(made, node)

    def _is_fixed(self, expr: ast.expr) -> bool:
        """Report whether an operand can be read twice: it is cheap, and nothing between the reads changes it."""
        if isinstance(expr, ast.UnaryOp):
            return isinstance(expr.operand, ast.Constant)
        if isinstance(expr, ast.Tuple):
            return all(map(self._is_fixed, expr.elts))
        return isinstance(expr, ast.Constant) or (isinstance(expr, ast.Name) and expr.id not in self._changing)


def rewrite_chains(tree: ast.Module) -> None:
    """Rewrite the module in place."""
    changing = {name for n in ast.walk(tree) if isinstance(n, ast.Global) for name in n.names}
    changing |= assigned_names([tree])
    _Chains(changing).visit(tree)
