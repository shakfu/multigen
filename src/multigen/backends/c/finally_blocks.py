"""`try/finally`: a statement that leaves the try records where it goes, and jumps to the finally block.

`return f()` in the try becomes `mgen_ret_1 = f(); mgen_left_1 = 2` and a jump. The finally block then ends with
`if mgen_left_1 == 2: return mgen_ret_1`. An exception is caught, kept, and raised again there.
A return inside a finally block replaces what the try was doing, as in Python.
"""

from __future__ import annotations

import ast
import copy

RAISES, RETURNS, BREAKS, CONTINUES = 1, 2, 3, 4
LEFT = "mgen_left_"
_RESULT = "mgen_ret_"


class Leave(ast.Raise):
    """Jumps to the finally block of the try numbered `number`. Like a raise, it never goes on."""

    number: int


class RaiseAgain(ast.Raise):
    """Raises the exception that left the try numbered `number`."""

    number: int


def finally_number(stmt: ast.Try) -> int:
    """Return the number of a try that has a finally block, else 0."""
    return getattr(stmt, "number", 0)


def _name(text: str, ctx: ast.expr_context) -> ast.Name:
    return ast.Name(text, ctx)


def _goes_on(body: list[ast.stmt]) -> bool:
    """Report whether the statement after a block may run after it."""
    last = body[-1] if body else None
    if isinstance(last, (ast.Return, ast.Raise, ast.Break, ast.Continue)):
        return False
    if isinstance(last, ast.If):
        return not last.orelse or _goes_on(last.body) or _goes_on(last.orelse)
    if isinstance(last, ast.With):
        return _goes_on(last.body)
    if isinstance(last, ast.Try):
        if last.finalbody and not _goes_on(last.finalbody):
            return False
        return _goes_on(last.orelse or last.body) or any(_goes_on(h.body) for h in last.handlers)
    return True


class _Exits(ast.NodeTransformer):
    """Rewrites the statements of one try that leave it."""

    def __init__(self, func: ast.FunctionDef, number: int) -> None:
        self._func = func
        self._number = number
        self._loops = 0
        self.used: set[int] = set()

    def _leave(self, node: ast.stmt, how: int, first: list[ast.stmt]) -> list[ast.stmt]:
        self.used.add(how)
        jump = Leave(None, None)
        jump.number = self._number
        left = ast.Assign([_name(f"{LEFT}{self._number}", ast.Store())], ast.Constant(how))
        return [ast.fix_missing_locations(ast.copy_location(s, node)) for s in (*first, left, jump)]

    def visit_Return(self, node: ast.Return) -> list[ast.stmt]:
        if node.value is None:
            return self._leave(node, RETURNS, [])
        kind = self._func.returns
        if self._func.name == "main" or kind is None or ast.unparse(kind) == "None":
            return self._leave(node, RETURNS, [ast.Expr(node.value)])
        target = _name(f"{_RESULT}{self._number}", ast.Store())
        return self._leave(node, RETURNS, [ast.AnnAssign(target, copy.deepcopy(kind), node.value, 1)])

    def visit_Break(self, node: ast.Break) -> ast.stmt | list[ast.stmt]:
        return node if self._loops else self._leave(node, BREAKS, [])

    def visit_Continue(self, node: ast.Continue) -> ast.stmt | list[ast.stmt]:
        return node if self._loops else self._leave(node, CONTINUES, [])

    def _loop(self, node: ast.For | ast.While) -> ast.stmt:
        self._loops += 1
        node.body = self.block(node.body)
        self._loops -= 1
        node.orelse = self.block(node.orelse)
        return node

    visit_For = visit_While = _loop  # noqa: N815

    def block(self, body: list[ast.stmt]) -> list[ast.stmt]:
        made: list[ast.stmt] = []
        for stmt in body:
            found = self.visit(stmt)
            made += found if isinstance(found, list) else [found]
        return made


class _BareRaise(ast.NodeTransformer):
    """Makes a bare `raise` in a finally block raise the exception that the block runs for, if there is one."""

    def __init__(self, test: ast.stmt) -> None:
        self._test = test

    def visit_ExceptHandler(self, node: ast.ExceptHandler) -> ast.ExceptHandler:
        return node

    def visit_Raise(self, node: ast.Raise) -> ast.stmt | list[ast.stmt]:
        if node.exc is not None or type(node) is not ast.Raise:
            return node
        return [ast.fix_missing_locations(ast.copy_location(copy.deepcopy(self._test), node)), node]


class _Finally(ast.NodeTransformer):
    """Rewrites each try of a function that has a finally block, innermost first."""

    def __init__(self) -> None:
        self._func: ast.FunctionDef | None = None
        self._count = 0

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.stmt:
        self._func, self._count = node, 0
        self.generic_visit(node)
        return node

    def visit_Try(self, node: ast.Try) -> ast.stmt | list[ast.stmt]:
        self.generic_visit(node)
        if not node.finalbody or self._func is None:
            return node
        self._count += 1
        number = self._count
        exits = _Exits(self._func, number)
        goes_on = _goes_on(node.orelse or node.body) or any(_goes_on(h.body) for h in node.handlers)
        node.body, node.orelse = exits.block(node.body), exits.block(node.orelse)
        for handler in node.handlers:
            handler.body = exits.block(handler.body)
        again = RaiseAgain(None, None)
        again.number = number
        steps: list[tuple[int, ast.stmt]] = [(RAISES, again)]
        if RETURNS in exits.used:
            typed = any(isinstance(n, ast.Name) and n.id == f"{_RESULT}{number}" for n in ast.walk(node))
            steps.append((RETURNS, ast.Return(_name(f"{_RESULT}{number}", ast.Load()) if typed else None)))
        steps += [(BREAKS, ast.Break())] if BREAKS in exits.used else []
        steps += [(CONTINUES, ast.Continue())] if CONTINUES in exits.used else []
        after: list[ast.stmt] = []
        for how, step in steps:
            test = ast.Compare(_name(f"{LEFT}{number}", ast.Load()), [ast.Eq()], [ast.Constant(how)])
            # Without a way to go on, the last step needs no test, and C sees that the function returns.
            after.append(step if step is steps[-1][1] and not goes_on else ast.If(test, [step], []))
        pending = ast.Compare(_name(f"{LEFT}{number}", ast.Load()), [ast.Eq()], [ast.Constant(RAISES)])
        bare = _BareRaise(ast.If(pending, [copy.copy(again)], []))
        node.finalbody = bare.visit(ast.Module(node.finalbody, [])).body
        if _goes_on(node.finalbody):
            node.finalbody += [ast.fix_missing_locations(ast.copy_location(s, node)) for s in after]
        node.number = number  # type: ignore[attr-defined]
        first = ast.Assign([_name(f"{LEFT}{number}", ast.Store())], ast.Constant(0))
        return [ast.fix_missing_locations(ast.copy_location(first, node)), node]


def rewrite_finally(tree: ast.Module) -> None:
    """Rewrite the finally blocks of a module in place."""
    if any(isinstance(n, ast.Try) and n.finalbody for n in ast.walk(tree)):
        _Finally().visit(tree)
