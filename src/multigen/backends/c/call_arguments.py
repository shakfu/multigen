"""Keyword-only and positional-only parameters, `*args`, and `*` in calls and displays.

A function keeps one list of parameters in C: `*args: T` is a `list[T]`, and a keyword-only parameter is an
ordinary one. `Parameters` records what a call may give by position. The tuple that Python makes for `*args`
differs from a list in how it prints and compares, so its uses are limited to those where both agree.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable, Sequence

from .inheritance import refusal
from .tuple_values import called, listed

SPREAD = "mgen_spread"  # mgen_spread(xs, n, more, read, "f"): read, once xs has given n parameters of f.
REQUIRED = "__mgen_required"  # The default of a parameter that has none but follows one that has.
_READERS = {"len", "sum", "min", "max", "sorted", "any", "all", "list", "set", "enumerate", "zip", "reversed", "bool"}


class Parameters(list[tuple[str, "ast.expr | None"]]):
    """The name and default of each parameter, and which of them a call may give by position."""

    def __init__(self, args: ast.arguments, skip: int = 0) -> None:
        first = len(args.args) - len(args.defaults)
        for at, arg in enumerate(args.args):
            default = args.defaults[at - first] if at >= first else None
            missing = isinstance(default, ast.Name) and default.id == REQUIRED
            self.append((arg.arg, None if missing else default))
        del self[:skip]
        self.unnamed = max(0, getattr(args, "unnamed", 0) - skip)  # How many a call cannot give by name.
        self.positional: int = getattr(args, "positional", len(args.args)) - skip
        self.collects: bool = getattr(args, "collects", False)


def positional_names(args: ast.arguments) -> list[str]:
    """Return the parameters that a call may give by position."""
    return [a.arg for a in args.args[: getattr(args, "positional", len(args.args))]]


def add_first(args: ast.arguments, name: str) -> None:
    """Add a parameter before the others."""
    args.args.insert(0, ast.arg(name))
    if hasattr(args, "positional"):
        args.positional += 1


def drop_first(args: ast.arguments) -> None:
    """Remove the first parameter."""
    del args.args[0]
    if hasattr(args, "positional"):
        args.positional -= 1


def forwarded(args: ast.arguments, skip: int = 0) -> tuple[list[ast.expr], list[ast.keyword]]:
    """Return the arguments of a call that passes on all of a function's parameters."""
    names = positional_names(args)
    others = [a.arg for a in args.args[len(names) :]]
    given: list[ast.expr] = [ast.Name(name, ast.Load()) for name in names[skip:]]
    if getattr(args, "collects", False):
        given.append(ast.Starred(ast.Name(others.pop(0), ast.Load()), ast.Load()))
    return given, [ast.keyword(name, ast.Name(name, ast.Load())) for name in others]


def _joined(elements: Sequence[ast.expr], name: Callable[[], str]) -> ast.expr:
    """Return `[a, *xs, b]` as `[a] + [x for x in xs] + [b]`."""
    parts: list[ast.expr] = []
    for element in elements:
        if isinstance(element, ast.Starred):
            parts.append(listed(element.value, name()))
        elif parts and isinstance(parts[-1], ast.List):
            parts[-1].elts.append(element)
        else:
            parts.append(ast.List([element], ast.Load()))
    made = parts[0] if parts else ast.List([], ast.Load())
    for part in parts[1:]:
        made = ast.BinOp(made, ast.Add(), part)
    return made


class _Arguments(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self._defined = {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}
        self._count = 0
        self.changed = False

    def _name(self) -> str:
        self._count += 1
        return f"__mgen_spread{self._count}_"

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.FunctionDef:
        args = node.args
        if args.vararg is not None:
            _check_uses(node, args.vararg.arg)
        self.generic_visit(node)
        if args.kwarg is not None:
            raise refusal(node, f"**{args.kwarg.arg} in {node.name}() is not supported; name the parameters")
        if not (args.posonlyargs or args.vararg or args.kwonlyargs):
            return node
        self.changed = True
        required = ast.Name(REQUIRED, ast.Load())
        setattr(args, "unnamed", len(args.posonlyargs))  # noqa: B010
        args.args = args.posonlyargs + args.args
        setattr(args, "positional", len(args.args))  # noqa: B010
        setattr(args, "collects", args.vararg is not None)  # noqa: B010
        later: list[tuple[ast.arg, ast.expr | None]] = list(zip(args.kwonlyargs, args.kw_defaults))
        if args.vararg is not None:
            if args.vararg.annotation is None:
                raise refusal(node, f"Annotate *{args.vararg.arg} of {node.name}() with the type of its elements")
            kind = ast.Subscript(ast.Name("list", ast.Load()), args.vararg.annotation, ast.Load())
            later.insert(0, (ast.copy_location(ast.arg(args.vararg.arg, kind), args.vararg), None))
        for arg, default in later:
            args.args.append(arg)
            if default is not None or args.defaults:
                args.defaults.append(copy.deepcopy(default or required))
        args.posonlyargs, args.vararg, args.kwonlyargs, args.kw_defaults = [], None, [], []
        return ast.fix_missing_locations(node)

    def visit_List(self, node: ast.List) -> ast.expr:
        self.generic_visit(node)
        if not isinstance(node.ctx, ast.Load) or not any(isinstance(e, ast.Starred) for e in node.elts):
            return node
        self.changed = True
        return ast.fix_missing_locations(ast.copy_location(_joined(node.elts, self._name), node))

    def visit_Set(self, node: ast.Set) -> ast.expr:
        self.generic_visit(node)
        if not any(isinstance(e, ast.Starred) for e in node.elts):
            return node
        self.changed = True
        made = ast.Call(ast.Name("set", ast.Load()), [_joined(node.elts, self._name)], [])
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def visit_Tuple(self, node: ast.Tuple) -> ast.expr:
        self.generic_visit(node)
        if isinstance(node.ctx, ast.Load) and any(isinstance(e, ast.Starred) for e in node.elts):
            raise refusal(node, f"{ast.unparse(node)}: `*` in a tuple is not supported; use a list")
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        if any(k.arg is None for k in node.keywords):
            raise refusal(node, f"{ast.unparse(node)}: `**` in a call is not supported; name the arguments")
        args: list[ast.expr] = []
        for arg in node.args:  # f(*[a, b]) is f(a, b).
            literal = isinstance(arg, ast.Starred) and isinstance(arg.value, (ast.List, ast.Tuple))
            args += arg.value.elts if literal else [arg]  # type: ignore[attr-defined]
        node.args = args
        shown = copy.deepcopy(node)
        self.generic_visit(node)
        if not any(isinstance(a, ast.Starred) for a in node.args):
            return node
        self.changed = True
        if called(node) == "print" and "print" not in self._defined:
            return self._printed(node)
        if called(node) and called(node) not in self._defined:
            raise refusal(
                shown, f"{ast.unparse(shown)}: `*` is supported in calls of the module's functions and print()"
            )
        for arg in node.args:
            if isinstance(arg, ast.Starred):
                if isinstance(arg.value, ast.GeneratorExp):
                    arg.value = ast.ListComp(arg.value.elt, arg.value.generators)
                elif called(arg.value) in ("range", "reversed"):
                    arg.value = ast.Call(ast.Name("list", ast.Load()), [arg.value], [])
                if not isinstance(arg.value, ast.Name):
                    arg.value = ast.NamedExpr(ast.Name(self._name(), ast.Store()), arg.value)
        return ast.fix_missing_locations(node)

    def _printed(self, node: ast.Call) -> ast.expr:
        """Return print(a, *xs) as a print of one text, joined by `sep`."""
        sep: ast.expr = ast.Constant(" ")
        for keyword in node.keywords:
            if keyword.arg == "sep" and not (isinstance(keyword.value, ast.Constant) and keyword.value.value is None):
                sep = keyword.value
        if not isinstance(sep, (ast.Constant, ast.Name)):
            raise refusal(node, f"{ast.unparse(node)}: bind sep to a variable first")

        def text(expr: ast.expr) -> ast.expr:
            return ast.Call(ast.Name("str", ast.Load()), [expr], [])

        parts: list[ast.expr] = []
        for arg in node.args:
            if isinstance(arg, ast.Starred):
                each = self._name()
                source = ast.comprehension(ast.Name(each, ast.Store()), arg.value, [], 0)
                made = ast.ListComp(text(ast.Name(each, ast.Load())), [source])
                parts.append(made)
            elif parts and isinstance(parts[-1], ast.List):
                parts[-1].elts.append(text(arg))
            else:
                parts.append(ast.List([text(arg)], ast.Load()))
        whole = parts[0]
        for part in parts[1:]:
            whole = ast.BinOp(whole, ast.Add(), part)
        node.args = [ast.Call(ast.Attribute(sep, "join", ast.Load()), [whole], [])]
        node.keywords = [k for k in node.keywords if k.arg != "sep"]
        return ast.fix_missing_locations(node)


def _check_uses(function: ast.FunctionDef, name: str) -> None:
    """Refuse a use of `*name` that would show that it is a list and not a tuple."""
    allowed: set[int] = set()

    def allow(expr: ast.expr | None) -> None:
        while isinstance(expr, ast.Subscript) and isinstance(expr.slice, ast.Slice):
            expr = expr.value
        allowed.add(id(expr))

    for node in (n for stmt in function.body for n in ast.walk(stmt)):
        if isinstance(node, (ast.For, ast.comprehension)):
            allow(node.iter)
        elif isinstance(node, ast.Starred):
            allow(node.value)
        elif isinstance(node, ast.Subscript) and not isinstance(node.slice, ast.Slice):
            if isinstance(node.ctx, ast.Load):
                allow(node.value)
        elif isinstance(node, ast.Compare) and isinstance(node.ops[-1], (ast.In, ast.NotIn)):
            allow(node.comparators[-1])
        elif isinstance(node, (ast.If, ast.While, ast.IfExp, ast.Assert)):
            allow(node.test)
        elif isinstance(node, ast.UnaryOp) and isinstance(node.op, ast.Not):
            allow(node.operand)
        elif isinstance(node, ast.Assign) and all(isinstance(t, (ast.Tuple, ast.List)) for t in node.targets):
            allow(node.value)
        elif isinstance(node, ast.Call):
            joins = isinstance(node.func, ast.Attribute) and node.func.attr in ("join", "index", "count", "extend")
            if joins or called(node) in _READERS:
                for arg in node.args:
                    allow(arg)
            if isinstance(node.func, ast.Attribute) and node.func.attr in ("index", "count"):
                allow(node.func.value)
    for node in (n for stmt in function.body for n in ast.walk(stmt)):
        if isinstance(node, ast.Name) and node.id == name and id(node) not in allowed:
            raise refusal(node, f"'{name}' is a tuple of any length here, which is only read: use list({name})")


def rewrite_arguments(tree: ast.Module) -> bool:
    """Rewrite the module in place; report whether anything changed."""
    rewriter = _Arguments(tree)
    rewriter.visit(tree)
    return rewriter.changed


def _shown(call: ast.Call) -> str:
    """Return a call as the program has it, without the names that hold what follows `*`."""
    shown = copy.deepcopy(call)
    for arg in shown.args:
        if isinstance(arg, ast.Starred) and isinstance(arg.value, ast.NamedExpr):
            if arg.value.target.id.startswith("__mgen_"):
                arg.value = arg.value.value
    return ast.unparse(shown)


def arranged(
    call: ast.Call,
    parameters: Parameters,
    type_of: Callable[[ast.expr], str],
    elements: Callable[[ast.expr], list[ast.expr] | None],
    name: Callable[[], str],
) -> ast.Call:
    """Return a call without `*`: each argument stands for one parameter, and those `*args` takes are one list.

    `elements` returns the reads of a tuple, or None for another value.
    """
    if not parameters.collects and not any(isinstance(a, ast.Starred) for a in call.args):
        return call
    shown = ast.unparse(call.func)
    named = {k.arg for k in call.keywords}
    flat: list[ast.expr] = []
    for at, arg in enumerate(call.args):
        if not isinstance(arg, ast.Starred):
            flat.append(arg)
            continue
        whole = arg.value
        if (reads := elements(whole)) is not None:
            flat += reads
            continue
        wanted = parameters.positional - len(flat)
        if parameters.collects and wanted <= 0:
            flat.append(arg)
            continue
        if not type_of(whole).startswith("vec_"):
            raise refusal(call, f"{_shown(call)}: `*` takes a list or a tuple here")
        filled = [n for n, default in parameters[len(flat) : parameters.positional] if n not in named]
        optional = any(default is not None for _, default in parameters[len(flat) : parameters.positional])
        after = any(not isinstance(a, ast.Starred) or not parameters.collects for a in call.args[at + 1 :])
        if len(filled) != wanted or not wanted or optional or after:
            raise refusal(
                call,
                f"{_shown(call)}: a list after `*` must give all the parameters that are left, "
                "and none of them may have a default",
            )
        again = whole.target if isinstance(whole, ast.NamedExpr) else whole
        assert isinstance(again, ast.Name)
        reads = [ast.Subscript(ast.Name(again.id, ast.Load()), ast.Constant(i), ast.Load()) for i in range(wanted)]
        limits = [ast.Constant(wanted), ast.Constant(parameters.collects)]
        first = ast.Call(ast.Name(SPREAD, ast.Load()), [whole, *limits, reads[0], ast.Constant(shown)], [])
        flat += [first, *reads[1:]]
        if parameters.collects:
            rest = ast.Subscript(ast.Name(again.id, ast.Load()), ast.Slice(ast.Constant(wanted)), ast.Load())
            flat.append(ast.Starred(rest, ast.Load()))
    if parameters.collects:
        fixed, others = flat[: parameters.positional], flat[parameters.positional :]
        if others and len(fixed) < parameters.positional:
            raise refusal(call, f"{_shown(call)} gives no value for a parameter before `*`")
        keywords = [ast.keyword(parameters[parameters.positional][0], _joined(others, name)), *call.keywords]
        made = ast.Call(call.func, fixed, keywords)
    else:
        made = ast.Call(call.func, flat, call.keywords)
    return ast.fix_missing_locations(ast.copy_location(made, call))
