"""Keyword-only and positional-only parameters, `*args`, `**kwargs`, and `*` and `**` in calls.

A function keeps one list of parameters in C: `*args: T` is a `list[T]`, and a keyword-only parameter is an
ordinary one. `Parameters` records what a call may give by position. The tuple that Python makes for `*args`
differs from a list in how it prints and compares, so its uses are limited to those where both agree.

`**kwargs: T` is a last parameter that holds a `dict[str, T]`. `f(**d)` reads the parameters that are left from `d`, and
checks its keys when it runs.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable, Sequence

from .inheritance import refusal
from .tuple_values import called, listed

SPREAD = "mgen_spread"  # mgen_spread(xs, n, more, read, "f"): read, once xs has given n parameters of f.
KEYWORD = "mgen_keyword"  # mgen_keyword(k, "f", "a,b", "c"): True, or TypeError if f(**d) cannot take the key k.
ABSENT = "mgen_absent"  # mgen_absent(d, "a", "f"): True, or stops the program: d holds no value of a's type.
CHECKED = "mgen_checked"  # mgen_checked(test, x): x, once the test ran.
GIVEN = "mgen_given"  # mgen_given(d, "a", "f"): True, or TypeError if f(**d) gives no value for a.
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
        self.gathers: bool = getattr(args, "gathers", False)  # The last one is `**kwargs`.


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
    rest = [others.pop()] if getattr(args, "gathers", False) else []
    keywords = [ast.keyword(name, ast.Name(name, ast.Load())) for name in others]
    return given, keywords + [ast.keyword(None, ast.Name(name, ast.Load())) for name in rest]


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
        if not (args.posonlyargs or args.vararg or args.kwonlyargs or args.kwarg):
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
        setattr(args, "gathers", args.kwarg is not None)  # noqa: B010
        if args.kwarg is not None:
            if args.kwarg.annotation is None:
                raise refusal(node, f"Annotate **{args.kwarg.arg} of {node.name}() with the type of its values")
            types = ast.Tuple([ast.Name("str", ast.Load()), args.kwarg.annotation], ast.Load())
            held = ast.Subscript(ast.Name("dict", ast.Load()), types, ast.Load())
            later.append((ast.copy_location(ast.arg(args.kwarg.arg, held), args.kwarg), None))
        for arg, default in later:
            args.args.append(arg)
            if default is not None or args.defaults:
                args.defaults.append(copy.deepcopy(default or required))
        args.posonlyargs, args.vararg, args.kwonlyargs, args.kw_defaults, args.kwarg = [], None, [], [], None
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
        args: list[ast.expr] = []
        for arg in node.args:  # f(*[a, b]) is f(a, b).
            literal = isinstance(arg, ast.Starred) and isinstance(arg.value, (ast.List, ast.Tuple))
            args += arg.value.elts if literal else [arg]  # type: ignore[attr-defined]
        node.args = args
        keywords: list[ast.keyword] = []
        for keyword in node.keywords:  # f(**{"a": b}) is f(a=b).
            named = _entries(keyword.value) if keyword.arg is None else None
            keywords += [keyword] if named is None else named
        node.keywords = keywords
        names = [k.arg for k in keywords if k.arg is not None]
        if again := next((n for n in names if names.count(n) > 1), None):
            raise refusal(node, f"{ast.unparse(node)} gives '{again}' twice: Python raises TypeError")
        shown = copy.deepcopy(node)
        self.generic_visit(node)
        self._bind_unpacked(node, shown)
        if not any(isinstance(a, ast.Starred) for a in node.args):
            return node
        self.changed = True
        if called(node) == "print" and "print" not in self._defined:
            return self._printed(node)
        if called(node) in ("min", "max") and called(node) not in self._defined:
            only = node.args[0].value if len(node.args) == 1 and isinstance(node.args[0], ast.Starred) else None
            if only is not None and called(only) in ("range", "reversed"):
                only = ast.Call(ast.Name("list", ast.Load()), [only], [])
            node.args = [only or _joined(node.args, self._name)]
            setattr(node, "several", shown)  # noqa: B010 - With fewer than two values Python does something else.
            return ast.fix_missing_locations(node)
        if called(node) and called(node) not in self._defined:
            raise refusal(
                shown,
                f"{ast.unparse(shown)}: `*` is supported in calls of the module's functions, print(), min() and max()",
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

    def _bind_unpacked(self, node: ast.Call, shown: ast.Call) -> None:
        """Give the dict after `**` a name: each parameter that is left reads it."""
        unpacked = [k for k in node.keywords if k.arg is None]
        if not unpacked:
            return
        self.changed = True
        if called(node) and called(node) not in self._defined:
            raise refusal(shown, f"{ast.unparse(shown)}: `**` is supported in calls of the module's functions")
        if len(unpacked) > 1:
            raise refusal(shown, f"{ast.unparse(shown)}: merge the dicts first, as in `**(a | b)`")
        if not isinstance(unpacked[0].value, ast.Name):
            unpacked[0].value = ast.NamedExpr(ast.Name(self._name(), ast.Store()), unpacked[0].value)
        ast.fix_missing_locations(node)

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


def _entries(expr: ast.expr) -> list[ast.keyword] | None:
    """Return the entries of a dict display whose keys are names, as keyword arguments."""
    if not isinstance(expr, ast.Dict):
        return None
    names = [k.value for k in expr.keys if isinstance(k, ast.Constant) and isinstance(k.value, str)]
    if len(names) < len(expr.keys) or len(set(names)) < len(names) or not all(n.isidentifier() for n in names):
        return None
    return [ast.copy_location(ast.keyword(n, v), v) for n, v in zip(names, expr.values)]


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


def shown_call(call: ast.Call) -> str:
    """Return a call as the program has it, without the names that hold what follows `*`."""
    shown = copy.deepcopy(call)
    for arg in shown.args:
        if isinstance(arg, ast.Starred) and isinstance(arg.value, ast.NamedExpr):
            if arg.value.target.id.startswith("__mgen_"):
                arg.value = arg.value.value
    for keyword in shown.keywords:
        if keyword.arg is None and isinstance(keyword.value, ast.NamedExpr):
            keyword.value = keyword.value.value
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
    text, test = shown_call(call), None
    if parameters.gathers or any(k.arg is None for k in call.keywords):
        call, test = _placed_keywords(call, parameters, type_of, name)
    if not parameters.collects and not any(isinstance(a, ast.Starred) for a in call.args):
        return _checked(call, test)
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
            raise refusal(call, f"{text}: `*` takes a list or a tuple here")
        filled = [n for n, default in parameters[len(flat) : parameters.positional] if n not in named]
        optional = any(default is not None for _, default in parameters[len(flat) : parameters.positional])
        after = any(not isinstance(a, ast.Starred) or not parameters.collects for a in call.args[at + 1 :])
        if len(filled) != wanted or not wanted or optional or after:
            raise refusal(
                call,
                f"{text}: a list after `*` must give all the parameters that are left, "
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
            raise refusal(call, f"{text} gives no value for a parameter before `*`")
        keywords = [ast.keyword(parameters[parameters.positional][0], _joined(others, name)), *call.keywords]
        made = ast.Call(call.func, fixed, keywords)
    else:
        made = ast.Call(call.func, flat, call.keywords)
    return _checked(ast.fix_missing_locations(ast.copy_location(made, call)), test)


def _placed_keywords(
    call: ast.Call, parameters: Parameters, type_of: Callable[[ast.expr], str], name: Callable[[], str]
) -> tuple[ast.Call, ast.expr | None]:
    """Return a call without `**`, and a test that it must run first.

    Its keywords all name parameters: `**kwargs` takes the others as one dict.
    """

    def plain(arg: str | None) -> str:
        return (arg or "").removeprefix("__mgen_kw_")

    function = plain(ast.unparse(call.func).split(".")[-1])
    test: ast.expr | None = None
    named_only = [n for n, _ in parameters[parameters.unnamed : len(parameters) - parameters.gathers]]
    by_name = [k.arg for k in call.keywords if k.arg is not None]
    if parameters.collects:
        named_only.remove(parameters[parameters.positional][0])
    # What follows `*` gives every parameter that is left, or `arranged` refuses it.
    spreads = any(isinstance(a, ast.Starred) for a in call.args)
    given = [
        n for n, _ in parameters[: parameters.positional if spreads else min(len(call.args), parameters.positional)]
    ]
    left = [n for n in named_only if n not in given and n not in by_name]
    keywords: list[ast.keyword] = []
    rest: list[ast.expr] = []
    for keyword in call.keywords:
        if keyword.arg is not None and (keyword.arg in named_only or not parameters.gathers):
            keywords.append(keyword)
        elif keyword.arg is not None:
            entry = ast.Constant(plain(keyword.arg))
            if rest and isinstance(rest[-1], ast.Dict):
                rest[-1].keys.append(entry)
                rest[-1].values.append(keyword.value)
            else:
                rest.append(ast.Dict([entry], [keyword.value]))
        else:
            if not type_of(keyword.value).startswith("map_str_"):
                raise refusal(call, f"{shown_call(call)}: `**` takes a dict with str keys here")
            taken = [plain(n) for n in given if n in named_only] + [plain(n) for n in by_name]
            if not left and not parameters.gathers:
                test = _is_empty_test(keyword.value, function, taken, name())
                continue
            keywords += _read_from(keyword.value, type_of, function, taken, left, parameters, rest, name())
    if parameters.gathers:
        whole = rest[0] if rest else ast.Dict([], [])
        for part in rest[1:]:
            whole = ast.BinOp(whole, ast.BitOr(), part)
        keywords.append(ast.keyword(parameters[-1][0], whole))
    made = ast.Call(call.func, call.args, keywords)
    return ast.fix_missing_locations(ast.copy_location(made, call)), test


def _checked(call: ast.Call, test: ast.expr | None) -> ast.Call:
    """Return a call that runs a test before one of its arguments; without arguments there is no place for it."""
    if test is None:
        return call

    def checked(value: ast.expr) -> ast.expr:
        return ast.Call(ast.Name(CHECKED, ast.Load()), [test, value], [])

    if call.args:
        call.args[-1] = checked(call.args[-1])
    elif call.keywords:
        call.keywords[0].value = checked(call.keywords[0].value)
    else:
        raise refusal(call, f"{shown_call(call)}: `**` is not supported here: the function takes no argument")
    return ast.fix_missing_locations(call)


def _is_empty_test(whole: ast.expr, function: str, taken: list[str], key: str) -> ast.expr:
    """Return the test of f(**d) where every parameter has a value: any key raises TypeError."""
    known = [ast.Name(key, ast.Load()), ast.Constant(function), ast.Constant(",".join(taken)), ast.Constant(",")]
    source = whole.value if isinstance(whole, ast.NamedExpr) else whole
    each = ast.comprehension(ast.Name(key, ast.Store()), source, [], 0)
    fits = ast.Call(ast.Name(KEYWORD, ast.Load()), known, [])
    return ast.Call(ast.Name("all", ast.Load()), [ast.ListComp(fits, [each])], [])


def _read_from(
    whole: ast.expr,
    type_of: Callable[[ast.expr], str],
    function: str,
    taken: list[str],
    left: list[str],
    parameters: Parameters,
    rest: list[ast.expr],
    key: str,
) -> list[ast.keyword]:
    """Return the parameters that `**d` gives, each read from d; what `**kwargs` takes goes to `rest`."""
    names = [n.removeprefix("__mgen_kw_") for n in left]
    allowed = ast.Constant("" if parameters.gathers else ",".join(names))
    known = ast.Name(key, ast.Load())
    fits = ast.Call(
        ast.Name(KEYWORD, ast.Load()), [known, ast.Constant(function), ast.Constant(",".join(taken)), allowed], []
    )
    tests: list[ast.expr] = []
    unpacked = whole.value if isinstance(whole, ast.NamedExpr) else whole
    if isinstance(whole, ast.NamedExpr) and left:
        tests.append(ast.Call(ast.Name("mgen_ran", ast.Load()), [whole], []))
        whole = ast.Name(whole.target.id, ast.Load())
    if parameters.gathers:
        value = f"{key}v"
        targets = ast.Tuple([ast.Name(key, ast.Store()), ast.Name(value, ast.Store())], ast.Store())
        source = whole if left else unpacked
        others = [ast.Compare(known, [ast.NotEq()], [ast.Constant(n)]) for n in names]
        items = ast.Call(ast.Attribute(source, "items", ast.Load()), [], [])
        kept: list[ast.expr] = [ast.BoolOp(ast.And(), [fits, *others]) if others else fits]
        rest.append(ast.DictComp(known, ast.Name(value, ast.Load()), [ast.comprehension(targets, items, kept, 0)]))
    else:
        each = ast.comprehension(ast.Name(key, ast.Store()), whole, [], 0)
        tests.append(ast.Call(ast.Name("all", ast.Load()), [ast.ListComp(fits, [each])], []))
    defaults = dict(parameters)
    made: list[ast.keyword] = []
    for at, (parameter, text) in enumerate(zip(left, names)):
        read: ast.expr = ast.Subscript(copy.deepcopy(whole), ast.Constant(text), ast.Load())
        default = defaults[parameter]
        first = tests if at == 0 else []
        if default is None:
            given = ast.Call(ast.Name(GIVEN, ast.Load()), [whole, ast.Constant(text), ast.Constant(function)], [])
            read = ast.IfExp(_all([*first, given]), read, copy.deepcopy(read))
        elif type_of(default) not in ("NoneType", type_of(read)):
            absent = ast.Call(ast.Name(ABSENT, ast.Load()), [whole, ast.Constant(text), ast.Constant(function)], [])
            read = ast.IfExp(_all([*first, absent]), copy.deepcopy(default), copy.deepcopy(default))
        else:
            present = ast.Compare(ast.Constant(text), [ast.In()], [whole])
            read = ast.IfExp(_all([*first, present]), read, copy.deepcopy(default))
        setattr(read, "shown", ast.Subscript(unpacked, ast.Constant(text), ast.Load()))  # noqa: B010
        made.append(ast.keyword(parameter, read))
    return made


def _all(tests: list[ast.expr]) -> ast.expr:
    return tests[0] if len(tests) == 1 else ast.BoolOp(ast.And(), tests)
