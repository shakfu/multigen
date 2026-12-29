"""An int stored in a place declared `float`.

Python keeps it an int, so `print(x)` shows `3` where a C double shows `3.0`. The int is converted only if no use of
the place can show a difference: `/`, arithmetic with a float, a comparison, `{x:.2f}`, `math.sqrt(x)`, or another such
place. A double holds ints of up to 53 bits, so a larger one stops the program. If a use computes with ints alone, as
`(x - y) ** 2` may, the limit is lower, so that each result is exact too.
"""

from __future__ import annotations

import ast

from .tuple_values import called
from .type_guesses import MATCH_NAMES, Guesses, parts

BITS = "bits"  # Marks a `float(n)` made here, which stops the program if n has more bits.
SHOWS = "shows"  # Marks an int that is not converted, with the reason.
_DOUBLE_BITS = 53
_MATH = {"sqrt", "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "exp", "log", "log2", "log10"}
_MATH |= {"pow", "hypot", "atan2", "fabs", "degrees", "radians", "copysign", "fmod", "cbrt", "exp2", "expm1", "log1p"}
_MATH_OTHER = {"floor", "ceil", "trunc", "isnan", "isinf", "isfinite", "isclose"}  # These do not give a float.
_WITH_FLOAT = (ast.Add, ast.Sub, ast.Mult, ast.FloorDiv, ast.Mod, ast.Pow)
_FUNCTIONS = (ast.FunctionDef, ast.AsyncFunctionDef)
# ("name", scope, name), ("field", 0, name) or ("result", 0, function).
_Place = tuple[str, int, str]


class _DiffersError(Exception):
    """A use of a place that may show whether it holds an int."""


class WholeFloats:
    """Converts the ints of a module that are stored in float places, where that shows no difference."""

    def __init__(self, tree: ast.Module) -> None:
        self._tree = tree
        self._nodes = list(ast.walk(tree))
        self.fields: set[str] = set()  # The fields that may hold a converted int, which repr() would show.
        if not any(isinstance(n, ast.Name) and n.id == "float" for n in self._nodes):
            return
        self._guesses = Guesses(tree)
        self._parents = self._guesses.parents
        self._functions: dict[str, list[ast.FunctionDef]] = {}
        for node in self._nodes:
            if isinstance(node, ast.FunctionDef):
                self._functions.setdefault(node.name, []).append(node)
        self._classes = {n.name: n for n in self._nodes if isinstance(n, ast.ClassDef)}
        self._known: dict[_Place, tuple[int, str, set[str]]] = {}
        self._running: set[int] = set()
        self._made: list[tuple[ast.expr, ast.expr]] = []
        self._stored: list[tuple[ast.expr, list[_Place]]] = []
        for node in self._nodes:
            self._read(node)
        # The places that ints reach. Every other float place holds floats: the converter refuses an int there.
        self._mixed: set[_Place] | None = None
        self._flows: dict[_Place, set[_Place]] = {}
        mixed: set[_Place] = set()
        for _, places in self._stored:
            for place in places:
                self._uses(place)
                mixed |= self._flows[place]
        self._mixed = mixed
        self._known.clear()
        for value, places in self._stored:
            self._convert(value, places)
        for old, new in self._made:
            self._replace(old, new)

    # Where an int may be stored

    def _read(self, node: ast.AST) -> None:
        if isinstance(node, ast.Call):
            for value in [*node.args, *(k.value for k in node.keywords)]:
                self._fill(value, self._parameters(node, value))
        elif isinstance(node, ast.FunctionDef):
            args = [*node.args.posonlyargs, *node.args.args]
            pairs = [*zip(args[len(args) - len(node.args.defaults) :], node.args.defaults)]
            pairs += [(a, d) for a, d in zip(node.args.kwonlyargs, node.args.kw_defaults) if d is not None]
            for arg, default in pairs:
                self._fill(default, [("name", id(node), arg.arg)] if _is_float(arg.annotation) else [])
        elif isinstance(node, ast.Return) and node.value is not None:
            scope = self._guesses.scope(node)
            if isinstance(scope, ast.FunctionDef) and _is_float(scope.returns):
                self._fill(node.value, [("result", 0, scope.name)])
        elif isinstance(node, ast.AnnAssign) and node.value is not None and _is_float(node.annotation):
            self._fill(node.value, [self._place(node.target)])
        elif isinstance(node, ast.Assign) and _is_number(node.targets[0]):
            targets = [t for t in node.targets if _is_number(t)]
            if all(_is_float(self._guesses.declared(t)) for t in targets):
                self._fill(node.value, [self._place(t) for t in targets])

    def _fill(self, value: ast.expr, places: list[_Place]) -> None:
        """Note a value to convert if it is an int."""
        if not places:
            return
        if isinstance(value, ast.IfExp):
            self._fill(value.body, places)
            self._fill(value.orelse, places)
            return
        if parts(self._guesses.of(value))[0] in ("int", "bool"):
            self._stored.append((value, places))

    def _convert(self, value: ast.expr, places: list[_Place]) -> None:
        found = [self._uses(place) for place in places]
        if reason := next((r for _, r, _ in found if r), ""):
            setattr(value, SHOWS, reason)
            return
        bits = min(b for b, _, _ in found)
        number = value.operand if isinstance(value, ast.UnaryOp) and isinstance(value.op, ast.USub) else value
        made: ast.expr
        if isinstance(number, ast.Constant) and type(number.value) is int:
            if number.value.bit_length() > bits:
                setattr(value, SHOWS, f"it has more than {bits} bits")
                return
            sign = -1.0 if number is not value and number.value else 1.0
            made = ast.Constant(abs(sign) * float(number.value))
            made = ast.UnaryOp(ast.USub(), made) if sign < 0 else made
        else:
            made = ast.Call(ast.Name("float", ast.Load()), [value], [])
            setattr(made, BITS, bits)
        self.fields |= {name for _, _, names in found for name in names}
        self._made.append((value, ast.fix_missing_locations(ast.copy_location(made, value))))

    def _replace(self, old: ast.expr, new: ast.expr) -> None:
        parent = self._parents[id(old)]
        for name, held in ast.iter_fields(parent):
            if held is old:
                setattr(parent, name, new)
            elif isinstance(held, list):
                held[:] = [new if item is old else item for item in held]

    def _parameters(self, call: ast.Call, value: ast.expr) -> list[_Place]:
        """Return the float parameters or fields that an argument may fill, or [] if any other may take it."""
        given = [k for k in call.keywords if k.value is value]
        if any(isinstance(a, ast.Starred) for a in call.args) or (given and given[0].arg is None):
            return []
        at = next((i for i, a in enumerate(call.args) if a is value), -1)
        name = call.func.attr if isinstance(call.func, ast.Attribute) else called(call)
        if name in self._classes and isinstance(call.func, ast.Name):
            return self._constructed(name, at, given[0].arg if given else None)
        found: list[_Place] = []
        if isinstance(call.func, ast.Attribute) and name == "__init__":
            return []
        for function in self._functions.get(name, []):
            method = isinstance(self._parents.get(id(function)), ast.ClassDef)
            if method != isinstance(call.func, ast.Attribute):
                return []
            static = any(ast.unparse(d) == "staticmethod" for d in function.decorator_list)
            args = [*function.args.posonlyargs, *function.args.args][int(method and not static) :]
            named = [a for a in [*args, *function.args.kwonlyargs] if given and a.arg == given[0].arg]
            arg = args[at] if 0 <= at < len(args) else named[0] if named else None
            if arg is None or not _is_float(arg.annotation):
                return []
            found.append(("name", id(function), arg.arg))
        return found

    def _constructed(self, name: str, at: int, keyword: str | None) -> list[_Place]:
        """Return the parameter of `__init__`, or the field of a dataclass, that an argument of a class fills."""
        fields: list[ast.AnnAssign] = []
        classes = [name]
        while (
            base := next((b for b in map(ast.unparse, self._classes[classes[-1]].bases) if b in self._classes), "")
        ) and (base not in classes):
            classes.append(base)
        for owner in classes:
            for stmt in self._classes[owner].body:
                if isinstance(stmt, ast.FunctionDef) and stmt.name == "__init__":
                    args = [*stmt.args.posonlyargs, *stmt.args.args][1:]
                    named = [a for a in [*args, *stmt.args.kwonlyargs] if a.arg == keyword]
                    arg = args[at] if 0 <= at < len(args) else named[0] if named else None
                    return [("name", id(stmt), arg.arg)] if arg is not None and _is_float(arg.annotation) else []
        for owner in reversed(classes):
            for stmt in self._classes[owner].body:
                if isinstance(stmt, ast.AnnAssign):
                    fields = [f for f in fields if ast.unparse(f.target) != ast.unparse(stmt.target)] + [stmt]
        chosen = [f for i, f in enumerate(fields) if i == at or ast.unparse(f.target) == keyword]
        reads_by_position = any(ast.unparse(b).split(".")[-1] == "NamedTuple" for b in self._classes[name].bases)
        if not chosen or not _is_float(chosen[0].annotation) or reads_by_position:
            return []
        return [("field", 0, ast.unparse(chosen[0].target))]

    def _place(self, target: ast.expr) -> _Place:
        if isinstance(target, ast.Attribute):
            return "field", 0, target.attr
        assert isinstance(target, ast.Name)
        if isinstance(self._parents.get(id(self._parents.get(id(target)))), ast.ClassDef):
            return "field", 0, target.id
        return "name", id(self._owner(target)), target.id

    def _owner(self, name: ast.Name) -> ast.AST:
        """Return the function that binds a name, or the module."""
        scope: ast.AST = self._guesses.scope(name)
        while scope is not self._tree:
            if self._binds(scope, name.id):
                return scope
            scope = self._guesses.scope(scope)
        return self._tree

    @staticmethod
    def _binds(scope: ast.AST, name: str) -> bool:
        nodes = list(ast.walk(scope))
        if any(isinstance(n, (ast.Global, ast.Nonlocal)) and name in n.names for n in nodes):
            return False
        return any(
            (isinstance(n, ast.arg) and n.arg == name)
            or (isinstance(n, ast.Name) and n.id == name and not isinstance(n.ctx, ast.Load))
            for n in nodes
        )

    # What the uses show

    def _uses(self, start: _Place) -> tuple[int, str, set[str]]:
        """Return the most bits an int in a place may have, why it may show, and the fields it reaches."""
        if start in self._known:
            return self._known[start]
        self._bits = _DOUBLE_BITS
        self._reached = [start]
        reason = ""
        try:
            for place in self._reached:  # _check adds to it.
                self._check_place(place)
        except _DiffersError as e:
            reason = str(e)
        self._flows[start] = set(self._reached)
        self._known[start] = self._bits, reason, {name for kind, _, name in self._reached if kind == "field"}
        return self._known[start]

    def _reach(self, place: _Place) -> None:
        if place not in self._reached:
            self._reached.append(place)

    def _check_place(self, place: _Place) -> None:
        kind, scope, name = place
        if kind == "result":
            self._check_result(name)
            return
        within = self._nodes
        if kind == "name" and scope != id(self._tree):
            within = list(ast.walk(next(n for n in self._nodes if id(n) == scope)))
        for node in within:
            if isinstance(node, _MATCH_CLASSES) and kind == "field":
                raise _DiffersError("a class pattern reads its fields")
            if isinstance(node, MATCH_NAMES) and name in (getattr(node, "name", None), getattr(node, "rest", None)):
                raise _DiffersError(f"a pattern binds {name}")
            same = isinstance(node, ast.Name) and node.id == name and kind == "name"
            if same or (isinstance(node, ast.Attribute) and node.attr == name and kind == "field"):
                assert isinstance(node, ast.expr)
                parent = self._parents[id(node)]
                if isinstance(getattr(node, "ctx", None), ast.Load):
                    self._check(node)
                elif isinstance(parent, ast.AugAssign):
                    self._check_step(parent, isinstance(parent.op, ast.Div) or self._is_real(parent.value))
        if kind == "field" and (used := {"asdict", "astuple", "getattr", "vars"} & {called(n) for n in self._calls()}):
            raise _DiffersError(f"{used.pop()}() may read it")

    def _calls(self) -> list[ast.expr]:
        return [n for n in self._nodes if isinstance(n, ast.Call)]

    @staticmethod
    def _check_step(stmt: ast.AugAssign, real: bool) -> None:
        if not real:
            raise _DiffersError(f"`{ast.unparse(stmt)}` may give an int")

    def _check_result(self, name: str) -> None:
        if name.startswith("__"):
            raise _DiffersError(f"{name}() has uses that are not calls")
        is_property = any(
            ast.unparse(d).split(".")[-1] in ("property", "setter", "cached_property")
            for f in self._functions[name]
            for d in f.decorator_list
        )
        for node in self._nodes:
            read = (isinstance(node, ast.Name) and node.id == name) or (
                isinstance(node, ast.Attribute) and node.attr == name
            )
            if not read or isinstance(getattr(node, "ctx", None), ast.Store):
                continue
            assert isinstance(node, ast.expr)
            parent = self._parents[id(node)]
            if isinstance(parent, ast.Call) and parent.func is node:
                self._check(parent)
            elif is_property:
                self._check(node)
            else:
                raise _DiffersError(f"{name} is used as a value")

    def _check(self, node: ast.expr, derived: bool = False) -> None:
        """Raise _DiffersError if what holds an expression may show that it is an int.

        `derived` marks the result of a computation, whose size a limit on its operands bounds. It is not followed
        into another place, which might add to it without end.
        """
        parent = self._parents[id(node)]
        negative = derived and self._may_be_negative_zero(node)
        if isinstance(parent, ast.Compare) or (isinstance(parent, ast.UnaryOp) and isinstance(parent.op, ast.Not)):
            if isinstance(parent, ast.Compare) and any(
                isinstance(o, (ast.In, ast.NotIn, ast.Is, ast.IsNot)) for o in parent.ops
            ):
                raise _DiffersError(f"`{ast.unparse(parent)}` may differ")
            return
        if isinstance(parent, (ast.If, ast.While, ast.Assert)) and parent.test is node:
            return
        if isinstance(parent, ast.IfExp) and parent.test is node:
            return
        if isinstance(parent, (ast.BoolOp, ast.IfExp)):
            self._check_choice(parent.values if isinstance(parent, ast.BoolOp) else [parent.body, parent.orelse])
            self._check(parent, derived)
            return
        if isinstance(parent, ast.BinOp):
            self._check_computed(parent, node, negative)
            return
        if isinstance(parent, ast.UnaryOp):
            self._check(parent, True)
            return
        if negative:
            raise _DiffersError(f"`{ast.unparse(node)}` may be 0, which a float shows as -0.0")
        if isinstance(parent, ast.FormattedValue) and parent.value is node and parent.conversion == -1:
            spec = parent.format_spec
            last = spec.values[-1] if isinstance(spec, ast.JoinedStr) and spec.values else None
            if isinstance(last, ast.Constant) and str(last.value)[-1:] in tuple("fFeEgG%"):
                return
        if isinstance(parent, ast.Expr):
            return
        holder = self._parents[id(parent)] if isinstance(parent, ast.keyword) else parent
        if isinstance(holder, ast.Call) and node is not holder.func:
            self._check_argument(holder, node, derived)
            return
        if not derived and isinstance(parent, ast.Return):
            scope = self._guesses.scope(parent)
            if isinstance(scope, ast.FunctionDef) and _is_float(scope.returns):
                self._reach(("result", 0, scope.name))
                return
        if not derived and isinstance(parent, (ast.Assign, ast.AnnAssign)) and parent.value is node:
            targets = parent.targets if isinstance(parent, ast.Assign) else [parent.target]
            if all(map(_is_number, targets)):
                for target in targets:
                    self._reach(self._place(target))
                return
        if isinstance(parent, ast.AugAssign):
            self._check_step(parent, isinstance(parent.op, ast.Div) or self._is_real(parent.target))
            return
        shown = ast.unparse(parent).split("\n")[0]
        raise _DiffersError(f"`{shown}` may show the int")

    def _check_choice(self, values: list[ast.expr]) -> None:
        """Refuse a choice between values if one is an int without a limit."""
        for value in values:
            if self._size(value) is None and not self._is_real(value):
                raise _DiffersError(f"`{ast.unparse(value)}` may be too large for a float")

    def _check_computed(self, parent: ast.BinOp, node: ast.expr, negative: bool) -> None:
        other = parent.right if parent.left is node else parent.left
        if isinstance(parent.op, ast.Div) or (isinstance(parent.op, _WITH_FLOAT) and self._is_real(other)):
            if negative:
                raise _DiffersError(f"`{ast.unparse(node)}` may be 0, which a float shows as -0.0")
            return
        if (
            isinstance(parent.op, ast.Pow)
            and _constant(parent.right) is not None
            and (_constant(parent.right) or 0) < 0
        ):
            return
        size = self._size(parent)
        if size is None:
            raise _DiffersError(f"`{ast.unparse(parent)}` may give an int")
        factor, more = size
        if (_DOUBLE_BITS - more) // factor < 8:
            raise _DiffersError(f"`{ast.unparse(parent)}` may be too large for a float")
        self._bits = min(self._bits, (_DOUBLE_BITS - more) // factor)
        self._check(parent, True)

    def _check_argument(self, call: ast.Call, node: ast.expr, derived: bool) -> None:
        name = called(call)
        if self._is_math(call) or (name in ("float", "int", "bool") and name not in self._functions):
            return
        if name == "round" and len(call.args) == 1:
            return
        if name == "abs" or (name in ("min", "max") and len(call.args) > 1 and not call.keywords):
            self._check_choice(call.args)
            self._check(call, derived)
            return
        places = [] if derived else self._parameters(call, node)
        if not places:
            raise _DiffersError(f"`{ast.unparse(call)}` may show the int")
        for place in places:
            self._reach(place)

    def _is_math(self, call: ast.Call, floats: bool = False) -> bool:
        name = ast.unparse(call.func)
        allowed = _MATH if floats else _MATH | _MATH_OTHER
        if name.startswith("math."):
            return name[5:] in allowed
        imported = any(
            isinstance(n, ast.ImportFrom) and n.module == "math" and name in {a.name for a in n.names}
            for n in self._tree.body
        )
        return imported and name in allowed and name not in self._functions

    def _size(self, expr: ast.expr) -> tuple[int, int] | None:
        """Return (a, b) such that a computation of ints of k bits has at most a * k + b, or None if it has no limit."""
        if (number := _constant(expr)) is not None:
            return 0, number.bit_length()
        if isinstance(expr, ast.UnaryOp):
            return self._size(expr.operand)
        if isinstance(expr, ast.BinOp):
            left, right = self._size(expr.left), self._size(expr.right)
            if left is None or right is None:
                return None
            if isinstance(expr.op, (ast.Add, ast.Sub)):
                return max(left[0], right[0]), max(left[1], right[1]) + 1
            if isinstance(expr.op, ast.Mult):
                return left[0] + right[0], left[1] + right[1]
            power = _constant(expr.right)
            if isinstance(expr.op, ast.Pow) and power is not None and 0 < power <= 8:
                return left[0] * power, left[1] * power
            return None
        if called(expr) in ("abs", "min", "max") and isinstance(expr, ast.Call) and not expr.keywords:
            sizes = [self._size(a) for a in expr.args]
            known = [s for s in sizes if s is not None]
            return (max(s[0] for s in known), max(s[1] for s in known)) if len(known) == len(sizes) > 0 else None
        # Another float place is limited as this one is, because this use is one of its uses.
        limited = _is_number(expr) and (_is_float(self._guesses.declared(expr)) or self._place(expr) in self._reached)
        return (1, 0) if limited else None

    def _may_be_negative_zero(self, expr: ast.expr) -> bool:
        """Report whether a computation gives -0.0 with floats where it gives 0 with ints."""
        if isinstance(expr, ast.UnaryOp):
            return isinstance(expr.op, ast.USub) or self._may_be_negative_zero(expr.operand)
        if isinstance(expr, ast.BinOp):
            left, right = self._may_be_negative_zero(expr.left), self._may_be_negative_zero(expr.right)
            if isinstance(expr.op, ast.Add):
                return left and right
            if isinstance(expr.op, ast.Sub):
                return left
            if isinstance(expr.op, ast.Mult):
                positive = [s for s in (expr.left, expr.right) if (_constant(s) or 0) > 0]
                return left or right or not (positive or ast.dump(expr.left) == ast.dump(expr.right))
            return left
        if called(expr) == "abs":
            return False
        if isinstance(expr, ast.Call):
            return any(map(self._may_be_negative_zero, expr.args))
        if isinstance(expr, ast.BoolOp):
            return any(map(self._may_be_negative_zero, expr.values))
        if isinstance(expr, ast.IfExp):
            return self._may_be_negative_zero(expr.body) or self._may_be_negative_zero(expr.orelse)
        return False

    # Which expressions are floats in Python too

    def _is_real(self, expr: ast.expr) -> bool:
        """Report whether an expression is certain to be a float in Python."""
        if isinstance(expr, ast.Constant):
            return type(expr.value) is float
        if isinstance(expr, ast.UnaryOp):
            return not isinstance(expr.op, ast.Not) and self._is_real(expr.operand)
        if isinstance(expr, ast.BinOp):
            numbers = all(parts(self._guesses.of(e))[0] in ("int", "float") for e in (expr.left, expr.right))
            if isinstance(expr.op, ast.Div):
                return numbers
            return (
                isinstance(expr.op, _WITH_FLOAT) and numbers and (self._is_real(expr.left) or self._is_real(expr.right))
            )
        if isinstance(expr, ast.IfExp):
            return self._is_real(expr.body) and self._is_real(expr.orelse)
        if isinstance(expr, ast.Subscript):  # An int is refused where a container holds floats.
            held, args = parts(self._guesses.of(expr.value))
            holds = held in ("list", "List", "dict", "Dict") and bool(args) and _is_float(args[-1])
            return holds and not isinstance(expr.slice, ast.Slice)
        if isinstance(expr, ast.Call):
            name = expr.func.attr if isinstance(expr.func, ast.Attribute) else called(expr)
            made = self._functions.get(name, [])
            if made and all(_is_float(f.returns) for f in made):
                return self._unmixed(("result", 0, name))
            return called(expr) == "float" or self._is_math(expr, floats=True)
        if ast.unparse(expr) in ("math.pi", "math.e", "math.tau", "math.inf"):
            return True
        if _is_number(expr) and _is_float(self._guesses.declared(expr)) and self._unmixed(self._place(expr)):
            return True
        return isinstance(expr, ast.Name) and self._holds_floats(expr)

    def _unmixed(self, place: _Place) -> bool:
        return self._mixed is None or place not in self._mixed

    def _holds_floats(self, name: ast.Name) -> bool:
        """Report whether every value that a variable is given is certain to be a float."""
        if id(name) in self._running:
            return True
        self._running.add(id(name))
        try:
            owner = self._owner(name)
            stores = 0
            for node in ast.walk(owner):
                if isinstance(node, ast.arg) and node.arg == name.id:
                    return False
                if isinstance(node, MATCH_NAMES) or not isinstance(node, ast.Name) or node.id != name.id:
                    continue
                if isinstance(node.ctx, ast.Load) or self._owner(node) is not owner:
                    continue
                stores += 1
                if not self._stores_float(node):
                    return False
            return stores > 0
        finally:
            self._running.discard(id(name))

    def _stores_float(self, target: ast.Name) -> bool:
        parent = self._parents[id(target)]
        if isinstance(parent, ast.AugAssign):  # It stays a float.
            return isinstance(parent.op, (*_WITH_FLOAT, ast.Div))
        if isinstance(parent, (ast.Assign, ast.AnnAssign)) and parent.value is not None:
            return self._is_real(parent.value)
        if isinstance(parent, (ast.For, ast.comprehension)):
            held, args = parts(self._guesses.of(parent.iter))
            return held in ("list", "List", "set", "Set") and bool(args) and _is_float(args[0])
        return isinstance(parent, ast.AnnAssign)


_MATCH_CLASSES = tuple(getattr(ast, n) for n in ("MatchClass",) if hasattr(ast, n))


def _is_float(annotation: ast.expr | None) -> bool:
    if isinstance(annotation, ast.Constant):
        return annotation.value == "float"
    return isinstance(annotation, ast.Name) and annotation.id == "float"


def _is_number(target: ast.expr) -> bool:
    return isinstance(target, (ast.Name, ast.Attribute))


def _constant(expr: ast.expr) -> int | None:
    """Return the value of an int literal, with its sign."""
    if isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.USub):
        return None if (held := _constant(expr.operand)) is None else -held
    return expr.value if isinstance(expr, ast.Constant) and type(expr.value) is int else None
