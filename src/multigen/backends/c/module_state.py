"""Module variables that are not scalar constants, rewritten as fields of the instance `mgen_statics`.

A scalar bound once stays a C constant. Any other variable is set in the source's order when main() starts,
where Python sets it at import. `global x` then needs no C: `x` names the field in every function.
The module's other statements run there too, as does the body of `if __name__ == "__main__":`. In such a module,
a variable that no function uses is a local of the constructor of mgen_statics, which holds them all.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable, Iterator

from ...frontend.ast_analyzer import is_typevar_call
from ..errors import UnsupportedFeatureError
from .function_values import CALL, VALUE_CLASS
from .inheritance import refusal
from .named_expressions import always_run, assigned_names
from .tuple_values import called

STATICS = "mgen_statics"
STATICS_CLASS = "mgen_Statics"
GLOBAL_FIELD = "__global"
PYTHON_MAIN = "main__function"
ENUM_PREFIX = "mgen_enum_"  # enum_classes.py rewrites `class C(Enum)` as mgen_enum_C, and C.A as C__A__member.
MEMBER = "__member"

_Function = (ast.FunctionDef, ast.Lambda)
_Comprehension = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)


def literal_type(
    value: ast.expr, fold: Callable[[ast.expr], object], calls: dict[str, ast.expr | None] | None = None
) -> ast.expr | None:
    """Return the annotation that a value's literals show, or None if they show none or differ.

    `calls` gives what each function and class of the module returns.
    """
    if isinstance(value, ast.Dict):
        sides: list[list[ast.expr]] = [[k for k in value.keys if k is not None], value.values]
    elif isinstance(value, (ast.List, ast.Set)):
        sides = [value.elts]
    elif isinstance(value, ast.Tuple):
        sides = [[e] for e in value.elts]
    elif isinstance(value, (ast.Name, ast.Attribute)) and ast.unparse(value).removesuffix(GLOBAL_FIELD).endswith(
        MEMBER
    ):
        held = value.id if isinstance(value, ast.Name) else value.attr
        return ast.Name(ENUM_PREFIX + held[0] + held[1:].partition("__")[0], ast.Load())
    elif function := called(value):
        return copy.deepcopy((calls or {}).get(function))
    else:
        try:
            return ast.Name(type(fold(value)).__name__, ast.Load())
        except UnsupportedFeatureError:
            return None
    kinds: list[ast.expr] = []
    for side in sides:
        found = {ast.unparse(k) if (k := literal_type(e, fold, calls)) else "": k for e in side}
        if len(found) != 1 or (kind := next(iter(found.values()))) is None:
            return None
        kinds.append(kind)
    inner = kinds[0] if len(kinds) == 1 else ast.Tuple(kinds, ast.Load())
    return ast.Subscript(ast.Name(type(value).__name__.lower(), ast.Load()), inner, ast.Load())


def _binding(stmt: ast.stmt) -> tuple[str, ast.expr | None, ast.expr] | None:
    """Return the name, annotation and value that a statement of the module binds."""
    if isinstance(stmt, ast.AnnAssign) and isinstance(stmt.target, ast.Name) and stmt.value is not None:
        return stmt.target.id, stmt.annotation, stmt.value
    if isinstance(stmt, ast.Assign) and len(stmt.targets) == 1 and isinstance(stmt.targets[0], ast.Name):
        return stmt.targets[0].id, None, stmt.value
    return None


def _split(stmt: ast.stmt) -> list[ast.stmt]:
    """Return `A, B = 1, 2` and `A = B = 1` as two statements, and any other statement as it is."""
    if not isinstance(stmt, ast.Assign):
        return [stmt]
    names, values = stmt.targets, [stmt.value] * len(stmt.targets)
    if len(names) == 1 and isinstance(names[0], ast.Tuple) and isinstance(stmt.value, ast.Tuple):
        names, values = names[0].elts, stmt.value.elts
    if (
        len(names) < 2
        or len(values) != len(names)
        or not all(isinstance(n, ast.Name) for n in names)
        or not all(isinstance(v, ast.Constant) for v in values)
    ):
        return [stmt]
    return [ast.copy_location(ast.Assign([n], v), stmt) for n, v in zip(names, values)]


def _drop_final(stmt: ast.stmt) -> ast.stmt:
    """Return `X: Final = v` without its annotation, and `X: Final[T] = v` as `X: T = v`."""
    if not isinstance(stmt, ast.AnnAssign) or stmt.value is None:
        return stmt
    if ast.unparse(stmt.annotation).split("[")[0].split(".")[-1] != "Final":
        return stmt
    if isinstance(stmt.annotation, ast.Subscript):
        stmt.annotation = stmt.annotation.slice
        return stmt
    return ast.copy_location(ast.Assign([stmt.target], stmt.value), stmt)


def _own_nodes(func: ast.AST) -> Iterator[ast.AST]:
    """Walk a function without its lambdas, comprehensions' targets and nested functions."""
    for child in ast.iter_child_nodes(func):
        if isinstance(child, _Function):
            continue
        yield child
        if isinstance(child, ast.comprehension):
            for part in (child.iter, *child.ifs):
                yield part
                yield from _own_nodes(part)
        else:
            yield from _own_nodes(child)


def bound_names(func: ast.AST) -> set[str]:
    """Return the names a function binds in its own scope, its parameters included."""
    names = {n.id for n in _own_nodes(func) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)}
    names |= {n.name for n in _own_nodes(func) if isinstance(n, ast.ExceptHandler) and n.name}
    if isinstance(func, _Function):
        names |= {a.arg for a in ast.walk(func.args) if isinstance(a, ast.arg)}
    return names


class _Names(ast.NodeTransformer):
    """Rewrite each name that means a module variable as a field of mgen_statics."""

    def __init__(self, state: set[str]) -> None:
        self._state = state
        self._hidden: list[set[str]] = []

    def _inside(self, node: ast.AST, hidden: set[str]) -> None:
        self._hidden.append(hidden)
        self.generic_visit(node)
        self._hidden.pop()

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.stmt:
        node.args.defaults = [self.visit(d) for d in node.args.defaults]
        shared = {x for n in _own_nodes(node) if isinstance(n, ast.Global) for x in n.names}
        self._hidden.append(bound_names(node) - shared)
        node.body = [self.visit(s) for s in node.body]
        self._hidden.pop()
        return node

    def visit_ClassDef(self, node: ast.ClassDef) -> ast.stmt:
        names = {b[0] for s in node.body if (b := _binding(s)) is not None}
        names |= {s.target.id for s in node.body if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)}
        for stmt in node.body:
            if isinstance(stmt, ast.FunctionDef):
                self.visit(stmt)
            else:
                self._inside(stmt, names)
        return node

    def visit_Lambda(self, node: ast.Lambda) -> ast.expr:
        self._inside(node, {a.arg for a in node.args.args})
        return node

    def _comprehension(self, node: ast.expr) -> ast.expr:
        generators: list[ast.comprehension] = node.generators  # type: ignore[attr-defined]
        targets = {n.id for g in generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}
        first = self.visit(generators[0].iter)
        generators[0].iter = ast.Constant(None)
        self._inside(node, targets)
        generators[0].iter = first
        return node

    visit_ListComp = visit_SetComp = visit_DictComp = visit_GeneratorExp = _comprehension  # noqa: N815

    def visit_AnnAssign(self, node: ast.AnnAssign) -> ast.stmt:
        node.target = self.visit(node.target)
        node.value = self.visit(node.value) if node.value is not None else None
        return node

    def visit_Global(self, node: ast.Global) -> ast.stmt:
        return ast.copy_location(ast.Pass(), node)

    def visit_For(self, node: ast.For) -> ast.stmt:
        """Loop over a local, and copy it to the variable at the start of each step."""
        copies: list[ast.stmt] = []
        for name in ast.walk(node.target):
            if isinstance(name, ast.Name) and self._means_state(name):
                each = ast.copy_location(ast.Name(name.id + "__each", ast.Load()), name)
                target = ast.copy_location(ast.Name(name.id, ast.Store()), name)
                copies.append(ast.copy_location(ast.Assign([target], each), name))
                name.id = each.id
        node.body[:0] = copies
        self.generic_visit(node)
        return node

    def visit_With(self, node: ast.With) -> ast.stmt:
        for item in node.items:
            if item.optional_vars is not None:
                self._refuse_target(item.optional_vars, "a with statement")
        self.generic_visit(node)
        return node

    def visit_NamedExpr(self, node: ast.NamedExpr) -> ast.expr:
        node.target = self.visit(node.target)
        node.value = self.visit(node.value)
        return node

    def visit_Delete(self, node: ast.Delete) -> ast.stmt:
        for target in node.targets:
            if isinstance(target, ast.Name):
                self._refuse_target(target, "`del`")
        self.generic_visit(node)
        return node

    def _refuse_target(self, target: ast.expr, form: str) -> None:
        for name in ast.walk(target):
            if isinstance(name, ast.Name) and isinstance(name.ctx, (ast.Store, ast.Del)) and self._means_state(name):
                raise refusal(target, f"'{name.id}' is a global variable, which {form} cannot bind: use a local")

    def _means_state(self, node: ast.Name) -> bool:
        return node.id in self._state and not any(node.id in h for h in self._hidden)

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if not self._means_state(node):
            return node
        held = ast.copy_location(ast.Name(STATICS, ast.Load()), node)
        return ast.copy_location(ast.Attribute(held, node.id + GLOBAL_FIELD, node.ctx), node)


def _is_store(name: ast.Name) -> bool:
    return isinstance(name.ctx, ast.Store)


def _both(a: frozenset[str] | None, b: frozenset[str] | None) -> frozenset[str] | None:
    """Return the names bound after either of two paths; one that is None does not get there."""
    return b if a is None else a if b is None else a & b


class _Order:
    """Finds a statement of the module that uses one of `names`, or a definition, before the module binds it."""

    def __init__(self, tree: ast.Module, names: set[str]) -> None:
        self._methods: dict[str, list[ast.AST]] = {}
        self._definitions: dict[str, ast.stmt] = {}
        self._names = set(names)
        for stmt in tree.body:
            if isinstance(stmt, (ast.FunctionDef, ast.ClassDef)):
                self._definitions[stmt.name] = stmt
                self._names.add(stmt.name)
                for s in stmt.body if isinstance(stmt, ast.ClassDef) else []:
                    if isinstance(s, ast.FunctionDef):
                        self._methods.setdefault(s.name, []).append(s)
        self._tree = tree
        self._made: set[str] = set()  # The classes of the function values that may exist.
        self._run_values: set[str] = set()  # The methods that call one, in the running statement.

    def check(self) -> None:
        end = self._run(self._tree.body, frozenset())
        if end is None:
            return
        for node in _own_nodes(self._tree):
            if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store) and node.id in self._names - end:
                raise refusal(node, f"'{node.id}' may have no value after the module's statements: give it one first")

    def _run(self, stmts: list[ast.stmt], ready: frozenset[str] | None) -> frozenset[str] | None:
        """Return the names that are bound after some statements, or None if they never end."""
        for stmt in stmts:
            if ready is None:
                break
            ready = self._step(stmt, ready)
        return ready

    def _step(self, stmt: ast.stmt, ready: frozenset[str]) -> frozenset[str] | None:
        if isinstance(stmt, (ast.FunctionDef, ast.ClassDef)):
            for s in stmt.body if isinstance(stmt, ast.ClassDef) else []:
                if (inner := _binding(s)) is not None:
                    self._reach(inner[2], ready | {stmt.name}, inner[2])
            return ready | {stmt.name}
        if isinstance(stmt, ast.AugAssign) and isinstance(stmt.target, ast.Name):
            self._reach(ast.Name(stmt.target.id, ast.Load()), ready, stmt.target)
        shown = [e for e in ast.iter_child_nodes(stmt) if isinstance(e, ast.expr)]
        if isinstance(stmt, ast.With):
            shown = [e for item in stmt.items for e in (item.context_expr, item.optional_vars) if e is not None]
        for expr in shown:
            if not (isinstance(stmt, ast.AnnAssign) and expr is stmt.annotation):
                self._reach(expr, ready | assigned_names([expr]), expr)
        for expr in shown:
            named = [n.target for n in ast.walk(expr) if isinstance(n, ast.NamedExpr)]
            surely = {n.target.id for n in always_run(expr)}
            maybe = {n.id for n in ast.walk(expr) if isinstance(n, ast.Name) and _is_store(n) and n not in named}
            ready |= surely | maybe
        bound = ready
        if isinstance(stmt, (ast.Raise, ast.Break, ast.Continue)):
            return None
        if isinstance(stmt, ast.AnnAssign) and stmt.value is None:
            return ready
        if isinstance(stmt, ast.If):
            return _both(self._run(stmt.body, bound), self._run(stmt.orelse, bound))
        if isinstance(stmt, (ast.For, ast.While)):
            self._run(stmt.body, bound)
            self._run(stmt.orelse, ready)
            return ready
        if isinstance(stmt, ast.With):
            return self._run(stmt.body, bound)
        if isinstance(stmt, ast.Try):
            end = self._run(stmt.orelse, self._run(stmt.body, ready))
            for handler in stmt.handlers:
                end = _both(end, self._run(handler.body, ready))
            last = self._run(stmt.finalbody, ready)
            return None if end is None or last is None else end | last
        return bound

    def _reach(self, node: ast.AST, ready: frozenset[str], start: ast.expr) -> None:
        """Refuse a name that is not ready in what an expression runs, with the function values made so far."""
        seen: set[int] = set()
        self._run_values.clear()
        self._follow(node, ready, seen, start)
        size = -1
        while size != len(seen):
            size = len(seen)
            for held in [self._definitions[name] for name in sorted(self._made)]:
                for method in held.body if self._run_values and isinstance(held, ast.ClassDef) else []:
                    if isinstance(method, ast.FunctionDef) and method.name in self._run_values:
                        self._follow(method, ready, seen, start)

    def _follow(self, node: ast.AST, ready: frozenset[str], seen: set[int], start: ast.expr) -> None:
        """Refuse a name that is not ready in `node` or in anything it may call."""
        if id(node) in seen:
            return
        seen.add(id(node))
        used = _Used(self._names)
        used.visit(copy.deepcopy(node))
        for name in sorted(used.found):
            if name not in ready:
                raise refusal(start, f"{ast.unparse(start)} runs before the module defines '{name}'")
            held = self._definitions.get(name)
            if name.startswith(VALUE_CLASS):
                self._made.add(name)
            if isinstance(held, ast.FunctionDef):
                self._follow(held, ready, seen, start)
            for method in self._methods.get("__init__", []) if isinstance(held, ast.ClassDef) else []:
                if method in held.body:  # type: ignore[union-attr]
                    self._follow(method, ready, seen, start)
        for sub in ast.walk(node):
            if isinstance(sub, ast.Attribute) and sub.attr.startswith(CALL):
                self._run_values.add(sub.attr)
                continue
            for method in self._methods.get(sub.attr, []) if isinstance(sub, ast.Attribute) else []:
                self._follow(method, ready, seen, start)


class _Used(_Names):
    """Collects the names of the module that functions and classes use."""

    def __init__(self, names: set[str]) -> None:
        super().__init__(names)
        self.found: set[str] = set()

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if isinstance(node.ctx, ast.Load) and self._means_state(node):
            self.found.add(node.id)
        return node

    def visit_Global(self, node: ast.Global) -> ast.stmt:
        self.found |= set(node.names)
        return node

    def _refuse_target(self, target: ast.expr, form: str) -> None:
        pass


_EMPTY = {"int": "0", "float": "0.0", "bool": "False", "str": "''", "list": "[]", "dict": "{}"}


class _Typed(ast.NodeTransformer):
    """Annotates the first binding of each module variable with the type that its value shows."""

    def __init__(self, state: set[str], literal: Callable[[ast.expr], ast.expr | None], known: set[str]) -> None:
        self._state = state
        self._literal = literal
        self._typed = known

    def visit_AnnAssign(self, node: ast.AnnAssign) -> ast.stmt:
        if isinstance(node.target, ast.Name):
            self._typed.add(node.target.id)
        return node

    def visit_Assign(self, node: ast.Assign) -> ast.stmt:
        found = _binding(node)
        if found is not None and found[0] not in self._state:
            # A local. The constructor is typed before the functions and classes it calls.
            kind = self._literal(found[2]) if found[0] not in self._typed and called(found[2]) else None
            self._typed.add(found[0])
            target = ast.Name(found[0], ast.Store())
            return ast.copy_location(ast.AnnAssign(target, kind, found[2], 1), node) if kind else node
        if found is None:
            self._require(node, [n for t in node.targets for n in ([t] if isinstance(t, ast.Name) else _elements(t))])
            return node
        name, _, value = found
        kind = self._literal(value) if name not in self._typed else None
        if name not in self._typed and kind is None:
            if isinstance(value, (ast.List, ast.Dict, ast.Set, ast.Tuple, *_Comprehension)):
                raise refusal(value, f"Annotate the module variable '{name}', as in {name}: list[int] = []")
            if isinstance(value, ast.Constant):
                raise refusal(value, f"Annotate the module variable '{name}', as in {name}: int | None = None")
        self._typed.add(name)
        target = ast.Name(name, ast.Store())
        return ast.copy_location(ast.AnnAssign(target, kind, value, 1), node) if kind is not None else node

    def declared(self, stmt: ast.stmt) -> list[ast.stmt]:
        """Return a declaration of each variable that a `:=` of the statement is the first to bind."""
        made: list[ast.stmt] = []
        for node in ast.walk(stmt):
            if not isinstance(node, ast.NamedExpr) or node.target.id not in self._state - self._typed:
                continue
            name, kind = node.target.id, self._literal(node.value)
            empty = _EMPTY.get(ast.unparse(kind).split("[")[0]) if kind is not None else None
            if kind is None or empty is None:
                raise refusal(stmt, f"Annotate the module variable '{name}' before this line, as in {name}: int = 0")
            self._typed.add(name)
            value = ast.parse(empty, mode="eval").body
            made.append(ast.copy_location(ast.AnnAssign(ast.Name(name, ast.Store()), kind, value, 1), stmt))
        return made

    def visit_For(self, node: ast.For) -> ast.stmt:
        self._require(node, [node.target, *_elements(node.target)])
        self.generic_visit(node)
        return node

    def _require(self, node: ast.stmt, targets: list[ast.expr]) -> None:
        for name in targets:
            if isinstance(name, ast.Name) and name.id in self._state - self._typed:
                raise refusal(node, f"Annotate the module variable '{name.id}' before this line, as in {name.id}: int")


def _elements(target: ast.expr) -> list[ast.expr]:
    return target.elts if isinstance(target, (ast.Tuple, ast.List)) else []


def _calls_main(stmt: ast.stmt) -> bool:
    return isinstance(stmt, ast.Expr) and ast.unparse(stmt) == "main()"


def _is_statement(stmt: ast.stmt) -> bool:
    """Report whether a statement of the module does something when it runs, other than define a name."""
    if isinstance(stmt, ast.Expr):
        return not isinstance(stmt.value, ast.Constant)
    skipped = (ast.FunctionDef, ast.ClassDef, ast.AsyncFunctionDef, ast.Import, ast.ImportFrom, ast.Pass)
    return not isinstance(stmt, skipped) and _binding(stmt) is None


def place_entry(tree: ast.Module) -> None:
    """Put the body of the main guard among the module's statements, unless the guard only calls main().

    C's main() runs these statements first. It is Python's main() where that is called once, as the last of them.
    """
    from .converter import _is_main_guard

    simple = [s for s in tree.body if _is_main_guard(s) and len(s.body) == 1 and _calls_main(s.body[0])]  # type: ignore[attr-defined]
    calls = sum(isinstance(n, ast.Name) and n.id == "main" for n in ast.walk(tree))
    if not any(map(_is_statement, (s for s in tree.body if s not in simple))) and calls == len(simple) <= 1:
        return
    body = [s for stmt in tree.body for s in (stmt.body if _is_main_guard(stmt) else [stmt])]  # type: ignore[attr-defined]
    last = next((s for s in reversed(body) if _is_statement(s) or _binding(s) is not None), None)
    if last is not None and _calls_main(last) and calls == 1:
        tree.body = [s for s in body if s is not last]
        return
    for node in ast.walk(tree):
        if isinstance(node, (ast.Name, ast.FunctionDef)):
            field = "id" if isinstance(node, ast.Name) else "name"
            if getattr(node, field) == "main":
                setattr(node, field, PYTHON_MAIN)
    args = ast.arguments([], [], None, [], [], None, [])
    main = ast.FunctionDef("main", args, [ast.Pass()], [], ast.Constant(None))
    tree.body = [*body, ast.fix_missing_locations(ast.copy_location(main, last or body[-1]))]


def rewrite_state(tree: ast.Module) -> list[ast.stmt]:
    """Rewrite the module's variables in place; return the statements of the module that run when main() starts."""
    from .converter import NotConstantError, _fold_constant, _is_main_guard

    place_entry(tree)
    tree.body = [_drop_final(s) for stmt in tree.body for s in _split(stmt)]
    found = {id(s): b for s in tree.body if (b := _binding(s)) is not None and not is_typevar_call(b[2])}
    others = [s for s in tree.body if _is_statement(s) and not _is_main_guard(s)]
    for node in (n for s in others for n in ast.walk(s)):
        if isinstance(node, (ast.FunctionDef, ast.ClassDef, ast.Import, ast.ImportFrom)):
            raise refusal(node, "a definition or import inside a statement of the module is not supported")
    names = [
        n.id
        for s in tree.body
        if s in others or id(s) in found
        for n in _own_nodes(ast.Module([s], []))
        if isinstance(n, ast.Name) and _is_store(n)
    ]
    shared = {x for n in ast.walk(tree) if isinstance(n, ast.Global) for x in n.names}
    if not names and not shared and not others:
        return []
    for node in ast.walk(tree):
        if isinstance(node, ast.Global) and (missing := [x for x in node.names if x not in names]):
            raise refusal(node, f"global {missing[0]}: give '{missing[0]}' a value at the module's top level")
    known: dict[str, object] = {}
    state: set[str] = set(names)
    reported: set[str] = set()
    for name, kind, value in found.values():
        scalar = kind is None or ast.unparse(kind) in ("int", "float", "bool", "str")
        if scalar and names.count(name) == 1 and name not in shared:
            try:
                known[name] = _fold_constant(value, known)
            except NotConstantError:
                continue
            except UnsupportedFeatureError:  # The converter reports it.
                reported.add(name)
            state.discard(name)
    if others:
        used = _Used(state)
        for stmt in tree.body:
            if isinstance(stmt, (ast.FunctionDef, ast.ClassDef)):
                used.visit(copy.deepcopy(stmt))
        state &= used.found | {"self"}
    _Order(tree, state | known.keys() | reported).check()
    if not state and not others:
        return []
    calls: dict[str, ast.expr | None] = {s.name: s.returns for s in tree.body if isinstance(s, ast.FunctionDef)}
    calls |= {s.name: ast.Name(s.name, ast.Load()) for s in tree.body if isinstance(s, ast.ClassDef)}
    typed = _Typed(state, lambda v: literal_type(v, lambda e: _fold_constant(e, known), calls), set())
    rewriter = _Names(state)
    made: list[ast.stmt] = []
    body: list[ast.stmt] = []
    for stmt in tree.body:
        runs = stmt in others or (id(stmt) in found and found[id(stmt)][0] not in known.keys() | reported)
        first = [rewriter.visit(s) for s in typed.declared(stmt)] if runs else []
        body += [*first, rewriter.visit(typed.visit(stmt) if runs else stmt)]
        if runs:
            made += body[-1 - len(first) :]
    tree.body = body
    ast.fix_missing_locations(tree)
    return made


class _ToSelf(ast.NodeTransformer):
    def visit_Name(self, node: ast.Name) -> ast.expr:
        return ast.copy_location(ast.Name("self", node.ctx), node) if node.id == STATICS else node


def place_statics(tree: ast.Module, state: list[ast.stmt]) -> None:
    """Move the statements that set module variables and class attributes to the constructor of mgen_statics."""
    held = {id(s) for s in state}
    body = [s for s in tree.body if id(s) not in held]
    args = ast.arguments([], [ast.arg("self")], None, [], [], None, [])
    init = ast.FunctionDef("__init__", args, [_ToSelf().visit(s) for s in state], [], ast.Constant(None))
    # First, as the constructors of the other classes may take their field types from it.
    made = ast.ClassDef(STATICS_CLASS, [], [], [init], [])
    first = next((i for i, s in enumerate(body) if isinstance(s, (ast.ClassDef, ast.FunctionDef))), len(body))
    body.insert(first, ast.fix_missing_locations(ast.copy_location(made, state[0])))
    tree.body = body
