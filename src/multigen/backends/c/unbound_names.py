"""Reads of a variable that may have no value yet, which Python answers with UnboundLocalError or NameError.

A pass over each function finds the variables that are bound on every path to a read. Any other variable gets a flag,
`mgen_has_x`, which each binding sets and `mgen_bound(...)` tests before the read. A read that no binding can reach is
refused: it always raises, and is mostly a missing `global`.

The test is a statement before the one that reads the variable, unless a call runs first or the read is conditional.
It is then part of the expression.
"""

from __future__ import annotations

import ast
import copy
from dataclasses import dataclass, field
from typing import Any, Union

from .inheritance import refusal
from .tuple_values import called
from .type_guesses import bound_texts

BOUND = "mgen_bound"  # mgen_bound(flag, name, kind): True, or raises.
RAN = "mgen_ran"  # mgen_ran(x): True, after it evaluates x.
_FLAG = "mgen_has_"
_LOCAL, _FREE, _MODULE = range(3)
_PURE = {"len", "bool", "abs", "sum", "range", "enumerate", "zip", "list", "set", "tuple", "isinstance", "any", "all"}
_RAISING = (ast.Div, ast.FloorDiv, ast.Mod, ast.Pow)
_Comprehension = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
_Function = Union[ast.FunctionDef, ast.Lambda]
_Key = tuple[int, str]  # The scope that binds a variable, and its name.
_Names = frozenset[str]


@dataclass
class _Scope:
    node: Any
    parent: _Scope | None
    binds: set[str] = field(default_factory=set)
    shared: set[str] = field(default_factory=set)  # nonlocal and global.
    functions: dict[str, _Scope] = field(default_factory=dict)
    children: list[_Scope] = field(default_factory=list)
    reads: set[str] = field(default_factory=set)
    needs: set[_Key] = field(default_factory=set)  # The outer variables that a call of it may read.


@dataclass
class _Loop:
    breaks: list[_Names] = field(default_factory=list)
    continues: list[_Names] = field(default_factory=list)


def _both(a: _Names | None, b: _Names | None) -> _Names | None:
    """Return the names bound after either of two paths; one that is None does not get there."""
    return b if a is None else a if b is None else a & b


def _targets(node: ast.AST) -> set[str]:
    """Return the names that the targets of a comprehension bind."""
    return {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}  # type: ignore[attr-defined]


def _stores(node: ast.AST) -> set[str]:
    """Return the names that a node binds in its own scope."""
    found: set[str] = set()
    if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
        return {node.name}
    if isinstance(node, ast.Lambda):
        return found
    hidden = _targets(node) if isinstance(node, _Comprehension) else set()
    if isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
        return {node.id}
    if isinstance(node, ast.AnnAssign) and node.value is None:
        return found
    found |= set(filter(None, bound_texts(node)))
    for child in ast.iter_child_nodes(node):
        inner = _stores(child)
        # `:=` binds in the function around a comprehension, its targets do not.
        found |= inner if isinstance(child, ast.expr) and not isinstance(node, _Comprehension) else inner - hidden
    return found


def _surely_runs(iterable: ast.expr) -> bool:
    """Report whether a loop over an expression runs at least once."""
    if isinstance(iterable, (ast.List, ast.Tuple, ast.Set)):
        return any(not isinstance(e, ast.Starred) for e in iterable.elts)
    if called(iterable) == "range" and isinstance(iterable, ast.Call):
        ends = [a.value for a in iterable.args if isinstance(a, ast.Constant) and isinstance(a.value, int)]
        return len(ends) == len(iterable.args) and 0 not in ends[2:] and bool(range(*ends))
    return isinstance(iterable, ast.Constant) and bool(iterable.value)


class UnboundNames:
    """Finds the reads of a module that may come before a binding, and adds the tests."""

    def __init__(self, tree: ast.Module) -> None:
        self._flagged: dict[_Key, _Scope] = {}
        self._suspects: set[_Key] = set()  # Variables that an inner function may read too early.
        self._tests: dict[int, list[ast.stmt]] = {}  # The tests before each statement.
        self._wrapped: dict[int, ast.expr] = {}  # What replaces an expression.
        self._ending = {n.name for n in ast.walk(tree) if isinstance(n, ast.FunctionDef) and _never_returns(n)}
        self._root = self._collect(tree, None)
        used = {name for scope in self._all(self._root) if scope is not self._root for name in scope.reads}
        self._skipped = used | {
            n for s in tree.body if isinstance(s, (ast.FunctionDef, ast.ClassDef)) for n in [s.name]
        }
        self._close()
        for scope in self._all(self._root):
            self._check(scope)
        if self._tests or self._wrapped:
            for scope in self._all(self._root):
                flags = sorted(name for key, name in self._flagged if key == id(scope))
                self._mark(scope)
                if flags:
                    self._declare(scope, flags)

    # Scopes

    def _collect(self, node: Any, parent: _Scope | None) -> _Scope:
        scope = _Scope(node, parent)
        if parent is not None:
            args = node.args
            every = [*args.posonlyargs, *args.args, *args.kwonlyargs, args.vararg, args.kwarg]
            scope.binds |= {a.arg for a in every if a is not None}
        body = [node.body] if isinstance(node, ast.Lambda) else node.body
        for part in body:
            self._gather(scope, part, frozenset())
        # `except ... as e` unbinds e, and the backend checks its reads.
        caught = {n.name for part in body for n in ast.walk(part) if isinstance(n, ast.ExceptHandler) and n.name}
        scope.shared |= {f"except {name}" for name in caught}
        return scope

    def _gather(self, scope: _Scope, node: ast.AST, hidden: _Names) -> None:
        if isinstance(node, (ast.FunctionDef, ast.Lambda)):
            for default in node.args.defaults:
                self._gather(scope, default, hidden)
            inner = self._collect(node, scope)
            inner.reads -= hidden
            scope.children.append(inner)
            if isinstance(node, ast.FunctionDef):
                scope.binds.add(node.name)
                scope.functions[node.name] = inner
            return
        if isinstance(node, ast.ClassDef):
            for stmt in node.body:
                if isinstance(stmt, ast.FunctionDef):
                    scope.children.append(self._collect(stmt, scope))
            return
        if isinstance(node, (ast.Global, ast.Nonlocal)):
            scope.shared |= set(node.names)
        elif isinstance(node, ast.Name) and node.id not in hidden:
            (scope.binds if isinstance(node.ctx, ast.Store) else scope.reads).add(node.id)
        if isinstance(node, _Comprehension):
            hidden |= _targets(node)
        scope.binds |= set(filter(None, bound_texts(node)))
        for name, value in ast.iter_fields(node):
            for child in (value if isinstance(value, list) else [value]) if name != "annotation" else []:
                if isinstance(child, ast.AST):
                    self._gather(scope, child, hidden)

    def _all(self, scope: _Scope) -> list[_Scope]:
        return [scope, *(s for child in scope.children for s in self._all(child))]

    def _owner(self, scope: _Scope | None, name: str) -> _Scope | None:
        while scope is not None:
            if name in scope.binds and name not in scope.shared:
                return scope
            scope = scope.parent
        return None

    def _close(self) -> None:
        """Find which variables of the functions around it a call of each inner function may read."""
        inner = [s for s in self._all(self._root) if s.parent is not None and s.parent is not self._root]
        for scope in inner:
            for name in scope.reads:
                owner = self._owner(scope, name)
                if owner is not None and owner is not self._root:
                    scope.needs.add((id(owner), name))
        changed = True
        while changed:
            changed = False
            for scope in inner:
                more = {need for child in scope.children for need in child.needs}
                for name in scope.reads:
                    owner = self._owner(scope, name)
                    if owner is not None and name in owner.functions:
                        more |= owner.functions[name].needs
                more = {need for need in more if need[0] != id(scope)}
                changed |= bool(more - scope.needs)
                scope.needs |= more

    # The flow of one function

    def _check(self, scope: _Scope) -> None:
        self._scope = scope
        self._loops: list[_Loop] = []
        self._tracked = {n for n in scope.binds - scope.shared if f"except {n}" not in scope.shared}
        if scope is self._root:
            self._tracked -= self._skipped
        ready = set()
        if scope.parent is not None:
            args = scope.node.args
            every = [*args.posonlyargs, *args.args, *args.kwonlyargs, args.vararg, args.kwarg]
            ready = {a.arg for a in every if a is not None}
            outer = {(o, n) for o, n in self._suspects if n in scope.reads}
            self._tracked |= {n for o, n in outer if (own := self._owner(scope, n)) is not None and id(own) == o}
        # An inner function may bind a variable that it declares nonlocal.
        self._maybe = ready.union(*(inner.shared for inner in self._all(scope)[1:]))
        self._effects = False
        self._statement: ast.stmt | None = None
        if isinstance(scope.node, ast.Lambda):
            self._read(scope.node.body, frozenset(ready), True)
        else:
            self._run(scope.node.body, frozenset(ready))

    def _run(self, stmts: list[ast.stmt], ready: _Names | None) -> _Names | None:
        for stmt in stmts:
            if ready is None:
                break
            ready = self._step(stmt, ready)
        return ready

    def _bind(self, node: ast.AST) -> _Names:
        found = frozenset(_stores(node))
        self._maybe |= found
        return found

    def _step(self, stmt: ast.stmt, ready: _Names) -> _Names | None:
        self._statement, self._effects = stmt, False
        if isinstance(stmt, ast.FunctionDef):
            for default in [*stmt.args.defaults, *stmt.decorator_list]:
                ready = self._read(default, ready, False)
            return ready | self._bind(stmt)
        if isinstance(stmt, (ast.ClassDef, ast.Global, ast.Nonlocal, ast.Import, ast.ImportFrom, ast.Pass)):
            return ready
        if isinstance(stmt, (ast.Break, ast.Continue)):
            if self._loops:
                (self._loops[-1].breaks if isinstance(stmt, ast.Break) else self._loops[-1].continues).append(ready)
            return None
        if isinstance(stmt, (ast.Return, ast.Raise)):
            for child in ast.iter_child_nodes(stmt):
                ready = self._read(child, ready, False)
            return None
        if isinstance(stmt, ast.If):
            yes, no = self._test(stmt.test, ready, False)
            return _both(self._run(stmt.body, yes), self._run(stmt.orelse, no))
        if isinstance(stmt, (ast.For, ast.While)):
            return self._loop(stmt, ready)
        if isinstance(stmt, ast.With):
            for item in stmt.items:
                ready = self._read(item.context_expr, ready, False)
                ready |= self._bind(item.optional_vars) if item.optional_vars is not None else frozenset()
            return self._run(stmt.body, ready)
        if isinstance(stmt, ast.Try):
            return self._try(stmt, ready)
        if type(stmt).__name__ == "Match":
            return self._match(stmt, ready)
        if isinstance(stmt, (ast.Assign, ast.AugAssign, ast.AnnAssign)):
            targets = stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]
            if isinstance(stmt, ast.AugAssign) and isinstance(stmt.target, ast.Name):
                ready = self._name(stmt.target, ready, False)
            elif isinstance(stmt, ast.AugAssign):
                ready = self._read(stmt.target, ready, False)
            if stmt.value is not None:
                ready = self._read(stmt.value, ready, False)
            for target in targets if stmt.value is not None else []:
                ready = self._read(target, ready, False) | self._bind(target)
            return ready
        if isinstance(stmt, ast.Assert):
            yes, _ = self._test(stmt.test, ready, False)
            if stmt.msg is not None:
                self._read(stmt.msg, ready, True)
            return None if isinstance(stmt.test, ast.Constant) and not stmt.test.value else yes
        for child in ast.iter_child_nodes(stmt):
            ready = self._read(child, ready, False)
        ends = isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Call) and ast.unparse(stmt.value.func)
        return None if ends and ends in {"sys.exit", "exit", "quit", *self._ending} else ready

    def _loop(self, stmt: Any, ready: _Names) -> _Names | None:
        loop = _Loop()
        self._maybe |= _stores(stmt)  # An earlier pass of the loop may bind a name.
        if isinstance(stmt, ast.For):
            ready = self._read(stmt.iter, ready, False)
            body, after, once = ready | self._bind(stmt.target), ready, _surely_runs(stmt.iter)
            ready = self._read(stmt.target, ready, True)
        else:
            body, after = self._test(stmt.test, ready, False)
            once = isinstance(stmt.test, ast.Constant) and bool(stmt.test.value)
        self._loops.append(loop)
        end = self._run(stmt.body, body)
        self._loops.pop()
        for state in loop.continues:
            end = _both(end, state)
        last: _Names | None = after
        if once:
            last = None if isinstance(stmt, ast.While) else end
        last = self._run(stmt.orelse, last)
        for state in loop.breaks:
            last = _both(last, state)
        return last

    def _try(self, stmt: ast.Try, ready: _Names) -> _Names | None:
        end = self._run(stmt.orelse, self._run(stmt.body, ready))
        for handler in stmt.handlers:
            self._bind(handler)
            end = _both(end, self._run(handler.body, ready))
        last = self._run(stmt.finalbody, ready)
        return None if end is None or last is None else end | last

    def _match(self, stmt: Any, ready: _Names) -> _Names | None:
        ready = self._read(stmt.subject, ready, False)
        end: _Names | None = None
        whole = False
        for case in stmt.cases:
            bound = ready | self._bind(case.pattern)
            self._statement = None
            yes, _ = self._test(case.guard, bound, True) if case.guard is not None else (bound, bound)
            end = _both(end, self._run(case.body, yes))
            if type(case.pattern).__name__ == "MatchAs" and case.pattern.pattern is None:
                ready = bound  # It binds before its guard runs.
                whole |= case.guard is None
        return end if whole else _both(end, ready)

    # Expressions, in the order in which Python evaluates them

    def _test(self, expr: ast.expr, ready: _Names, conditional: bool) -> tuple[_Names, _Names]:
        """Return the names bound where an expression is true, and where it is false."""
        if isinstance(expr, ast.UnaryOp) and isinstance(expr.op, ast.Not):
            yes, no = self._test(expr.operand, ready, conditional)
            return no, yes
        if isinstance(expr, ast.BoolOp):
            stop: _Names | None = None  # Where an operand ends the evaluation.
            on = ready
            for at, value in enumerate(expr.values):
                yes, no = self._test(value, on, conditional or at > 0)
                on, off = (yes, no) if isinstance(expr.op, ast.And) else (no, yes)
                stop = _both(stop, off)
            stop = stop if stop is not None else on
            return (on, stop) if isinstance(expr.op, ast.And) else (stop, on)
        after = self._read(expr, ready, conditional)
        if called(expr) == "any" and isinstance(expr, ast.Call) and isinstance(expr.args[0], ast.GeneratorExp):
            made = expr.args[0]
            named = {n.target.id for part in (made.elt, *made.generators[0].ifs) for n in _always_named(part)}
            return after | named, after
        return after, after

    def _read(self, node: ast.AST, ready: _Names, conditional: bool) -> _Names:
        if isinstance(node, ast.Name):
            return self._name(node, ready, conditional) if isinstance(node.ctx, ast.Load) else ready
        if isinstance(node, ast.Lambda):
            for default in node.args.defaults:
                ready = self._read(default, ready, conditional)
            inner = next((c for c in self._scope.children if c.node is node), None)
            self._suspect(inner, ready)
            return ready
        if isinstance(node, ast.BoolOp):
            yes, no = self._test(node, ready, conditional)
            return yes & no
        if isinstance(node, ast.IfExp):
            yes, no = self._test(node.test, ready, conditional)
            return self._read(node.body, yes, True) & self._read(node.orelse, no, True)
        if isinstance(node, ast.NamedExpr):
            ready = self._read(node.value, ready, conditional)
            self._maybe.add(node.target.id)
            self._effects = True  # A test before the statement would not see this binding.
            return ready | {node.target.id}
        if isinstance(node, ast.Compare):
            ready = self._read(node.left, ready, conditional)
            ready = after = self._read(node.comparators[0], ready, conditional)
            for side in node.comparators[1:]:
                after = self._read(side, after, True)
            return ready
        if isinstance(node, _Comprehension):
            return self._comprehension(node, ready, conditional)
        if isinstance(node, ast.Dict):
            for key, value in zip(node.keys, node.values):
                ready = self._read(key, ready, conditional) if key is not None else ready
                ready = self._read(value, ready, conditional)
            return ready
        for child in ast.iter_child_nodes(node):
            ready = self._read(child, ready, conditional)
        # What prints, raises or binds comes before the test of a name to its right.
        self._effects |= (
            isinstance(node, ast.Subscript)
            or (isinstance(node, ast.BinOp) and isinstance(node.op, _RAISING))
            or (isinstance(node, ast.Call) and not (isinstance(node.func, ast.Name) and node.func.id in _PURE))
        )
        return ready

    def _comprehension(self, node: Any, ready: _Names, conditional: bool) -> _Names:
        ready = self._read(node.generators[0].iter, ready, conditional)
        hidden = frozenset(_targets(node))
        inner = ready | hidden
        self._maybe |= _stores(node)
        maybe, self._maybe = self._maybe, self._maybe | hidden
        for at, generator in enumerate(node.generators):
            inner = self._read(generator.iter, inner, True) if at else inner
            for test in generator.ifs:
                inner, _ = self._test(test, inner, True)
        for part in (node.key, node.value) if isinstance(node, ast.DictComp) else (node.elt,):
            inner = self._read(part, inner, True)
        self._maybe = maybe
        return ready

    def _suspect(self, inner: _Scope | None, ready: _Names) -> None:
        """Note the variables that an inner function may read, now or later, and that may have no value now."""
        for owner, name in inner.needs if inner is not None else ():
            if owner == id(self._scope) and name in self._tracked and name not in ready:
                self._suspects.add((owner, name))

    def _name(self, node: ast.Name, ready: _Names, conditional: bool) -> _Names:
        name = node.id
        owner = self._owner(self._scope, name)
        if name not in self._tracked or name in ready:
            if owner is not None and name in owner.functions:
                self._suspect(owner.functions[name], ready)
            return ready
        assert owner is not None
        inner = owner is not self._scope
        if name not in self._maybe and not inner and name not in owner.functions:
            text = f"'{name}' has no value here"
            of_module = {n.id for n in self._own(self._root.node) if isinstance(n, ast.Name)}
            if owner is not self._root and name in of_module:
                text += f": the function binds it later, so it is not the module's '{name}'; declare `global {name}`"
            elif self._only_augmented(name):
                return ready  # The converter refuses `x += 1` for a variable that nothing declares.
            raise refusal(node, text)
        self._flagged[id(owner), name] = owner
        kind = _MODULE if owner is self._root else _FREE if inner else _LOCAL
        flag = ast.Name(_FLAG + name, ast.Load())
        test = ast.Call(ast.Name(BOUND, ast.Load()), [flag, ast.Constant(name), ast.Constant(kind)], [])
        if conditional or self._effects or self._statement is None:
            self._wrapped[id(node)] = ast.IfExp(test, node, copy.copy(node))
            self._effects = True
        else:
            self._tests.setdefault(id(self._statement), []).append(ast.Expr(test))
        ready |= {name}
        if name in owner.functions:
            self._suspect(owner.functions[name], ready)
        return ready

    def _only_augmented(self, name: str) -> bool:
        nodes = list(ast.walk(self._scope.node))
        stores = {id(n) for n in nodes if isinstance(n, ast.Name) and n.id == name and isinstance(n.ctx, ast.Store)}
        return stores == {id(n.target) for n in nodes if isinstance(n, ast.AugAssign) and id(n.target) in stores}

    @staticmethod
    def _own(module: ast.Module) -> list[ast.AST]:
        """Return the nodes of a module's statements, without its functions and classes."""
        return [n for s in module.body if not isinstance(s, (ast.FunctionDef, ast.ClassDef)) for n in ast.walk(s)]

    # Rewriting

    def _declare(self, scope: _Scope, flags: list[str]) -> None:
        body = scope.node.body
        at = 1 if isinstance(body[0], ast.Expr) and isinstance(body[0].value, ast.Constant) else 0
        while at < len(body) and isinstance(body[at], (ast.Import, ast.ImportFrom, ast.Global)):
            at += 1
        made = [_set(name, False) for name in flags]
        body[at:at] = [_placed(s, body[min(at, len(body) - 1)]) for s in made]

    def _mark(self, scope: _Scope) -> None:
        if isinstance(scope.node, ast.Lambda):
            scope.node.body = _Wrap(self._wrapped, set()).visit(scope.node.body)
            return
        flags = {
            name
            for name in scope.binds | scope.shared
            if (owner := self._owner(scope, name)) is not None and (id(owner), name) in self._flagged
        }
        scope.node.body = self._block(scope.node.body, flags)
        if outer := sorted(flags & scope.shared):
            made = ast.Nonlocal([_FLAG + name for name in outer])
            scope.node.body.insert(0, _placed(made, scope.node.body[0]))

    def _block(self, stmts: list[ast.stmt], flags: set[str]) -> list[ast.stmt]:
        made: list[ast.stmt] = []
        for stmt in stmts:
            made += [_placed(t, stmt) for t in self._tests.get(id(stmt), [])]
            if isinstance(stmt, (ast.FunctionDef, ast.ClassDef)):
                made += [stmt, *(_placed(_set(n, True), stmt) for n in _stores(stmt) & flags)]
                continue
            compound = [name for name in ("body", "orelse", "finalbody") if isinstance(getattr(stmt, name, None), list)]
            for name in compound:
                setattr(stmt, name, self._block(getattr(stmt, name), flags))
            for handler in getattr(stmt, "handlers", []):
                handler.body = self._block(handler.body, flags)
            for case in getattr(stmt, "cases", []):
                case.body = self._block(case.body, flags)
                captured = _stores(case.pattern) & flags
                if case.guard is None:
                    self._prepend(case.body, captured, stmt)
                elif captured:  # A capture stays bound where the guard is false.
                    done = [
                        ast.NamedExpr(ast.Name(_FLAG + n, ast.Store()), ast.Constant(True)) for n in sorted(captured)
                    ]
                    case.guard = _placed(ast.BoolOp(ast.And(), [*done, case.guard]), case.guard)
            shown = [c for c in ast.iter_child_nodes(stmt) if isinstance(c, (ast.expr, ast.withitem))]
            named = {n.target.id for c in shown for n in ast.walk(c) if isinstance(n, ast.NamedExpr)}
            bound = {n for c in shown for n in _stores(c)} & flags - named
            if isinstance(stmt, (ast.For, ast.With)):
                self._prepend(stmt.body, bound, stmt)
            made.append(_Wrap(self._wrapped, flags).statement(stmt))
            if not compound and not (isinstance(stmt, ast.AnnAssign) and stmt.value is None):
                made += [_placed(_set(name, True), stmt) for name in sorted(bound)]
        return made

    @staticmethod
    def _prepend(body: list[ast.stmt], names: set[str], at: ast.stmt) -> None:
        body[:0] = [_placed(_set(name, True), at) for name in sorted(names)]


class _Wrap(ast.NodeTransformer):
    """Puts the tests that are part of an expression in place."""

    def __init__(self, wrapped: dict[int, ast.expr], flags: set[str]) -> None:
        self._wrapped = wrapped
        self._flags = flags

    def statement(self, stmt: ast.stmt) -> ast.stmt:
        for name, value in ast.iter_fields(stmt):
            if isinstance(value, ast.expr):
                setattr(stmt, name, self.visit(value))
            elif isinstance(value, list) and value and isinstance(value[0], (ast.expr, ast.withitem)):
                setattr(stmt, name, [self.visit(v) for v in value])
        for case in getattr(stmt, "cases", []):
            case.guard = self.visit(case.guard) if case.guard is not None else None
        return stmt

    def visit_Lambda(self, node: ast.Lambda) -> ast.expr:
        return node  # A scope of its own.

    def visit_Name(self, node: ast.Name) -> ast.expr:
        made = self._wrapped.get(id(node))
        return _placed(made, node) if made is not None else node

    def visit_NamedExpr(self, node: ast.NamedExpr) -> ast.expr:
        """Set the flag of a name between its binding and its use."""
        node.value = self.visit(node.value)
        name = node.target.id
        if name not in self._flags:
            return node
        done = ast.NamedExpr(ast.Name(_FLAG + name, ast.Store()), ast.Constant(True))
        both = ast.BoolOp(ast.And(), [ast.Call(ast.Name(RAN, ast.Load()), [node], []), done])
        return _placed(ast.IfExp(both, ast.Name(name, ast.Load()), ast.Name(name, ast.Load())), node)  # type: ignore[no-any-return]

    def visit_BoolOp(self, node: ast.BoolOp) -> ast.expr:
        """Test the name that a comparison starts with before it: `x is not None and ...` still narrows x."""
        values: list[ast.expr] = []
        for value in node.values:
            tests: list[ast.expr] = []
            compared = value.operand if isinstance(value, ast.UnaryOp) else value
            first = compared.left if isinstance(compared, ast.Compare) else compared
            if first is not value and isinstance(made := self._wrapped.get(id(first)), ast.IfExp):
                tests.append(_placed(made.test, first))
                del self._wrapped[id(first)]
            value = self.visit(value)
            if not tests:
                values.append(value)
            elif isinstance(node.op, ast.And):
                values += [*tests, value]
            else:
                values.append(ast.copy_location(ast.BoolOp(ast.And(), [*tests, value]), node))
        node.values = values
        return node


def _always_named(node: ast.AST) -> list[ast.NamedExpr]:
    from .named_expressions import always_run

    return list(always_run(node))


def _never_returns(node: ast.FunctionDef) -> bool:
    return node.returns is not None and ast.unparse(node.returns).split(".")[-1] in ("NoReturn", "Never")


def _set(name: str, value: bool) -> ast.stmt:
    return ast.Assign([ast.Name(_FLAG + name, ast.Store())], ast.Constant(value))


def _placed(made: Any, at: ast.AST) -> Any:
    return ast.fix_missing_locations(ast.copy_location(made, at))
