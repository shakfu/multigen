"""Exception classes of a module: each gets an error code, so a handler tests for the codes of its class and subclasses.

A class that adds nothing to its base is only a code. If any class of a family has a body, the whole family stays:
the exception is then an instance, the runtime keeps it while it is handled, and `e.field` reads it. Its text is a
field that `super().__init__(text)` sets.
"""

from __future__ import annotations

import ast

from .call_arguments import positional_names
from .inheritance import refusal
from .tuple_values import called

BUILTIN = frozenset(
    {
        "AssertionError",
        "Exception",
        "ValueError",
        "TypeError",
        "RuntimeError",
        "RecursionError",
        "NotImplementedError",
        "IndexError",
        "KeyError",
        "ZeroDivisionError",
        "EOFError",
        "NameError",
        "UnboundLocalError",
        "OSError",
        "FileNotFoundError",
        "PermissionError",
    }
)
EXIT = "SystemExit"
FIRST_CODE = 100  # MGEN_ERROR_USER
TEXT_FIELD = "mgen_text"
RAISE = "mgen_raise_"
CAUGHT = "mgen_caught_"


def _adds_nothing(node: ast.ClassDef) -> bool:
    return all(
        isinstance(s, ast.Pass) or (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant)) for s in node.body
    )


def _copied(new: ast.AST, old: ast.AST) -> ast.AST:
    return ast.fix_missing_locations(ast.copy_location(new, old))


class ExceptionClasses:
    """The exception classes of a module, and the rewrites that make them instances where they hold anything."""

    def __init__(self, tree: ast.Module) -> None:
        self.base: dict[str, str] = {}
        self.instances: set[str] = set()  # Those that are classes in C.
        nodes: dict[str, ast.ClassDef] = {}
        for stmt in tree.body:
            if not isinstance(stmt, ast.ClassDef):
                continue
            bases = [ast.unparse(b) for b in stmt.bases]
            if not any(b in self.base or b in BUILTIN for b in bases):
                continue
            if len(bases) > 1 or stmt.decorator_list:
                raise refusal(stmt, f"The exception class '{stmt.name}' has more than one base, or a decorator")
            self.base[stmt.name] = bases[0]
            nodes[stmt.name] = stmt
        self.codes = {name: FIRST_CODE + i for i, name in enumerate(self.base)}
        full = {self.root(name) for name, node in nodes.items() if not _adds_nothing(node)}
        self.instances = {name for name in nodes if self.root(name) in full}
        self._plain_text: set[str] = set()  # Classes whose constructor only takes the text.
        for name in nodes:
            if name in self.instances:
                self._as_class(name, nodes[name])
        tree.body = [
            s for s in tree.body if not (isinstance(s, ast.ClassDef) and s.name in self.codes.keys() - self.instances)
        ]
        _Uses(self).visit(tree)

    def root(self, name: str) -> str:
        """Return the class of the module that `name` goes back to."""
        while self.base[name] in self.base:
            name = self.base[name]
        return name

    def line(self, name: str) -> list[str]:
        """Return an exception class and its bases, nearest first, built-in ones included."""
        line = [name]
        while line[-1] in self.base:
            line.append(self.base[line[-1]])
        return line

    def caught_by(self, name: str) -> list[str]:
        """Return the module's classes that a handler for `name` catches."""
        return [c for c in self.base if name in self.line(c)]

    def builtin(self, name: str) -> str:
        """Return the built-in exception that a class goes back to."""
        return self.line(name)[-1]

    def _as_class(self, name: str, node: ast.ClassDef) -> None:
        """Make a class ordinary: the first of its family has no base, and its constructor keeps the text."""
        if self.builtin(name) == "KeyError":
            raise refusal(node, f"'{name}' adds members to a KeyError, whose text is a repr; inherit from Exception")
        init = next((s for s in node.body if isinstance(s, ast.FunctionDef) and s.name == "__init__"), None)
        top = self.base[name] in BUILTIN
        if init is None and not top:
            if self.base[name] in self._plain_text:
                self._plain_text.add(name)
            return
        if not top:
            return
        above = self.base[name]
        node.bases = []
        if init is None:
            made = ast.parse(
                f"def __init__(self, mgen_message: str = '') -> None:\n    self.{TEXT_FIELD}: str = mgen_message"
            )
            node.body.append(_copied(made.body[0], node))  # type: ignore[arg-type]
            for sub in ast.walk(node.body[-1]):
                ast.copy_location(sub, node)
            self._plain_text.add(name)
            return
        calls = [s for s in ast.walk(init) if isinstance(s, ast.Expr) and self._is_base_init(s.value, above)]
        if any(isinstance(n, ast.Call) and self._is_base_init(n, above) for n in ast.walk(init)) and len(calls) != 1:
            raise refusal(init, f"__init__ of '{name}' may call super().__init__() once")
        if calls:
            call = calls[0].value
            assert isinstance(call, ast.Call)
            given = call.args[1:] if ast.unparse(call.func) == f"{above}.__init__" else call.args
            if len(given) > 1 or call.keywords:
                raise refusal(call, f"{ast.unparse(call)}: an exception takes one argument here")
            store = self._store(given[0] if given else ast.Constant(""), call)
            for block in (n for n in ast.walk(init) if hasattr(n, "body") and isinstance(n.body, list)):
                for field in ("body", "orelse"):
                    lines = getattr(block, field, None) or []
                    if calls[0] in lines:
                        lines[lines.index(calls[0])] = store
            if store not in init.body:
                raise refusal(init, f"__init__ of '{name}' does not call super().__init__() unconditionally")
            return
        if getattr(init.args, "collects", False):
            raise refusal(init, f"The text of '{name}' depends on `*`: call super().__init__(text)")
        params = [ast.arg(p) for p in positional_names(init.args)[1:]]
        if len(params) > 1:
            raise refusal(init, f"The text of '{name}' would be a tuple: call super().__init__(text)")
        init.body.insert(0, self._store(ast.Name(params[0].arg, ast.Load()) if params else ast.Constant(""), init))

    @staticmethod
    def _is_base_init(node: ast.expr, base: str) -> bool:
        return isinstance(node, ast.Call) and ast.unparse(node.func) in ("super().__init__", f"{base}.__init__")

    @staticmethod
    def _store(text: ast.expr, near: ast.AST) -> ast.stmt:
        field = ast.Attribute(ast.Name("self", ast.Load()), TEXT_FIELD, ast.Store())
        return _copied(ast.AnnAssign(field, ast.Name("str", ast.Load()), _as_text(text), 0), near)  # type: ignore[return-value]

    def takes_text(self, name: str) -> bool:
        """Report whether a class's constructor takes only the text."""
        return name in self._plain_text


def _as_text(value: ast.expr) -> ast.expr:
    if isinstance(value, ast.JoinedStr) or (isinstance(value, ast.Constant) and isinstance(value.value, str)):
        return value
    return ast.Call(ast.Name("str", ast.Load()), [value], [])


class _Uses(ast.NodeTransformer):
    """Rewrite `raise` and the handlers of exceptions that are instances."""

    def __init__(self, exceptions: ExceptionClasses) -> None:
        self._exceptions = exceptions
        self._count = 0

    def visit_Raise(self, node: ast.Raise) -> ast.stmt | list[ast.stmt]:
        if node.cause is not None:
            if not isinstance(node.cause, (ast.Name, ast.Constant)):
                raise refusal(node, f"{ast.unparse(node)}: `from` takes the caught exception or None")
            node.cause = None  # It only shows in a traceback.
        self.generic_visit(node)
        name = called(node.exc) if isinstance(node.exc, ast.Call) else ""
        if isinstance(node.exc, ast.Name) and node.exc.id in self._exceptions.codes.keys() | BUILTIN | {EXIT}:
            name = node.exc.id
            node.exc = ast.copy_location(ast.Call(node.exc, [], []), node)
        if name not in self._exceptions.instances:
            return node
        assert isinstance(node.exc, ast.Call)
        if self._exceptions.takes_text(name):
            if len(node.exc.args) > 1 or node.exc.keywords:
                raise refusal(node, f"{ast.unparse(node)}: an exception takes one argument here")
            node.exc.args = [_as_text(a) for a in node.exc.args]
        self._count += 1
        held = f"mgen_raised_{self._count}"
        bind = ast.Assign([ast.Name(held, ast.Store())], node.exc)
        node.exc = ast.Call(ast.Name(RAISE + name, ast.Load()), [ast.Name(held, ast.Load())], [])
        return [_copied(bind, node), _copied(node, node)]  # type: ignore[list-item]

    def visit_ExceptHandler(self, node: ast.ExceptHandler) -> ast.ExceptHandler:
        self.generic_visit(node)
        kinds = node.type.elts if isinstance(node.type, ast.Tuple) else [node.type] if node.type else []
        names = [ast.unparse(k) for k in kinds]
        if not node.name or not names or not all(n in self._exceptions.instances for n in names):
            return node
        text = {id(n) for s in node.body for sub in ast.walk(s) for n in _read_as_text(sub)}
        uses = [
            n
            for s in node.body
            for n in ast.walk(s)
            if isinstance(n, ast.Name) and n.id == node.name and id(n) not in text
        ]
        if not uses:
            return node
        lines = [self._exceptions.line(n) for n in names]
        shared = next(
            (c for c in lines[0] if all(c in line for line in lines) and c in self._exceptions.instances), None
        )
        if shared is None:
            raise refusal(
                uses[0], f"'{node.name}' may be of classes with no common base here; write one handler for each"
            )
        self._count += 1
        held = f"mgen_exception_{self._count}"
        for use in uses:
            use.id = held
        value = ast.Call(ast.Name(CAUGHT + shared, ast.Load()), [], [])
        bind = ast.AnnAssign(ast.Name(held, ast.Store()), ast.Name(shared, ast.Load()), value, 1)
        node.body.insert(0, _copied(bind, node.body[0]))  # type: ignore[arg-type]
        return node


def _read_as_text(node: ast.AST) -> list[ast.expr]:
    """Return the expressions that a print(), str() or f-string field shows."""
    if isinstance(node, ast.Call) and (called(node) == "print" or (called(node) == "str" and len(node.args) == 1)):
        return list(node.args)
    if isinstance(node, ast.FormattedValue) and node.format_spec is None and node.conversion == -1:
        return [node.value]
    return []


def uses_exceptions(tree: ast.Module) -> bool:
    """Report whether the module defines exception classes, raises one without a call, or names a cause."""
    known = {*BUILTIN, EXIT}
    for stmt in tree.body:
        if isinstance(stmt, ast.ClassDef) and any(ast.unparse(b) in known for b in stmt.bases):
            return True
    return any(
        isinstance(n, ast.Raise) and (n.cause is not None or (isinstance(n.exc, ast.Name) and n.exc.id in known))
        for n in ast.walk(tree)
    )


class _Exits(ast.NodeTransformer):
    """Rewrites `sys.exit(x)` as `raise SystemExit(x)`, and puts a raise after each call to a NoReturn function."""

    def __init__(self, names: set[str], never: set[str]) -> None:
        self._names = names
        self._never = never

    def visit_Expr(self, node: ast.Expr) -> ast.stmt | list[ast.stmt]:
        if isinstance(node.value, ast.Call) and ast.unparse(node.value.func) in self._never:
            self.generic_visit(node)
            after = ast.Raise(ast.Call(ast.Name(EXIT, ast.Load()), [], []), None)
            return [node, _copied(after, node)]  # type: ignore[list-item]
        if not isinstance(node.value, ast.Call) or ast.unparse(node.value.func) not in self._names:
            self.generic_visit(node)
            return node
        call = node.value
        if len(call.args) > 1 or call.keywords:
            raise refusal(node, f"{ast.unparse(node)}: exit takes one argument here")
        args = [a for a in call.args if ast.unparse(a) != "None"]  # Its text is then "", as for no argument.
        return _copied(ast.Raise(ast.Call(ast.Name(EXIT, ast.Load()), args, []), None), node)  # type: ignore[return-value]

    def visit_Call(self, node: ast.Call) -> ast.expr:
        if ast.unparse(node.func) in self._names:
            raise refusal(node, f"{ast.unparse(node)} is only supported as a statement")
        self.generic_visit(node)
        return node


def rewrite_exits(tree: ast.Module) -> bool:
    """Rewrite the calls that end the program; report whether a program may raise or catch SystemExit."""
    bound = {n.id for n in ast.walk(tree) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)}
    bound |= {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}
    names = {"exit", "quit"} - bound
    for stmt in tree.body:
        if isinstance(stmt, ast.Import):
            names |= {f"{a.asname or a.name}.exit" for a in stmt.names if a.name == "sys"}
        elif isinstance(stmt, ast.ImportFrom) and stmt.module == "sys":
            names |= {a.asname or a.name for a in stmt.names if a.name == "exit"}
            stmt.names = [a for a in stmt.names if a.name != "exit"]
    tree.body = [s for s in tree.body if not isinstance(s, ast.ImportFrom) or s.names]
    never = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.FunctionDef) and node.returns is not None:
            if ast.unparse(node.returns).split(".")[-1] in ("NoReturn", "Never"):
                node.returns = ast.copy_location(ast.Constant(None), node.returns)
                never |= {node.name, f"self.{node.name}"}
    _Exits(names, never).visit(tree)
    return any(isinstance(n, ast.Name) and n.id == EXIT for n in ast.walk(tree))
