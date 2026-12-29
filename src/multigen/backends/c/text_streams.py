"""Text input and output: `sys.argv`, `input()`, the standard streams, loops over a file, and files as arguments.

A parameter annotated `TextIO` takes a file. What its function does with it decides whether that is a file to read or to
write, and each call is checked against it. `for line in f` becomes a `while` over `f.readline()`, so a `break` leaves the rest of the file unread. A comprehension
over `f` reads every line first, and is refused where the program could tell. `sys.argv` is a variable of the module.
"""

from __future__ import annotations

import ast
from collections.abc import Iterator
from typing import NamedTuple, TypeVar

from .call_depth import GET_LIMIT, SET_LIMIT
from .inheritance import refusal
from .tuple_values import called

STREAMS = {"stdin": "r", "stdout": "w", "stderr": "w"}
PREFIX = "mgen_"
ARGV = "mgen_argv"
ARGUMENTS = "multigen_arguments"  # Returns list[str], as LINES does.
LINES = "multigen_lines"
INPUT = "multigen_input"
FILE_TYPE = "mgen_file"  # The annotation of a parameter that takes a file.
RETURNS = {ARGUMENTS: "vec_cstr", LINES: "vec_cstr", INPUT: "char*", SET_LIMIT: "void", GET_LIMIT: "int"}
_SYSTEM = frozenset({"argv", *STREAMS, "setrecursionlimit", "getrecursionlimit"})
STREAM_MODES = {PREFIX + name: mode for name, mode in STREAMS.items()}

_FILE_TYPES = {"typing": {"TextIO", "IO"}, "io": {"TextIOWrapper", "TextIOBase"}}
_READS = frozenset({"read", "readline", "readlines"})
_WRITES = frozenset({"write", "writelines"})
_EAGER = frozenset({"list", "sorted", "set"})  # They read a whole file in Python too.
_Comprehension = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
_Function = (ast.FunctionDef, ast.Module)
_Node = TypeVar("_Node", bound=ast.AST)


def _copied(new: _Node, old: ast.AST) -> _Node:
    return ast.fix_missing_locations(ast.copy_location(new, old))


def _bound(tree: ast.AST) -> set[str]:
    """Return every name that a tree binds other than by an import."""
    bound = {n.id for n in ast.walk(tree) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)}
    bound |= {n.arg for n in ast.walk(tree) if isinstance(n, ast.arg)}
    return bound | {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}


class _SystemNames(ast.NodeTransformer):
    """Rewrites `sys.argv`, `sys.stdin` and so on, however imported, as names of the runtime."""

    def __init__(self, tree: ast.Module) -> None:
        self.modules: set[str] = set()
        self.names: dict[str, str] = {}
        bound = _bound(tree)
        for stmt in tree.body:
            if isinstance(stmt, ast.Import):
                self.modules |= {a.asname or a.name for a in stmt.names if a.name == "sys"} - bound
            elif isinstance(stmt, ast.ImportFrom) and stmt.module == "sys":
                for alias in [a for a in stmt.names if a.name in _SYSTEM]:
                    name = alias.asname or alias.name
                    if name in bound:
                        raise refusal(stmt, f"'{name}' names sys.{alias.name} and something else; use another name")
                    self.names[name] = PREFIX + alias.name
                    stmt.names.remove(alias)
        tree.body = [s for s in tree.body if not isinstance(s, ast.ImportFrom) or s.names]
        self.input = "input" not in bound
        self.os_error = "IOError" not in bound

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        if isinstance(node.value, ast.Name) and node.value.id in self.modules and node.attr in _SYSTEM:
            if not isinstance(node.ctx, ast.Load):
                raise refusal(node, f"sys.{node.attr} cannot be given another value here")
            return _copied(ast.Name(PREFIX + node.attr, ast.Load()), node)
        self.generic_visit(node)
        return node

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id == "IOError" and self.os_error:
            return _copied(ast.Name("OSError", node.ctx), node)
        return _copied(ast.Name(self.names.get(node.id, node.id), node.ctx), node)

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if called(node) != "input" or not self.input:
            return node
        if len(node.args) > 1 or node.keywords or any(isinstance(a, ast.Starred) for a in node.args):
            raise refusal(node, f"{ast.unparse(node)}: input takes one argument, the prompt")
        prompt: ast.expr = node.args[0] if node.args else ast.Constant("")
        if not isinstance(prompt, (ast.Constant, ast.JoinedStr)) or not isinstance(getattr(prompt, "value", ""), str):
            prompt = ast.Call(ast.Name("str", ast.Load()), [prompt], [])
        return _copied(ast.Call(ast.Name(INPUT, ast.Load()), [prompt], []), node)


class _Site(NamedTuple):
    """An argument of a call, and the parameter that takes it."""

    call: ast.Call
    value: ast.expr
    function: ast.FunctionDef
    parameter: ast.arg


class _Files:
    """The parameters that take files, the calls that give them, and the comprehensions that must not read ahead."""

    def __init__(self, tree: ast.Module) -> None:
        self._tree = tree
        self._parents = {id(child): node for node in ast.walk(tree) for child in ast.iter_child_nodes(node)}
        self._functions = {s.name: s for s in tree.body if isinstance(s, ast.FunctionDef)}
        self._classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        self._methods: dict[str, list[ast.FunctionDef]] = {}
        for item in (i for c in self._classes.values() for i in c.body if isinstance(i, ast.FunctionDef)):
            self._methods.setdefault(item.name, []).append(item)
        self._calls = [n for n in ast.walk(tree) if isinstance(n, ast.Call)]
        self._mark_parameters()
        self._sites = [site for call in self._calls for site in self._bindings(call)]
        self._find_modes()
        self._check_defaults()
        self.lazy = {id(n) for n in ast.walk(tree) if isinstance(n, _Comprehension) and self._shows_laziness(n)}

    def _mark_parameters(self) -> None:
        """Give the parameters that take a file one annotation, and refuse that type anywhere else."""
        names: set[str] = set()
        for stmt in ast.walk(self._tree):
            for alias in stmt.names if isinstance(stmt, (ast.Import, ast.ImportFrom)) else []:
                if isinstance(stmt, ast.ImportFrom) and alias.name in _FILE_TYPES.get(stmt.module or "", ()):
                    names.add(alias.asname or alias.name)
                elif isinstance(stmt, ast.Import) and alias.name in _FILE_TYPES:
                    names |= {f"{alias.asname or alias.name}.{t}" for t in _FILE_TYPES[alias.name]}
        for arg in (n for n in ast.walk(self._tree) if isinstance(n, ast.arg) and n.annotation is not None):
            assert arg.annotation is not None
            text = arg.annotation.value if isinstance(arg.annotation, ast.Constant) else ast.unparse(arg.annotation)
            if str(text).removesuffix("[str]") in names:
                arg.annotation = _copied(ast.Name(FILE_TYPE, ast.Load()), arg.annotation)
                setattr(arg, "mode", "")  # noqa: B010
        for stmt in [s for s in self._tree.body if isinstance(s, ast.ImportFrom) and s.module == "io"]:
            stmt.names = [a for a in stmt.names if a.name not in _FILE_TYPES["io"]]
            if not stmt.names:
                self._tree.body.remove(stmt)
        for node in ast.walk(self._tree):
            if isinstance(node, (ast.Name, ast.Attribute)) and ast.unparse(node) in names:
                raise refusal(
                    node,
                    f"{ast.unparse(node)}: a file can only be a parameter annotated TextIO or IO[str], and cannot be None",
                )

    def targets(self, call: ast.Call) -> list[tuple[ast.FunctionDef, int]]:
        """Return the functions of the module that a call may run, and how many parameters it does not give."""
        func = call.func
        if isinstance(func, ast.Attribute):
            unbound = isinstance(func.value, ast.Name) and func.value.id in self._classes  # Base.__init__(self, f)
            if unbound:
                found = self._method(ast.unparse(func.value), func.attr)
            elif called(func.value) == "super":
                inside: ast.AST = call
                while not isinstance(inside, (ast.ClassDef, ast.Module)):
                    inside = self._parents[id(inside)]
                bases = inside.bases if isinstance(inside, ast.ClassDef) else []
                found = [m for b in bases for m in self._method(ast.unparse(b), func.attr)]
            else:
                found = self._methods.get(func.attr, [])
            kinds = [(m, _decorators(m)) for m in found]
            return [(m, 0 if "staticmethod" in d or (unbound and "classmethod" not in d) else 1) for m, d in kinds]
        name = called(call)
        if name in self._functions:
            return [(self._functions[name], 0)]
        return [(m, 1) for m in self._method(name or "", "__init__")]

    def _method(self, name: str, method: str) -> list[ast.FunctionDef]:
        """Return the method that a class defines or inherits, if any."""
        while name in self._classes:
            made = [i for i in self._classes[name].body if isinstance(i, ast.FunctionDef) and i.name == method]
            if made:
                return made[:1]
            name = next((b.id for b in self._classes[name].bases if isinstance(b, ast.Name)), "")
        return []

    def _bindings(self, call: ast.Call) -> Iterator[_Site]:
        for function, skipped in self.targets(call):
            positional = [*function.args.posonlyargs, *function.args.args][skipped:]
            for value, parameter in zip(call.args, positional):
                if isinstance(value, ast.Starred):
                    break
                yield _Site(call, value, function, parameter)
            for keyword in call.keywords:
                for parameter in _parameters(function):
                    if parameter.arg == keyword.arg:
                        yield _Site(call, keyword.value, function, parameter)

    def check(self, call: ast.Call, stream: ast.Name, mode: str) -> None:
        """Refuse a file given to a parameter that does not take it. The converter knows which method is called."""
        sites = [s for s in self._bindings(call) if s.value is stream]
        if not sites:
            raise refusal(call, f"{ast.unparse(call)}: '{stream.id}' is a file, which *args cannot hold or follow")
        taking = [s for s in sites if _takes_file(s.parameter)]
        if not taking:
            text = f"annotate '{sites[0].parameter.arg}' of {sites[0].function.name} as TextIO"
            text += f", or give it {stream.id}.readlines()" if mode == "r" else ""
            raise refusal(call, f"{ast.unparse(call)}: '{stream.id}' is a file; {text}")
        for site in taking:
            taken = file_mode(site.parameter)
            if taken not in (mode, "?"):
                verb, opened = ("reads", "writing") if taken == "r" else ("writes", "reading")
                raise refusal(
                    call,
                    f"{site.function.name} {verb} '{site.parameter.arg}', and '{stream.id}' is opened for {opened}",
                )

    def _find_modes(self) -> None:
        """Set the mode of each file parameter to what its function, and those it gives the file to, do with it."""
        taking = [(f, p) for f in ast.walk(self._tree) if isinstance(f, ast.FunctionDef) for p in _parameters(f)]
        taking = [(f, p) for f, p in taking if _takes_file(p)]
        given = {id(s.value) for s in self._sites}
        modes: dict[int, set[str]] = {}
        for function, parameter in taking:
            if parameter.arg in _bound(ast.Module(function.body, [])):
                raise refusal(function, f"the file '{parameter.arg}' cannot be given another value")
            modes[id(parameter)] = {self._use(n) for n in _named(function, {parameter.arg}) if id(n) not in given} - {
                ""
            }
        inner = [(s, self._scope(s.value)) for s in self._sites if isinstance(s.value, ast.Name)]
        links = [
            (id(p), id(s.parameter))
            for f, p in taking
            for s, scope in inner
            if scope is f and isinstance(s.value, ast.Name) and s.value.id == p.arg and _takes_file(s.parameter)
        ]
        changed = True
        while changed:
            changed = False
            for outer, taken in links:
                if not modes[taken] <= modes[outer]:
                    modes[outer] |= modes[taken]
                    changed = True
        for function, parameter in taking:
            if len(modes[id(parameter)]) > 1:
                raise refusal(function, f"{function.name} both reads and writes the file '{parameter.arg}'")
            setattr(parameter, "mode", next(iter(modes[id(parameter)]), "?"))  # noqa: B010

    def _use(self, name: ast.Name) -> str:
        parent = self._parents[id(name)]
        if isinstance(parent, ast.Attribute):
            return "w" if parent.attr in _WRITES else "r" if parent.attr in _READS else ""
        return "w" if isinstance(parent, ast.keyword) and parent.arg == "file" else "r"

    def _check_defaults(self) -> None:
        """Refuse a default other than a standard stream for a file parameter. The converter checks the calls."""
        for function in (n for n in ast.walk(self._tree) if isinstance(n, ast.FunctionDef)):
            for parameter, default in _defaults(function):
                if not (_takes_file(parameter) or _is_standard(default)):
                    continue
                if not (_takes_file(parameter) and _is_standard(default)):
                    raise refusal(
                        function,
                        f"'{parameter.arg}' of {function.name}: only a standard stream may be the default of a file",
                    )
                assert isinstance(default, ast.Name)
                if file_mode(parameter) not in (STREAM_MODES[default.id], "?"):
                    raise refusal(
                        function, f"{function.name} cannot use its default {default.id} as it uses '{parameter.arg}'"
                    )

    def _scope(self, value: ast.AST) -> ast.AST | None:
        """Return the with block, function or module that a file's name belongs to, or None for another value."""
        if not isinstance(value, ast.Name):
            return None
        node: ast.AST = value
        while (parent := self._parents.get(id(node))) is not None:
            if isinstance(parent, ast.With) and node in parent.body:
                item = parent.items[0]
                if isinstance(item.optional_vars, ast.Name) and item.optional_vars.id == value.id:
                    return parent if called(item.context_expr) == "open" else None
            if isinstance(parent, ast.FunctionDef):
                if any(p.arg == value.id for p in _parameters(parent) if _takes_file(p)):
                    return parent
            node = parent
        return self._tree if value.id in STREAM_MODES else None

    def _above(self, node: ast.AST, end: ast.AST | None = None) -> Iterator[ast.AST]:
        """Yield what encloses a node, as far as `end` or the function it is in."""
        while (parent := self._parents.get(id(node))) is not None:
            if parent is end:
                return
            yield parent
            if isinstance(parent, _Function):
                return
            node = parent

    def _shows_laziness(self, node: ast.expr) -> bool:
        """Report whether a later read of a stream could find lines that Python had not read in a comprehension."""
        source = node.generators[0].iter  # type: ignore[attr-defined]
        if called(source) == "enumerate" and source.args:
            source = source.args[0]
        if self._scope(source) is None:
            return False
        parent = self._parents[id(node)]
        stops = isinstance(node, ast.GeneratorExp) and (
            isinstance(parent, ast.Compare) or (isinstance(parent, ast.Call) and called(parent) in ("any", "all"))
        )
        if any(
            self._scope(n) is not None and n.id == source.id
            for n in ast.walk(node)
            if isinstance(n, ast.Name) and n is not source
        ):
            return True
        return (stops or any(isinstance(n, ast.Try) for n in ast.walk(self._tree))) and self._read_again(
            source, node, set()
        )

    def _read_again(self, stream: ast.Name, reader: ast.AST, seen: set[int]) -> bool:
        """Report whether a stream may be read after `reader`, which is in the same function, has read it."""
        if id(stream) in seen:
            return False
        seen.add(id(stream))
        scope = self._scope(stream)
        assert scope is not None
        if any(isinstance(n, (ast.For, ast.While, *_Comprehension)) for n in self._above(reader, scope)):
            return True
        function = next((n for n in self._above(reader) if isinstance(n, _Function)), self._tree)
        names = {stream.id} | ({INPUT} if stream.id == PREFIX + "stdin" else set())
        for use in _named(scope, names):
            here = next((n for n in self._above(use) if isinstance(n, _Function)), self._tree)
            if use is stream or (use.id != INPUT and self._scope(use) is not scope):
                continue
            if here is not function or (use.lineno, use.col_offset) > (reader.lineno, reader.col_offset):  # type: ignore[attr-defined]
                return True
        if isinstance(scope, ast.FunctionDef):
            standard = {PREFIX + "stdin", INPUT}
            if any(p.arg == stream.id and _is_standard(d) for p, d in _defaults(scope)) and (
                self._runs_again(scope, set()) or len(_named(self._tree, standard)) > 1
            ):
                return True
            sites = [s for s in self._sites if s.function is scope and s.parameter.arg == stream.id]
            return any(isinstance(s.value, ast.Name) and self._read_again(s.value, s.call, seen) for s in sites)
        return scope is self._tree and self._runs_again(function, set())

    def _runs_again(self, function: ast.AST, seen: set[int]) -> bool:
        """Report whether a function may run more than once."""
        if function is self._tree:
            return False
        if id(function) in seen:
            return True
        calls = [c for c in self._calls if any(f is function for f, _ in self.targets(c))]
        if len(calls) != 1:
            return bool(calls)
        above = list(self._above(calls[0]))
        looped = any(isinstance(n, (ast.For, ast.While, *_Comprehension)) for n in above)
        return looped or self._runs_again(above[-1], seen | {id(function)})


class _Streams(ast.NodeTransformer):
    """Rewrites the loops and calls that read or write a whole stream, and refuses a stream used as a value."""

    def __init__(self, tree: ast.Module, files: _Files) -> None:
        self._function: ast.AST = tree
        self._modes = dict(STREAM_MODES)
        self._count = 0
        self._defined = _bound(tree)
        self._files = files

    def _is_stream(self, node: ast.AST) -> bool:
        return isinstance(node, ast.Name) and node.id in self._modes

    def _readable(self, node: ast.Name) -> ast.Name:
        if self._modes[node.id] != "r":
            raise refusal(node, f"'{node.id}' is opened for writing, so it cannot be read")
        return node

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.FunctionDef:
        outer, self._function = self._function, node
        saved = dict(self._modes)
        self._modes |= {arg.arg: file_mode(arg) for arg in _parameters(node) if file_mode(arg)}
        node.body = [s for stmt in node.body for s in self._statements(stmt)]
        self._function, self._modes = outer, saved
        return node

    def visit_With(self, node: ast.With) -> ast.With:
        node.items = [self.visit(i) for i in node.items]
        opened = {i.optional_vars.id: i for i in node.items if isinstance(i.optional_vars, ast.Name)}
        rebound = _bound(ast.Module(node.body, []))
        saved = dict(self._modes)
        for name, item in opened.items():
            if called(item.context_expr) == "open":
                if name in rebound:
                    raise refusal(node, f"the file '{name}' cannot be given another value")
                self._modes[name] = _mode(item.context_expr)
        node.body = [s for stmt in node.body for s in self._statements(stmt)]
        self._modes = saved
        return node

    def _statements(self, stmt: ast.stmt) -> list[ast.stmt]:
        made = self.visit(stmt)
        return made if isinstance(made, list) else [made]

    def visit_withitem(self, node: ast.withitem) -> ast.withitem:
        node.context_expr = self.visit(node.context_expr)
        return node

    def visit_For(self, node: ast.For) -> ast.stmt | list[ast.stmt]:
        """Read `for line in f` and `for i, line in enumerate(f)` a line at a time."""
        source, start = node.iter, None
        if called(source) == "enumerate" and "enumerate" not in self._defined:
            assert isinstance(source, ast.Call)
            given = [*source.args, *(k.value for k in source.keywords if k.arg == "start")]
            if given and self._is_stream(given[0]) and len(given) == len(source.args) + len(source.keywords) <= 2:
                source, start = given[0], given[1] if len(given) == 2 else ast.Constant(0)
        if not self._is_stream(source):
            self.generic_visit(node)
            return node
        assert isinstance(source, ast.Name)
        self._readable(source)
        self._count += 1
        first: list[ast.stmt] = []
        binds: list[ast.stmt] = []
        target = node.target
        if start is not None:
            if not (isinstance(target, ast.Tuple) and [type(e) for e in target.elts] == [ast.Name, ast.Name]):
                raise refusal(node, f"{ast.unparse(node.iter)}: use two names, as in `for i, line in enumerate(f)`")
            counter = f"{PREFIX}count_{self._count}"
            first = [ast.AnnAssign(ast.Name(counter, ast.Store()), ast.Name("int", ast.Load()), self.visit(start), 1)]
            binds = [
                ast.Assign([target.elts[0]], ast.Name(counter, ast.Load())),
                ast.AugAssign(ast.Name(counter, ast.Store()), ast.Add(), ast.Constant(1)),
            ]
            target = target.elts[1]
        if not isinstance(target, ast.Name):
            raise refusal(node, f"a line of '{source.id}' is a str: bind it to a name")
        held = target.id
        if self._read_outside(target.id, node):  # It keeps the last line, not the "" at the end of the file.
            held = f"{PREFIX}line_{self._count}"
            binds.append(ast.Assign([target], ast.Name(held, ast.Load())))
        read = ast.Call(ast.Attribute(source, "readline", ast.Load()), [], [])
        test = ast.Compare(ast.NamedExpr(ast.Name(held, ast.Store()), read), [ast.NotEq()], [ast.Constant("")])
        body = [s for stmt in node.body for s in self._statements(stmt)]
        orelse = [s for stmt in node.orelse for s in self._statements(stmt)]
        for new in (*first, *binds):
            _copied(new, node)
        return [*first, _copied(ast.While(test, [*binds, *body], orelse), node)]

    def _read_outside(self, name: str, loop: ast.For) -> bool:
        inside = {id(n) for n in ast.walk(loop)}
        return any(
            isinstance(n, (ast.Name, ast.Global)) and name in getattr(n, "names", [getattr(n, "id", "")])
            for n in ast.walk(self._function)
            if id(n) not in inside
        )

    def visit_Expr(self, node: ast.Expr) -> ast.stmt:
        """Write `f.writelines(xs)` as a loop."""
        call = node.value
        if (
            isinstance(call, ast.Call)
            and isinstance(call.func, ast.Attribute)
            and call.func.attr == "writelines"
            and self._is_stream(call.func.value)
            and len(call.args) == 1
            and not call.keywords
        ):
            self._count += 1
            name = f"{PREFIX}line_{self._count}"
            write = ast.Call(ast.Attribute(call.func.value, "write", ast.Load()), [ast.Name(name, ast.Load())], [])
            loop = ast.For(ast.Name(name, ast.Store()), call.args[0], [ast.Expr(write)], [])
            made = self.visit(_copied(loop, node))
            assert isinstance(made, ast.stmt)
            return made
        self.generic_visit(node)
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        name = called(node)
        if name == LINES:
            return node
        if isinstance(node.func, ast.Attribute) and self._is_stream(node.func.value):
            stream = node.func.value
            assert isinstance(stream, ast.Name)
            node.args = [self.visit(a) for a in node.args]
            node.keywords = [self.visit(k) for k in node.keywords]
            if node.func.attr == "readlines" and not node.args and not node.keywords:
                return self._lines(stream)
            return node
        joins = isinstance(node.func, ast.Attribute) and node.func.attr == "join"
        if len(node.args) == 1 and self._is_stream(node.args[0]) and (joins or name in _EAGER - self._defined):
            assert isinstance(node.args[0], ast.Name)
            node.args = [self._lines(node.args[0])]
            if name == "list":
                return node.args[0]
        given = [k.value for k in node.keywords if k.arg == "file" and name == "print" and self._is_stream(k.value)]
        for arg in [*node.args, *(k.value for k in node.keywords)]:
            if self._is_stream(arg) and arg not in given and self._files.targets(node):
                assert isinstance(arg, ast.Name)
                self._files.check(node, arg, self._modes[arg.id])
                given.append(arg)
        for keyword in node.keywords:
            keyword.value = keyword.value if keyword.value in given else self.visit(keyword.value)
        node.func = self.visit(node.func)
        node.args = [a if a in given else self.visit(a) for a in node.args]
        return node

    def _lines(self, stream: ast.Name) -> ast.Call:
        return _copied(ast.Call(ast.Name(LINES, ast.Load()), [self._readable(stream)], []), stream)

    def _comprehension(self, node: ast.expr) -> ast.expr:
        """Give a comprehension over a stream the list of its lines."""
        assert isinstance(node, _Comprehension)
        first = node.generators[0]
        source = first.iter
        counted = called(source) == "enumerate" and isinstance(source, ast.Call) and source.args
        stream = source.args[0] if counted else source  # type: ignore[attr-defined]
        if self._is_stream(stream):
            assert isinstance(stream, ast.Name)
            if id(node) in self._files.lazy:
                raise refusal(
                    node,
                    f"{ast.unparse(node)} may leave lines that '{stream.id}' reads later: use {stream.id}.readlines()",
                )
            if counted:
                source.args[0] = self._lines(stream)  # type: ignore[attr-defined]
            else:
                first.iter = self._lines(stream)
        elif len(node.generators) > 1:
            for later in node.generators[1:]:
                if self._is_stream(later.iter):
                    raise refusal(node, f"{ast.unparse(node)}: use {ast.unparse(later.iter)}.readlines()")
        saved = {t.id: self._modes.pop(t.id) for t in _targets(node) if t.id in self._modes}
        self.generic_visit(node)
        self._modes |= saved
        return node

    visit_ListComp = visit_SetComp = visit_DictComp = visit_GeneratorExp = _comprehension  # noqa: N815

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id in self._modes:
            raise refusal(
                node,
                f"the file '{node.id}' is only supported in a loop, a call of its method, print(file=) "
                "or as the argument for a TextIO parameter",
            )
        return node


def _named(tree: ast.AST, names: set[str]) -> list[ast.Name]:
    return [n for n in ast.walk(tree) if isinstance(n, ast.Name) and n.id in names]


def _parameters(function: ast.FunctionDef) -> list[ast.arg]:
    return [*function.args.posonlyargs, *function.args.args, *function.args.kwonlyargs]


def _defaults(function: ast.FunctionDef) -> list[tuple[ast.arg, ast.expr]]:
    """Return the parameters that have a default, with it."""
    args = function.args
    positional = list(zip(reversed([*args.posonlyargs, *args.args]), reversed(args.defaults)))
    return positional + [(p, d) for p, d in zip(args.kwonlyargs, args.kw_defaults) if d is not None]


def _decorators(method: ast.FunctionDef) -> set[str]:
    return {ast.unparse(d) for d in method.decorator_list}


def _takes_file(parameter: ast.arg) -> bool:
    return hasattr(parameter, "mode")


def _is_standard(value: ast.expr) -> bool:
    return isinstance(value, ast.Name) and value.id in STREAM_MODES


def file_mode(parameter: ast.arg) -> str:
    """Return "r" or "w" for a parameter that takes a file, "?" if its function does neither, and "" for others."""
    return getattr(parameter, "mode", "")


def _targets(node: ast.expr) -> list[ast.Name]:
    return [n for g in getattr(node, "generators", []) for n in ast.walk(g.target) if isinstance(n, ast.Name)]


def _mode(call: ast.expr) -> str:
    """Return "r" for an open() that reads. The converter checks the mode itself."""
    assert isinstance(call, ast.Call)
    given = [*call.args[1:2], *(k.value for k in call.keywords if k.arg == "mode")]
    text = given[0].value if given and isinstance(given[0], ast.Constant) else "r"
    return "r" if str(text).startswith("r") else "w"


class _Nested(ast.NodeTransformer):
    """Rewrites `with a as f, b as g` as two with statements, which is what it means."""

    def visit_With(self, node: ast.With) -> ast.With:
        self.generic_visit(node)
        for item in reversed(node.items[1:]):
            node.body = [ast.copy_location(ast.With([item], node.body), node)]
        node.items = node.items[:1]
        return node


def rewrite_streams(tree: ast.Module) -> bool:
    """Rewrite what reads and writes text in place; report whether the module reads sys.argv."""
    _SystemNames(tree).visit(tree)
    _Nested().visit(tree)
    _Streams(tree, _Files(tree)).visit(tree)
    if not any(isinstance(n, ast.Name) and n.id == ARGV for n in ast.walk(tree)):
        return False
    first = next(i for i, s in enumerate(tree.body) if not _leads(s))
    given = ast.parse(f"{ARGV}: list[str] = {ARGUMENTS}()").body[0]
    for node in ast.walk(given):
        ast.copy_location(node, tree.body[first])
    tree.body.insert(first, given)
    return True


def _leads(stmt: ast.stmt) -> bool:
    return isinstance(stmt, (ast.Import, ast.ImportFrom)) or (
        isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Constant)
    )


def readable_streams(message: str) -> str:
    """Return a diagnostic with the source's names for those of the runtime."""
    for name in _SYSTEM:
        message = message.replace(PREFIX + name, f"sys.{name}")
    message = message.replace(FILE_TYPE, "TextIO")
    return message.replace(INPUT, "input")
