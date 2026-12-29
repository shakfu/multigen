"""A program of several files, merged into one module.

An `import` of a file beside the program is replaced with the text of that file, where Python runs it: at the first
import, once. The names of all files then share one scope. `helper.f` becomes `f`, or `helper_f` where another file
uses `f` for something else. A class keeps its name, because repr() shows it.

The merge edits the text at the positions of the names, so each line of the result comes from one line of one file.
What it cannot keep the meaning of is refused.
"""

from __future__ import annotations

import ast
import builtins
import dataclasses
import re
import sys
from collections.abc import Iterator
from dataclasses import dataclass, field
from pathlib import Path
from typing import NamedTuple, Union

from ..errors import SourceLocation, UnsupportedFeatureError
from .diagnostics import Diagnostic

_Function = (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)
_Comprehension = (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)
_GENERIC_TYPES = {"list", "dict", "set", "frozenset", "tuple", "type"}
_STDLIB: frozenset[str] = frozenset(getattr(sys, "stdlib_module_names", sys.builtin_module_names))
# Before 3.12 the names in an f-string have wrong positions, so the whole string is replaced.
_FSTRINGS_LACK_POSITIONS = sys.version_info < (3, 12)


class _Own(NamedTuple):
    """A name that a file binds at its top level."""

    module: str
    name: str


class _File(NamedTuple):
    """A file, as the value of a name."""

    module: str


class _Outside(NamedTuple):
    """What a file imports from the standard library, such as `math.sqrt`."""

    source: str
    name: str


_Binding = Union[_Own, _File, _Outside]


class _Edit(NamedTuple):
    """New text for a range of bytes, and the files to insert before it."""

    start: int
    end: int
    text: str
    files: tuple[str, ...] = ()


@dataclass
class _Module:
    name: str  # As an import gives it, or "__main__".
    path: Path
    source: str
    is_package: bool = False
    tree: ast.Module = field(default_factory=lambda: ast.Module([], []))
    loaded: bool = False
    inserted: dict[int, list[str]] = field(default_factory=dict)  # The files that an import statement runs first.
    names: dict[str, _Binding] = field(default_factory=dict)
    nested: set[str] = field(default_factory=set)  # Names bound in functions and classes.
    free: dict[str, ast.AST] = field(default_factory=dict)  # Names bound nowhere in the file, such as builtins.
    edits: list[_Edit] = field(default_factory=list)

    def refusal(self, node: ast.AST, message: str) -> UnsupportedFeatureError:
        where = SourceLocation.from_ast_node(node, str(self.path))
        return UnsupportedFeatureError(f"{message} ({self.path.name}, line {where.line})", location=where)

    def offsets(self) -> list[int]:
        """Return the byte at which each line begins."""
        starts = [0]
        for line in self.source.encode().split(b"\n"):
            starts.append(starts[-1] + len(line) + 1)
        return starts


@dataclass
class MergedSource:
    """The text of a merged program, and where each line came from."""

    source: str
    origins: list[tuple[Path, int]]
    main: Path
    renamed: dict[str, str]  # A name of the merged text, and what the program calls it.

    def place(self, line: int) -> tuple[Path, int]:
        """Return the file and line of a line of the merged text."""
        return self.origins[min(max(line, 1), len(self.origins)) - 1]

    def readable(self, message: str) -> str:
        """Return a diagnostic with the lines and names of the program's files."""

        def located(match: re.Match[str]) -> str:
            path, line = self.place(int(match[1]))
            return f"line {line}" if path == self.main else f"line {line} of {path.name}"

        message = re.sub(r"\bline (\d+)\b(?! of )", located, message)
        for name, known in self.renamed.items():
            message = re.sub(rf"\b{re.escape(name)}\b", known, message)
        return message

    def located(self, found: Diagnostic) -> Diagnostic:
        """Return a diagnostic with the file and line of the program."""
        span, path = found.span, self.main
        if span is not None:
            path, line = self.place(span.line)
            end = self.place(span.end_line)[1] if span.end_line else None
            span = dataclasses.replace(span, line=line, end_line=end)
        return dataclasses.replace(
            found, message=self.readable(found.message), span=span, file=None if path == self.main else str(path)
        )


def _is_main_guard(stmt: ast.stmt) -> bool:
    return isinstance(stmt, ast.If) and ast.unparse(stmt.test) in (
        "__name__ == '__main__'",
        "'__main__' == __name__",
    )


def _is_type_checking(stmt: ast.stmt) -> bool:
    return isinstance(stmt, ast.If) and ast.unparse(stmt.test).split(".")[-1] == "TYPE_CHECKING"


def _targets(node: ast.AST) -> Iterator[str]:
    """Yield the names that one node binds, in the scope it stands in."""
    if isinstance(node, ast.Name) and not isinstance(node.ctx, ast.Load):
        yield node.id
    elif isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
        yield node.name
    elif isinstance(node, (ast.Import, ast.ImportFrom)):
        yield from (a.asname or a.name.partition(".")[0] for a in node.names)
    elif isinstance(node, ast.ExceptHandler) and node.name:
        yield node.name
    elif type(node).__name__ in ("MatchAs", "MatchStar") and getattr(node, "name", None):
        yield str(getattr(node, "name", ""))
    elif type(node).__name__ == "MatchMapping" and getattr(node, "rest", None):
        yield str(getattr(node, "rest", ""))


def _scope_nodes(body: list[ast.AST]) -> Iterator[ast.AST]:
    """Yield the nodes of one scope. A nested function or class is yielded, but not what it holds."""
    waiting = list(body)
    while waiting:
        node = waiting.pop()
        yield node
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda)):
            continue
        if isinstance(node, _Comprehension):
            # `:=` in a comprehension binds in the scope around it.
            waiting += [n.target for n in ast.walk(node) if isinstance(n, ast.NamedExpr)]
            continue
        waiting += ast.iter_child_nodes(node)


def _bound(body: list[ast.AST]) -> set[str]:
    return {name for node in _scope_nodes(body) for name in _targets(node)}


@dataclass
class _Scope:
    kind: str  # "module", "function", "class" or "comprehension"
    bound: set[str]
    globals: set[str] = field(default_factory=set)
    node: ast.AST | None = None


class _Program:
    """The files of a program."""

    def __init__(self, path: Path, source: str) -> None:
        self.root = path.parent
        self.main = _Module("__main__", path, source)
        self.modules: dict[str, _Module] = {}
        self.rebound: dict[_Own, str] = {}  # Names that a function or another file gives a new value.
        self.final: dict[_Own, str] = {}
        self.wanted: list[tuple[_Module, ast.stmt, str]] = []  # Files that only `if TYPE_CHECKING:` imports so far.

    # Files.

    def find(self, name: str) -> tuple[Path, bool] | None:
        """Return the file of a module beside the program and whether it is a package, or None.

        A directory without `__init__.py` is a package only if no standard module has its name.
        """
        base = self.root.joinpath(*name.split("."))
        if (base / "__init__.py").is_file():
            return base / "__init__.py", True
        if base.with_name(base.name + ".py").is_file():
            return base.with_name(base.name + ".py"), False
        return (base, True) if name not in _STDLIB and base.is_dir() and any(base.glob("*.py")) else None

    def is_local(self, name: str) -> bool:
        return self.find(name.partition(".")[0]) is not None

    def parse(self, module: _Module) -> None:
        try:
            module.tree = ast.parse(module.source)
        except SyntaxError as e:
            raise UnsupportedFeatureError(f"{module.path.name}: syntax error: {e}") from e

    def load(self, name: str, importer: _Module, stmt: ast.stmt) -> list[str]:
        """Read a module and its packages, unless they are read; return those that this import runs."""
        started = []
        parts = name.split(".")
        for i in range(1, len(parts) + 1):
            part = ".".join(parts[:i])
            if part in self.modules:
                continue
            found = self.find(part)
            if found is None:
                raise importer.refusal(stmt, f"there is no module '{part}' beside the program")
            path, is_package = found
            if part in _STDLIB:
                raise importer.refusal(
                    stmt, f"{path.name} has the name of a standard module, so which one Python imports depends on it"
                )
            if path.resolve() == self.main.path.resolve():
                raise importer.refusal(stmt, "a module that imports the program itself is not supported")
            source = path.read_text(encoding="utf-8-sig") if path.is_file() else ""
            module = self.modules[part] = _Module(part, path, source, is_package)
            started.append(part)
            self.read(module)
        return started

    def absolute(self, module: _Module, stmt: ast.ImportFrom) -> str:
        """Return the full name of the module that a `from` import names."""
        if not stmt.level:
            return stmt.module or ""
        if module is self.main:
            raise module.refusal(stmt, "the program itself is in no package, so it cannot use a relative import")
        package = module.name.split(".")
        up = stmt.level - 1 if module.is_package else stmt.level
        if up >= len(package):
            raise module.refusal(stmt, "the relative import leaves the package")
        return ".".join([*package[: len(package) - up], *([stmt.module] if stmt.module else [])])

    def local_imports(self, module: _Module, stmt: ast.stmt) -> bool:
        """Report whether a statement imports a file of the program."""
        if isinstance(stmt, ast.Import):
            return any(self.is_local(a.name) for a in stmt.names)
        return isinstance(stmt, ast.ImportFrom) and (
            stmt.level > 0 or (stmt.module != "__future__" and self.is_local(stmt.module or ""))
        )

    def read(self, module: _Module) -> None:
        """Parse a file and load what it imports."""
        self.parse(module)
        at_top = set()
        for stmt in module.tree.body:
            if module is not self.main and _is_main_guard(stmt):
                at_top |= {id(n) for n in ast.walk(stmt)}  # Python skips it.
            elif self.local_imports(module, stmt):
                at_top.add(id(stmt))
                module.inserted[id(stmt)] = self.run_import(module, stmt)
            elif _is_type_checking(stmt):
                assert isinstance(stmt, ast.If)
                for inner in stmt.body:
                    if self.local_imports(module, inner):
                        at_top.add(id(inner))
                        self.wanted += [(module, inner, name) for name in self.imported_files(module, inner)]
        for node in ast.walk(module.tree):
            if isinstance(node, ast.stmt) and id(node) not in at_top and self.local_imports(module, node):
                raise module.refusal(node, f"'{ast.unparse(node)}' must stand at the top level of the file")
        module.loaded = True

    def imported_files(self, module: _Module, stmt: ast.stmt) -> list[str]:
        """Return the modules that a statement imports from."""
        if isinstance(stmt, ast.Import):
            return [a.name for a in stmt.names if self.is_local(a.name)]
        assert isinstance(stmt, ast.ImportFrom)
        return [self.absolute(module, stmt)]

    def run_import(self, module: _Module, stmt: ast.stmt) -> list[str]:
        """Load what a statement imports; return the modules that it runs."""
        started: list[str] = []
        for name in self.imported_files(module, stmt):
            started += self.load(name, module, stmt)
            if not isinstance(stmt, ast.ImportFrom):
                continue
            source = self.modules[name]
            bound = _bound(list(source.tree.body))
            for alias in stmt.names:
                if alias.name in bound or alias.name == "*":
                    if not source.loaded:
                        raise module.refusal(stmt, f"'{module.name}' and '{name}' import each other")
                elif self.find(f"{name}.{alias.name}") is not None:
                    started += self.load(f"{name}.{alias.name}", module, stmt)
        return started

    # Names.

    def public_names(self, module: _Module) -> set[str]:
        """Return what `from module import *` binds."""
        for stmt in module.tree.body:
            if isinstance(stmt, ast.Assign) and ast.unparse(stmt.targets[0]) == "__all__":
                try:
                    return set(ast.literal_eval(stmt.value))
                except ValueError:
                    raise module.refusal(stmt, "__all__ must be a list of literals") from None
        return {name for name in module.names if not name.startswith("_")}

    def member(self, module: _Module, name: str, asker: _Module, node: ast.AST) -> _Binding:
        """Return what a name of a module stands for."""
        self.bind(module)
        if name in module.names:
            return module.names[name]
        if f"{module.name}.{name}" in self.modules:
            return _File(f"{module.name}.{name}")
        raise asker.refusal(node, f"module '{module.name}' has no name '{name}'")

    def bind(self, module: _Module) -> None:
        """Find what each name at the top level of a file stands for."""
        if module.names:
            return
        imported: dict[str, tuple[_Binding, ast.stmt]] = {}
        body = [s for s in module.tree.body if module is self.main or not _is_main_guard(s)]
        own: set[str] = set()
        for node in _scope_nodes(list(body)):
            if not isinstance(node, (ast.Import, ast.ImportFrom)):
                own |= set(_targets(node))
        for name in own - {"__all__"}:
            module.names[name] = _Own(module.name, name)
        statements = [s for s in _scope_nodes(list(body)) if isinstance(s, (ast.Import, ast.ImportFrom))]
        for stmt in sorted(statements, key=lambda s: s.lineno):
            if isinstance(stmt, ast.ImportFrom) and stmt.module == "__future__":
                continue
            for name, binding in self.imports(module, stmt):
                if name in own or imported.get(name, (binding,))[0] != binding:
                    raise module.refusal(stmt, f"'{name}' is imported and given another meaning in the same file")
                imported[name] = (binding, stmt)
                module.names[name] = binding

    def imports(self, module: _Module, stmt: ast.Import | ast.ImportFrom) -> Iterator[tuple[str, _Binding]]:
        """Yield the names that an import binds, and what they stand for."""
        if not self.local_imports(module, stmt):
            for alias in stmt.names:
                name = alias.asname or alias.name.partition(".")[0]
                source = f"{stmt.module}." if isinstance(stmt, ast.ImportFrom) else ""
                shown = alias.name if alias.asname or isinstance(stmt, ast.ImportFrom) else name
                yield name, _Outside(source + shown, name)
        elif isinstance(stmt, ast.Import):
            for alias in stmt.names:
                first = alias.name.partition(".")[0]
                if self.is_local(alias.name):
                    yield alias.asname or first, _File(alias.name if alias.asname else first)
                else:
                    yield alias.asname or first, _Outside(alias.name if alias.asname else first, alias.asname or first)
        else:
            source_module = self.modules[self.absolute(module, stmt)]
            for alias in stmt.names:
                if alias.name == "*":
                    self.bind(source_module)
                    for name in sorted(self.public_names(source_module)):
                        yield name, self.member(source_module, name, module, stmt)
                else:
                    yield alias.asname or alias.name, self.member(source_module, alias.name, module, stmt)

    def refuse_names_of_other_files(self) -> None:
        """Refuse a name that a file uses and only another file binds, which is a NameError in Python."""
        everything = [self.main, *self.modules.values()]
        for module in everything:
            if "*" in module.names:
                continue  # A star import of a standard module may bind it.
            for name, node in module.free.items():
                if name in module.names or hasattr(builtins, name):
                    continue
                other = next((m for m in everything if name in m.names), None)
                if other is not None:
                    raise module.refusal(node, f"'{name}' is not defined in this file, only in {other.path.name}")

    def choose_names(self) -> None:
        """Give each name a file binds one that means nothing else in the merged text."""
        everything = [self.main, *self.modules.values()]
        taken = {name for m in everything for name in {*m.names, *m.nested, *m.free}}
        outside: dict[str, tuple[_Outside, _Module]] = {}
        for module in everything:
            for binding in module.names.values():
                if isinstance(binding, _Outside):
                    first = outside.setdefault(binding.name, (binding, module))
                    if first[0] != binding or any(binding.name in m.free for m in everything):
                        raise module.refusal(
                            module.tree.body[0], f"'{binding.name}' stands for different things in two files"
                        )
        for module in everything:
            for name, binding in list(module.names.items()):
                if binding != _Own(module.name, name):
                    continue
                assert isinstance(binding, _Own)
                used = name in outside or any(name in m.free for m in everything)
                if module is not self.main:
                    used = used or name == "main"
                    for other in (m for m in everything if m is not module):
                        used = used or name in other.nested or other.names.get(name, binding) != binding
                if not used:
                    self.final[binding] = name
                    continue
                prefix = module.path.stem if module is self.main else module.name.replace(".", "_")
                chosen = f"{prefix}_{name.lstrip('_')}"
                while chosen in taken:
                    chosen += "_"
                taken.add(chosen)
                self.final[binding] = chosen

    def merge(self) -> MergedSource:
        """Return the program as one text."""
        for module, stmt, name in self.wanted:
            if name not in self.modules:
                raise module.refusal(stmt, f"only `if TYPE_CHECKING:` imports '{name}'; import it at run time too")
        everything = [self.main, *self.modules.values()]
        for module in everything:
            self.bind(module)
        finders = [_Names(self, module) for module in everything]
        for module, finder in zip(everything, finders):
            finder.look()
            module.free.pop("__name__", None)
        self.refuse_names_of_other_files()
        self.choose_names()
        for module in everything:
            for stmt in (n for n in ast.walk(module.tree) if isinstance(n, ast.ImportFrom)):
                if self.local_imports(module, stmt):
                    for name, binding in self.imports(module, stmt):
                        if isinstance(binding, _Own) and binding in self.rebound:
                            raise module.refusal(
                                stmt,
                                f"'{name}' gets a new value in {self.rebound[binding]}, which this file would not see; "
                                f"import the module and write {binding.module}.{binding.name}",
                            )
        for finder in finders:
            finder.edit()
        self.share_future_annotations()
        text: list[str] = []
        origins: list[tuple[Path, int]] = []
        self.emit(self.main, text, origins)
        renamed = {
            new: own.name if own.module == "__main__" else f"{own.module}.{own.name}"
            for own, new in self.final.items()
            if new != own.name
        }
        return MergedSource("".join(text), origins, self.main.path, renamed)

    def share_future_annotations(self) -> None:
        """Give the merged text the `from __future__ import annotations` that only an imported file has."""

        def has(module: _Module) -> bool:
            return any(isinstance(s, ast.ImportFrom) and s.module == "__future__" for s in module.tree.body)

        body = self.main.tree.body
        if has(self.main) or not any(has(m) for m in self.modules.values()):
            return
        first = body[1] if ast.get_docstring(self.main.tree, clean=False) is not None else body[0]
        line = min([first.lineno, *(d.lineno for d in getattr(first, "decorator_list", []))])
        at = self.main.offsets()[line - 1]
        self.main.edits.append(_Edit(at, at, "from __future__ import annotations\n"))

    def emit(self, module: _Module, text: list[str], origins: list[tuple[Path, int]]) -> None:
        """Append a file with its edits, and before each import the files that it runs."""
        source = module.source.encode()
        if source and not source.endswith(b"\n"):
            source += b"\n"
        at = 0
        line = 1
        fresh = True  # The next character begins a line.

        def add(part: str, moves: bool) -> None:
            nonlocal line, fresh
            for piece in part.splitlines(keepends=True) if "\r" not in part else re.findall(r"[^\n]*\n|[^\n]+", part):
                if fresh:
                    origins.append((module.path, line))
                text.append(piece)
                fresh = piece.endswith("\n")
                line += moves and fresh

        for edit in sorted(module.edits):
            add(source[at : edit.start].decode(), True)
            for name in edit.files:
                self.emit(self.modules[name], text, origins)
            add(edit.text, False)
            line += source[edit.start : edit.end].count(b"\n")
            at = edit.end
        add(source[at:].decode(), True)


class _Names(ast.NodeVisitor):
    """Finds what each name of a file stands for: once to see which names clash, and once to edit the text."""

    def __init__(self, program: _Program, module: _Module) -> None:
        self._program = program
        self._module = module
        self._scopes: list[_Scope] = []
        self._starts = module.offsets()
        self._editing = False
        self._inside: dict[int, str] | None = None  # New text for nodes of a string, which have no position.
        self._string_node: ast.expr | None = None  # The outermost string around the current node.
        self._in_type = False  # A string here holds a type.
        self._declared: dict[int, tuple[ast.AST, set[str]]] = {}  # Functions that set a name of another file.

    def look(self) -> None:
        self._visit_file()

    def edit(self) -> None:
        self._editing = True
        self._visit_file()
        for function, names in self._declared.values():
            self._declare(function, sorted(names))

    def _visit_file(self) -> None:
        self._scopes = [_Scope("module", set())]
        for stmt in self._module.tree.body:
            if self._replaced(stmt):
                continue
            self.visit(stmt)

    def _replaced(self, stmt: ast.stmt) -> bool:
        """Edit out a statement that the merged text does not need."""
        module, program = self._module, self._program
        files = tuple(module.inserted.get(id(stmt), ()))
        text = "pass"
        if module is not program.main and _is_main_guard(stmt):
            assert isinstance(stmt, ast.If)
            if stmt.orelse:
                raise module.refusal(stmt, "`else` after `if __name__ == '__main__':` is not supported in a module")
        elif program.local_imports(module, stmt):
            if isinstance(stmt, ast.Import) and (rest := [a for a in stmt.names if not program.is_local(a.name)]):
                text = ast.unparse(ast.Import(rest))
        elif _is_type_checking(stmt):
            assert isinstance(stmt, ast.If)
            local = [s for s in stmt.body if program.local_imports(module, s)]
            if len(local) < len(stmt.body) or stmt.orelse:
                for inner in local:
                    self._replace(inner, "pass")
                return False
        elif isinstance(stmt, ast.ImportFrom) and stmt.module == "__future__":
            if module is program.main:
                return True
        elif not (isinstance(stmt, ast.Assign) and ast.unparse(stmt.targets[0]) == "__all__"):
            return False
        self._replace(stmt, text, files)
        return True

    # The text.

    def _offset(self, line: int, column: int) -> int:
        return self._starts[line - 1] + column

    def _replace(self, node: ast.AST, text: str, files: tuple[str, ...] = ()) -> None:
        if not self._editing:
            return
        if self._inside is not None:
            self._inside[id(node)] = text
            return
        assert isinstance(node, (ast.expr, ast.stmt)) and node.end_lineno and node.end_col_offset is not None
        start = self._offset(node.lineno, node.col_offset)
        if files and node.col_offset:
            raise self._module.refusal(node, "an import of a module must stand on a line of its own")
        self._module.edits.append(_Edit(start, self._offset(node.end_lineno, node.end_col_offset), text, files))

    def _declare(self, function: ast.AST, names: list[str]) -> None:
        """Insert `global` at the start of a function."""
        assert isinstance(function, (ast.FunctionDef, ast.AsyncFunctionDef))
        body = function.body
        first = body[1] if len(body) > 1 and ast.get_docstring(function, clean=False) is not None else body[0]
        line = min([first.lineno, *(d.lineno for d in getattr(first, "decorator_list", []))])
        start = self._starts[line - 1]
        before = self._module.source.encode()[start : start + first.col_offset].decode()
        text = f"global {', '.join(names)}"
        at = start + first.col_offset
        self._module.edits.append(_Edit(at, at, f"{text}; " if before.strip() else f"{text}\n{before}"))

    def _string(self, node: ast.expr, held: ast.expr, quoted: bool) -> None:
        """Visit an expression whose names have no position, and replace the whole of it if one changes."""
        around, outermost = self._inside, self._string_node
        self._inside, self._string_node = {}, outermost or node
        self.generic_visit(held) if held is node else self.visit(held)
        changed, self._inside, self._string_node = self._inside, around, outermost
        if changed:
            text = ast.unparse(_Changed(changed).visit(held))
            self._replace(node, repr(text) if quoted else text)

    # Scopes.

    def _binding(self, name: str) -> _Binding | str | None:
        """Return what a name stands for: "local", a name of the file, or None if the file does not bind it."""
        for at, scope in enumerate(reversed(self._scopes)):
            if scope.kind == "module" or name in scope.globals:
                break
            if name in scope.bound and (scope.kind != "class" or at == 0):
                return "local"
        return self._module.names.get(name)

    def _function(self) -> ast.AST | None:
        """Return the function around the current node, or None at the top level."""
        return next((s.node for s in reversed(self._scopes) if s.kind == "function"), None)

    def _enter(self, kind: str, node: ast.AST, body: list[ast.AST], bound: set[str]) -> None:
        declared = {n for s in _scope_nodes(body) if isinstance(s, ast.Global) for n in s.names}
        outer = {n for s in _scope_nodes(body) if isinstance(s, ast.Nonlocal) for n in s.names}
        self._scopes.append(_Scope(kind, bound - declared - outer, declared, node))
        self._module.nested |= bound - declared
        for name in declared & bound:
            if isinstance(own := self._module.names.setdefault(name, _Own(self._module.name, name)), _Own):
                self._program.rebound.setdefault(own, f"a function of {self._module.path.name}")

    def visit_FunctionDef(self, node: ast.FunctionDef | ast.AsyncFunctionDef | ast.Lambda) -> None:
        arguments = node.args
        given = [*arguments.posonlyargs, *arguments.args, *arguments.kwonlyargs]
        given += [a for a in (arguments.vararg, arguments.kwarg) if a is not None]
        body: list[ast.AST] = [node.body] if isinstance(node, ast.Lambda) else list(node.body)
        for outer in [*arguments.defaults, *(d for d in arguments.kw_defaults if d is not None)]:
            self.visit(outer)
        parameters = [p.name for p in getattr(node, "type_params", [])]
        if parameters:
            self._scopes.append(_Scope("function", set(parameters)))
        if not isinstance(node, ast.Lambda):
            for decorator in node.decorator_list:
                self.visit(decorator)
            for annotation in [*(a.annotation for a in given), node.returns]:
                self._annotation(annotation)
            self._rename_definition(node)
        self._enter("function", node, body, _bound(body) | {a.arg for a in given})
        for part in body:
            self.visit(part)
        self._scopes.pop()
        if parameters:
            self._scopes.pop()

    visit_AsyncFunctionDef = visit_FunctionDef  # noqa: N815
    visit_Lambda = visit_FunctionDef  # noqa: N815

    def visit_ClassDef(self, node: ast.ClassDef) -> None:
        parameters = [p.name for p in getattr(node, "type_params", [])]
        if parameters:
            self._scopes.append(_Scope("function", set(parameters)))
        for outer in [*node.decorator_list, *node.bases, *node.keywords]:
            self.visit(outer)
        self._rename_definition(node)
        self._enter("class", node, list(node.body), _bound(list(node.body)))
        for stmt in node.body:
            self.visit(stmt)
        self._scopes.pop()
        if parameters:
            self._scopes.pop()

    def _rename_definition(self, node: ast.FunctionDef | ast.AsyncFunctionDef | ast.ClassDef) -> None:
        if not self._editing or (new := self._new_name(node, node.name)) in (None, node.name):
            return
        if isinstance(node, ast.ClassDef):
            raise self._module.refusal(node, f"another file of the program uses the name '{node.name}' of this class")
        start = self._offset(node.lineno, node.col_offset)
        found = re.compile(rb"(?:async\s+)?def\s+").match(self._module.source.encode(), start)
        assert found
        self._module.edits.append(_Edit(found.end(), found.end() + len(node.name.encode()), str(new)))

    def _new_name(self, node: ast.AST, name: str) -> str | None:
        """Return the name in the merged text, or None if the file does not bind it or it is a local."""
        binding = self._binding(name)
        if isinstance(binding, _File):
            raise self._module.refusal(node, f"the module '{name}' can only be used as `{name}.<name>`")
        if isinstance(binding, _Own):
            return self._program.final.get(binding, binding.name)
        return name if isinstance(binding, _Outside) else None

    def _comprehension(self, node: ast.ListComp | ast.SetComp | ast.DictComp | ast.GeneratorExp) -> None:
        self.visit(node.generators[0].iter)
        bound = {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}
        self._scopes.append(_Scope("comprehension", bound))
        self._module.nested |= bound
        for i, generator in enumerate(node.generators):
            self.visit(generator.target)
            if i:
                self.visit(generator.iter)
            for test in generator.ifs:
                self.visit(test)
        for part in [node.key, node.value] if isinstance(node, ast.DictComp) else [node.elt]:
            self.visit(part)
        self._scopes.pop()

    visit_ListComp = visit_SetComp = visit_DictComp = visit_GeneratorExp = _comprehension  # noqa: N815

    # Names.

    def _annotation(self, node: ast.expr | None) -> None:
        """Visit an annotation, which may be a string or hold one."""
        if node is None:
            return
        around, self._in_type = self._in_type, True
        self.visit(node)
        self._in_type = around

    def visit_Constant(self, node: ast.Constant) -> None:
        if not self._in_type or not isinstance(node.value, str):
            return
        try:
            held = ast.parse(node.value, mode="eval").body
        except SyntaxError:
            return
        self._string(node, held, quoted=True)

    def visit_Subscript(self, node: ast.Subscript) -> None:
        """Visit `dict[str, "Path"]`, whose strings are types wherever it stands, or an ordinary subscript."""
        generic = self._generic(node.value)
        if generic is None:
            self.generic_visit(node)
            return
        self.visit(node.value)
        around, self._in_type = self._in_type, generic != "Literal"
        if generic == "Annotated" and isinstance(node.slice, ast.Tuple):
            self.visit(node.slice.elts[0])
            self._in_type = False
            for note in node.slice.elts[1:]:
                self.visit(note)
        else:
            self.visit(node.slice)
        self._in_type = around

    def _generic(self, node: ast.expr) -> str | None:
        """Return the name of a generic type of Python or its standard library, or None."""
        base = node
        while isinstance(base, ast.Attribute):
            base = base.value
        if not isinstance(base, ast.Name):
            return None
        binding = self._binding(base.id)
        if binding is None:
            return base.id if node is base and base.id in _GENERIC_TYPES else None
        if not isinstance(binding, _Outside):
            return None
        full = binding.source + ast.unparse(node)[len(base.id) :]
        return full.rpartition(".")[2] if full.partition(".")[0] in ("typing", "collections") else None

    def visit_AnnAssign(self, node: ast.AnnAssign) -> None:
        self._annotation(node.annotation)
        self.visit(node.target)
        if ast.unparse(node.annotation).split(".")[-1].strip("'") == "TypeAlias":
            self._annotation(node.value)
        elif node.value is not None:
            self.visit(node.value)

    def visit_TypeAlias(self, node: ast.AST) -> None:
        self.visit(getattr(node, "name"))  # noqa: B009
        self._annotation(getattr(node, "value"))  # noqa: B009

    def visit_JoinedStr(self, node: ast.JoinedStr) -> None:
        if _FSTRINGS_LACK_POSITIONS:
            self._string(node, node, quoted=False)
        else:
            self.generic_visit(node)

    def visit_Name(self, node: ast.Name) -> None:
        if node.id == "__name__" and self._module is not self._program.main:
            self._replace(node, repr(self._module.name))
        elif self._binding(node.id) is None:
            self._module.free.setdefault(node.id, self._string_node or node)
        elif self._editing and (new := self._new_name(node, node.id)) not in (None, node.id):
            self._replace(node, str(new))

    def visit_Global(self, node: ast.Global) -> None:
        for name in node.names:
            if not isinstance(self._module.names.get(name), (_Own, type(None))):
                raise self._module.refusal(node, f"'{name}' is imported, so `global {name}` is not supported")
        if self._editing:
            new = [self._new_name(node, name) or name for name in node.names]
            if new != node.names:
                self._replace(node, f"global {', '.join(new)}")

    def visit_ExceptHandler(self, node: ast.ExceptHandler) -> None:
        self._refuse_rename(node)
        self.generic_visit(node)

    def generic_visit(self, node: ast.AST) -> None:
        if type(node).__name__ in ("MatchAs", "MatchStar", "MatchMapping"):
            self._refuse_rename(node)
        super().generic_visit(node)

    def _refuse_rename(self, node: ast.AST) -> None:
        """Refuse a binding whose name has no position, if the name must change."""
        for name in _targets(node) if self._editing else ():
            if self._new_name(node, name) not in (None, name):
                raise self._module.refusal(node, f"another file of the program uses the name '{name}'; use another")

    def visit_Attribute(self, node: ast.Attribute) -> None:
        parts: list[ast.Attribute] = []
        base: ast.expr = node
        while isinstance(base, ast.Attribute):
            parts.append(base)
            base = base.value
        binding = self._binding(base.id) if isinstance(base, ast.Name) else None
        if not isinstance(binding, _File):
            self.generic_visit(node)
            return
        assert isinstance(base, ast.Name)
        while parts and isinstance(binding, _File):
            part = parts.pop()
            binding = self._program.member(self._program.modules[binding.module], part.attr, self._module, part)
        if isinstance(binding, _File):
            raise self._module.refusal(node, f"the module '{ast.unparse(node)}' can only be used to read its names")
        assert isinstance(binding, (_Own, _Outside))
        new = binding.name if isinstance(binding, _Outside) else self._program.final.get(binding, binding.name)
        if isinstance(part.ctx, ast.Load):
            self._replace(part, new)
            return
        if isinstance(binding, _Outside) or isinstance(part.ctx, ast.Del):
            raise self._module.refusal(node, f"{ast.unparse(node)} cannot be changed from another file")
        self._program.rebound.setdefault(binding, self._module.path.name)
        if (function := self._function()) is not None and self._editing:
            self._declared.setdefault(id(function), (function, set()))[1].add(new)
        self._replace(part, new)


class _Changed(ast.NodeTransformer):
    """Puts new names in an expression."""

    def __init__(self, changed: dict[int, str]) -> None:
        self._changed = changed

    def visit(self, node: ast.AST) -> ast.AST:
        if id(node) in self._changed:
            return ast.parse(self._changed[id(node)], mode="eval").body
        self.generic_visit(node)
        return node


def merge_local_modules(path: Path, source: str) -> MergedSource | None:
    """Merge a program with the files beside it that it imports; return None if it imports none.

    Args:
        path: The program's file. Its directory is where Python looks first.
        source: The text of that file.

    Raises:
        UnsupportedFeatureError: The files cannot be merged with the same meaning.
    """
    program = _Program(path, source)
    try:
        ast.parse(source)
    except SyntaxError:
        return None  # The validator reports it.
    program.read(program.main)
    return program.merge() if program.modules or program.wanted else None
