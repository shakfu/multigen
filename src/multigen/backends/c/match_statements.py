"""Rewrite `match` as an if/elif chain, before the other rewrites run.

- The subject, and each part that a pattern reads more than once, is held in a name, so that tests of it
  narrow its type.
- A test that depends on a type is a call of `mgen_matches`, which `OptionalValues` replaces.
- Captures are assigned at the start of the body. A guard reads them, so a case with one assigns them in
  its test, as Python does.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Iterator
from typing import Any

from .inheritance import refusal
from .named_expressions import assigned_names
from .tuple_values import MATCHES, element_reads

# The kinds `mgen_matches` tests for, besides the names of types.
ANY, SEQUENCE, MAPPING = "any", "sequence", "mapping"
BUILTIN_TYPES = ("bool", "int", "float", "str", "list", "dict", "set", "tuple")

_Captures = dict[str, ast.expr]


def _kind(node: ast.AST) -> str:
    # The pattern classes do not exist in Python 3.9.
    return type(node).__name__


def _load(name: str) -> ast.Name:
    return ast.Name(name, ast.Load())


def _matches(value: ast.expr, kind: str | bool, *sizes: object) -> ast.expr:
    given: list[ast.expr] = [ast.Constant(part) for part in (kind, *sizes)]  # type: ignore[arg-type]
    return ast.Call(_load(MATCHES), [copy.deepcopy(value), *given], [])


def _bind(name: str, value: ast.expr) -> ast.expr:
    """Return a test that stores a value and holds."""
    return _matches(ast.NamedExpr(ast.Name(name, ast.Store()), value), ANY)


def _all(tests: list[ast.expr]) -> ast.expr:
    return tests[0] if len(tests) == 1 else ast.BoolOp(ast.And(), tests)


def _captured(pattern: Any) -> Iterator[str]:
    """Yield the names a pattern binds, once for each place."""
    if _kind(pattern) == "MatchOr":
        yield from _captured(pattern.patterns[0])
        return
    if _kind(pattern) in ("MatchAs", "MatchStar") and pattern.name:
        yield pattern.name
    for child in ast.iter_child_nodes(pattern):
        yield from _captured(child)


class _Match(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self._classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        self._shared = {name for n in ast.walk(tree) if isinstance(n, ast.Global) for name in n.names}
        self._count = 0
        self.changed = False

    def _name(self, kind: str) -> str:
        self._count += 1
        return f"__mgen_{kind}{self._count}_"

    def visit_Match(self, node: Any) -> list[ast.stmt]:
        self.generic_visit(node)
        self.changed = True
        guards = [case.guard for case in node.cases if case.guard]
        changing = assigned_names(guards) | {name for case in node.cases for name in _captured(case.pattern)}
        if any(isinstance(n, ast.Call) for guard in guards for n in ast.walk(guard)):
            changing |= self._shared
        made: list[ast.stmt] = []
        subject = self._subject(node.subject, changing, made)
        chain: list[ast.stmt] = []
        for at, case in reversed(list(enumerate(node.cases))):
            chain = self._case(case, subject, chain, last=at == len(node.cases) - 1)
        for stmt in [*made, *chain]:
            ast.fix_missing_locations(ast.copy_location(stmt, node) if not hasattr(stmt, "lineno") else stmt)
        return made + chain

    def _subject(self, subject: ast.expr, changing: set[str], made: list[ast.stmt]) -> ast.expr:
        """Return an expression that reads the subject; hold its value first unless it is a name no case changes."""
        if isinstance(subject, ast.Name) and subject.id not in changing:
            return subject
        if isinstance(subject, (ast.Tuple, ast.List)) and subject.elts:
            if not any(isinstance(e, ast.Starred) for e in subject.elts):
                return type(subject)([self._subject(e, changing, made) for e in subject.elts], ast.Load())
        name = self._name("subject")
        made.append(ast.copy_location(ast.Assign([ast.Name(name, ast.Store())], subject), subject))
        return _load(name)

    def _case(self, case: Any, subject: ast.expr, others: list[ast.stmt], last: bool) -> list[ast.stmt]:
        names = list(_captured(case.pattern))
        if again := next((name for name in names if names.count(name) > 1), ""):
            raise refusal(case.pattern, f"case {ast.unparse(case.pattern)} binds '{again}' twice")
        captures: _Captures = {}
        tests = self._tests(case.pattern, subject, captures)
        body: list[ast.stmt] = case.body
        if case.guard:
            tests += [_bind(name, value) for name, value in captures.items()] + [case.guard]
        else:
            stores = [ast.Assign([ast.Name(name, ast.Store())], value) for name, value in captures.items()]
            body = [*(ast.copy_location(store, case.pattern) for store in stores), *body]
        if tests:
            test = ast.copy_location(_all(tests), case.pattern)
            return [ast.copy_location(ast.If(test, body, others), case.pattern)]
        if not last and _kind(case.pattern) == "MatchAs":
            raise refusal(case.pattern, f"case {ast.unparse(case.pattern)} matches everything, so it must be last")
        return body  # Python does not reach the other cases.

    def _tests(self, pattern: Any, value: ast.expr, captures: _Captures) -> list[ast.expr]:
        """Return the tests of a pattern on the value that an expression reads, and add its captures."""
        kind = _kind(pattern)
        if kind == "MatchAs":
            tests: list[ast.expr] = []
            if pattern.pattern is not None:
                value = self._held(value, tests)
                tests += self._tests(pattern.pattern, value, captures)
            if pattern.name:
                captures[pattern.name] = copy.deepcopy(value)
            return tests
        if kind == "MatchValue":
            return [ast.Compare(copy.deepcopy(value), [ast.Eq()], [pattern.value])]
        if kind == "MatchSingleton" and pattern.value is not None:
            tests = []
            value = self._held(value, tests)
            return [*tests, _matches(value, pattern.value)]
        if kind == "MatchSingleton":
            return [ast.Compare(copy.deepcopy(value), [ast.Is()], [ast.Constant(None)])]
        tests = []
        value = self._held(value, tests)
        if kind == "MatchOr":
            return tests + [self._either(pattern, value, captures)]
        if kind == "MatchSequence":
            return tests + self._sequence(pattern, value, captures)
        if isinstance(value, (ast.Tuple, ast.List)):
            raise refusal(pattern, f"{ast.unparse(value)} never matches {ast.unparse(pattern)}")
        if kind == "MatchMapping":
            return tests + self._mapping(pattern, value, captures)
        assert kind == "MatchClass", kind
        return tests + self._class(pattern, value, captures)

    def _held(self, value: ast.expr, tests: list[ast.expr]) -> ast.expr:
        """Return a name for a value that is read more than once."""
        if isinstance(value, (ast.Name, ast.Tuple, ast.List)):
            return value
        name = self._name("part")
        tests.append(_bind(name, value))
        return _load(name)

    def _either(self, pattern: Any, value: ast.expr, captures: _Captures) -> ast.expr:
        names = {name: self._name(name) for name in _captured(pattern)}
        choices: list[ast.expr] = []
        for choice in pattern.patterns:
            found: _Captures = {}
            tests = self._tests(choice, value, found)
            if set(found) != set(names):
                raise refusal(pattern, f"the alternatives of {ast.unparse(pattern)} bind different names")
            tests += [_bind(names[name], read) for name, read in found.items()]
            choices.append(_all(tests or [ast.Constant(True)]))
        captures.update({name: _load(held) for name, held in names.items()})
        return ast.BoolOp(ast.Or(), choices)

    def _sequence(self, pattern: Any, value: ast.expr, captures: _Captures) -> list[ast.expr]:
        parts = pattern.patterns
        starred = [at for at, part in enumerate(parts) if _kind(part) == "MatchStar"]
        if len(starred) > 1:
            raise refusal(pattern, f"{ast.unparse(pattern)} has more than one starred part")
        size = len(parts) - len(starred)
        tests: list[ast.expr] = []
        shape = ast.Tuple(
            [ast.Starred(_load("_"), ast.Load()) if at in starred else _load("_") for at in range(len(parts))],
            ast.Store(),
        )
        if isinstance(value, (ast.Tuple, ast.List)):
            given = value.elts
            if len(given) < size or (len(given) > size and not starred):
                raise refusal(pattern, f"{ast.unparse(value)} never matches {ast.unparse(pattern)}")
            reads = given
            if starred:
                end = starred[0] + len(given) - size
                rest = ast.List(given[starred[0] : end], ast.Load())
                reads = [*given[: starred[0]], rest, *given[end:]]
        else:
            tests.append(_matches(value, SEQUENCE, size, *(["at least"] if starred else [])))
            reads = element_reads(shape, value)
        for part, read in zip(parts, reads):
            if _kind(part) != "MatchStar":
                tests += self._tests(part, read, captures)
            elif part.name:
                captures[part.name] = read
        return tests

    def _mapping(self, pattern: Any, value: ast.expr, captures: _Captures) -> list[ast.expr]:
        if pattern.rest:
            raise refusal(pattern, f"{ast.unparse(pattern)}: `**{pattern.rest}` is not supported; copy the dict")
        tests = [_matches(value, MAPPING)]
        for key in pattern.keys:
            tests.append(ast.Compare(copy.deepcopy(key), [ast.In()], [copy.deepcopy(value)]))
        for key, part in zip(pattern.keys, pattern.patterns):
            read = ast.Subscript(copy.deepcopy(value), copy.deepcopy(key), ast.Load())
            tests += self._tests(part, read, captures)
        return tests

    def _class(self, pattern: Any, value: ast.expr, captures: _Captures) -> list[ast.expr]:
        name = ast.unparse(pattern.cls)
        if name in BUILTIN_TYPES and name not in self._classes:
            if pattern.kwd_attrs or len(pattern.patterns) > 1:
                raise refusal(pattern, f"{ast.unparse(pattern)}: {name}() takes one pattern")
            tests = [_matches(value, name)]
            return tests + [t for part in pattern.patterns for t in self._tests(part, value, captures)]
        if name not in self._classes:
            raise refusal(pattern, f"case {ast.unparse(pattern)} is only supported for the classes of the module")
        if self._is_namedtuple(name):
            tests = [_matches(value, name)]
        else:
            tests = [ast.Call(_load("isinstance"), [copy.deepcopy(value), _load(name)], [])]
        fields = self._positional(name) if pattern.patterns else []
        if len(pattern.patterns) > len(fields):
            raise refusal(
                pattern, f"{name}() accepts {len(fields)} positional patterns ({len(pattern.patterns)} given)"
            )
        attributes = [*fields[: len(pattern.patterns)], *pattern.kwd_attrs]
        if len(set(attributes)) < len(attributes):
            raise refusal(pattern, f"{ast.unparse(pattern)} has two patterns for one attribute")
        for field, part in zip(attributes, [*pattern.patterns, *pattern.kwd_patterns]):
            tests += self._tests(part, ast.Attribute(copy.deepcopy(value), field, ast.Load()), captures)
        return tests

    def _is_namedtuple(self, name: str) -> bool:
        return any(ast.unparse(base).split(".")[-1] == "NamedTuple" for base in self._classes[name].bases)

    def _positional(self, name: str) -> list[str]:
        """Return the attributes that positional patterns read: `__match_args__`, or the fields in order."""
        node = self._classes[name]
        for stmt in node.body:
            if isinstance(stmt, ast.Assign) and ast.unparse(stmt.targets[0]) == "__match_args__":
                return [str(e.value) for e in getattr(stmt.value, "elts", []) if isinstance(e, ast.Constant)]
        inherited = [f for base in node.bases if (b := ast.unparse(base)) in self._classes for f in self._positional(b)]
        decorator = next((d for d in node.decorator_list if "dataclass" in ast.unparse(d)), None)
        if decorator is None and not self._is_namedtuple(name):
            return inherited
        made: list[str] = []
        keyword_only = _has_option(decorator, "kw_only", True)
        for stmt in node.body:
            if not isinstance(stmt, ast.AnnAssign) or not isinstance(stmt.target, ast.Name):
                continue
            annotation = ast.unparse(stmt.annotation)
            if annotation.endswith("KW_ONLY"):
                keyword_only = True
            elif "ClassVar" not in annotation and not keyword_only:
                if not _has_option(stmt.value, "init", False) and not _has_option(stmt.value, "kw_only", True):
                    made.append(stmt.target.id)
        return inherited + [field for field in made if field not in inherited]


def _has_option(call: ast.expr | None, name: str, value: bool) -> bool:
    given = call.keywords if isinstance(call, ast.Call) else []
    return any(k.arg == name and isinstance(k.value, ast.Constant) and k.value.value is value for k in given)


def rewrite_matches(tree: ast.Module) -> bool:
    """Rewrite the module in place; report whether it has a `match`."""
    rewriter = _Match(tree)
    rewriter.visit(tree)
    return rewriter.changed
