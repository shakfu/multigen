"""Class hierarchies: who inherits what, and the rewrites that make each conversion between classes a call.

A subclass's struct starts with its base's, so an instance converts to its base by a cast. The rewrites write a cast
as `mgen_up_Base(x)`, or as `mgen_down_Sub(x)` where isinstance() has shown that it holds. A method that a subclass
overrides is called through a dispatcher, which finds the class of an instance by the destroy function in its header.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Iterator, Sequence

from ..errors import SourceLocation, UnsupportedFeatureError
from .tuple_values import called

UP = "mgen_up_"
DOWN = "mgen_down_"
IS = "mgen_is_"
CLASS_NAME = "mgen_class_name"
TEXT = "mgen_text_"
# Bases that add nothing to a translated class.
NEUTRAL_BASES = frozenset({"ABC", "abc.ABC", "object"})


_ARITHMETIC = "add|sub|mul|matmul|truediv|floordiv|mod|pow|lshift|rshift|and|or|xor"
_TAKES_OTHER = re.compile(rf"__(?:[ri]?(?:{_ARITHMETIC})|eq|ne|lt|le|gt|ge)__")


def refusal(node: ast.AST, text: str) -> UnsupportedFeatureError:
    """Return an error that carries the line of a node."""
    return UnsupportedFeatureError(text, SourceLocation.from_ast_node(node))


def _is_docstring(stmt: ast.stmt) -> bool:
    return isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Constant)


def _is_abstract(method: ast.FunctionDef) -> bool:
    return any(ast.unparse(d) in ("abstractmethod", "abc.abstractmethod") for d in method.decorator_list)


def cast_to(expr: ast.expr) -> str:
    """Return the class a call made by these rewrites converts its argument to, else ''."""
    name = called(expr)
    return next((name[len(prefix) :] for prefix in (UP, DOWN) if name.startswith(prefix)), "")


def cast(prefix: str, name: str, value: ast.expr) -> ast.expr:
    """Return the call that converts `value` to the class `name`."""
    made = ast.Call(ast.Name(prefix + name, ast.Load()), [value], [])
    return ast.fix_missing_locations(ast.copy_location(made, value))


class Hierarchy:
    """The classes of a module and their bases."""

    def __init__(self, tree: ast.Module) -> None:
        """Record every class's base; refuse the forms of inheritance that are not translated."""
        self.classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        self.base: dict[str, str] = {}
        for name, node in self.classes.items():
            bases = [ast.unparse(b) for b in node.bases]
            known = [b for b in bases if b in self.classes]
            if not known:
                continue
            others = [b for b in bases if b not in self.classes and b not in NEUTRAL_BASES]
            if len(known) > 1 or others:
                raise refusal(node, f"'{name}' has the bases {', '.join(bases)}; only one base class is supported")
            if list(self.classes).index(known[0]) >= list(self.classes).index(name):
                raise refusal(node, f"'{name}' inherits from '{known[0]}', which is defined after it")
            self.base[name] = known[0]
        for name in self.base:
            root = self.classes[self.line(name)[-1]]
            if foreign := [b for b in map(ast.unparse, root.bases) if b not in NEUTRAL_BASES]:
                raise refusal(root, f"'{name}' inherits from '{root.name}', a {foreign[0]}, which is not supported")
        self._methods = {
            name: {m.name: m for m in node.body if isinstance(m, ast.FunctionDef)}
            for name, node in self.classes.items()
        }
        self._abstract = {
            (name, m.name) for name, methods in self._methods.items() for m in methods.values() if _is_abstract(m)
        }

    def line(self, name: str) -> list[str]:
        """Return a class and its bases, nearest first."""
        line = [name]
        while line[-1] in self.base:
            line.append(self.base[line[-1]])
        return line

    def subclasses(self, name: str) -> list[str]:
        """Return the classes that inherit from `name`, directly or not."""
        return [c for c in self.base if name in self.line(c)[1:]]

    def related(self, name: str) -> bool:
        """Report whether a class has a base or a subclass."""
        return name in self.base or name in self.base.values()

    def extends(self, name: str, base: str) -> bool:
        """Report whether `name` inherits from `base`."""
        return name in self.base and base in self.line(name)[1:]

    def common(self, names: set[str]) -> str:
        """Return the nearest class that all of `names` are or inherit from, else ''."""
        lines = [self.line(n) for n in names]
        return next((c for c in lines[0] if all(c in line for line in lines)), "") if lines else ""

    def methods(self, name: str) -> dict[str, ast.FunctionDef]:
        """Return the methods a class defines itself."""
        return self._methods.get(name, {})

    def owner(self, name: str, method: str) -> str | None:
        """Return the class whose definition of `method` an instance of `name` uses."""
        return next((c for c in self.line(name) if method in self.methods(c)), None)

    def is_abstract_method(self, name: str, method: str) -> bool:
        """Report whether a class defines a method as abstract."""
        return (name, method) in self._abstract

    def abstract_methods(self, name: str) -> list[str]:
        """Return the methods that keep Python from making an instance of a class."""
        names = {m for c in self.line(name) for m in self.methods(c)}
        return sorted(m for m in names if (self.owner(name, m), m) in self._abstract)

    def is_overridden(self, name: str, method: str) -> bool:
        """Report whether an instance held as `name` may use another definition of `method` than `name` does."""
        return method != "__init__" and any(method in self.methods(c) for c in self.subclasses(name))

    def implementations(self, name: str, method: str) -> dict[str, list[str]]:
        """Return the definitions of `method` that instances held as `name` use, with the classes that use each."""
        found: dict[str, list[str]] = {}
        for c in [name, *self.subclasses(name)]:
            owner = self.owner(c, method)
            if owner and not self.abstract_methods(c):
                found.setdefault(owner, []).append(c)
        return found

    def concrete(self, name: str) -> list[str]:
        """Return the classes an instance held as `name` may have."""
        return [c for c in [name, *self.subclasses(name)] if not self.abstract_methods(c)]

    def rewrite(self, tree: ast.Module) -> None:
        """Replace super(), Base.method(self), isinstance() and the name of a value's class, in place."""
        private_names(tree)
        for name in self.classes:
            self._methods[name] = {m.name: m for m in self._methods[name].values()}
        for name in self.classes:
            for method in self.methods(name).values():
                self._check_constructor(name, method)
                method.decorator_list = [d for d in method.decorator_list if not _is_abstract(method)]
                if _TAKES_OTHER.fullmatch(method.name) and len(method.args.args) == 2:
                    self._without_not_implemented(name, method)
                _Supers(self, name, method).visit(method)
                for node_left in ast.walk(method):
                    if getattr(node_left, "is_super", False):
                        raise refusal(node_left, "super() is only supported to call a method, as in super().m()")
        defined = {n.name for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.ClassDef))}
        if "isinstance" not in defined:
            _Narrowing(self).visit(tree)
        if "type" not in defined:
            _ClassNames().visit(tree)
        for name in self.classes:
            _FieldOrder(self, name).check()
            _FieldOrder(self, name).check_after_fields()

    def _without_not_implemented(self, name: str, method: ast.FunctionDef) -> None:
        """Declare `other: object` as an instance, and replace `return NotImplemented` for an operand of another class."""
        equality = method.name in ("__eq__", "__ne__")
        given = method.args.args[1]
        other = given.arg
        if given.annotation is not None and ast.unparse(given.annotation) == "object":
            given.annotation = ast.copy_location(ast.Name(self.line(name)[-1] if equality else name, ast.Load()), given)
        # Python then asks the other operand, which gives False if only instances of this class can be equal.
        # For the other operators the declared type leaves no way to get there.
        only = equality or (given.annotation is not None and ast.unparse(given.annotation) == name)
        body = [s for s in method.body if not _is_docstring(s)]
        first = body[0] if only and body else None
        negated = isinstance(first, ast.If) and ast.unparse(first.test) == f"not isinstance({other}, {name})"
        if isinstance(first, ast.If) and (negated or ast.unparse(first.test) == f"isinstance({other}, {name})"):
            rest = first.orelse or body[1:]
            other_way = first.body if negated else rest
            if [ast.unparse(s) for s in other_way[:1]] == ["return NotImplemented"]:
                if equality:
                    other_way[0].value = ast.copy_location(ast.Constant(False), other_way[0])  # type: ignore[attr-defined]
                else:
                    method.body = [*first.orelse, *body[1:]] if negated else first.body
        for node in ast.walk(method):
            if isinstance(node, ast.Name) and node.id == "NotImplemented":
                shown = "" if equality else f", with '{other}' declared as '{name}'"
                raise refusal(
                    node, f"NotImplemented is only supported after `if not isinstance({other}, {name}):`{shown}"
                )

    def _check_constructor(self, name: str, method: ast.FunctionDef) -> None:
        """Refuse an __init__ that leaves out its base's: the base's fields would not exist."""
        if method.name != "__init__" or name not in self.base:
            return
        base = self.owner(self.base[name], "__init__")
        if base is not None and not any(self._is_base_init(s, name) for s in method.body):
            raise refusal(method, f"__init__ of '{name}' does not call super().__init__() of '{base}' unconditionally")

    def _is_base_init(self, stmt: ast.stmt, name: str) -> bool:
        call = stmt.value if isinstance(stmt, ast.Expr) else None
        if not isinstance(call, ast.Call) or not isinstance(call.func, ast.Attribute) or call.func.attr != "__init__":
            return False
        return ast.unparse(call.func.value) in ("super()", *self.line(name)[1:])


class _PrivateNames(ast.NodeTransformer):
    """Give the names `__x` of a class the spelling Python gives them, so that a subclass has its own `__x`."""

    def __init__(self, name: str) -> None:
        self._prefix = f"_{name.removeprefix('__mgen_kw_').lstrip('_')}"

    def _spelled(self, name: str) -> str:
        private = name.startswith("__") and not name.endswith("__") and not name.startswith("__mgen_kw_")
        return self._prefix + name if private else name

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        self.generic_visit(node)
        node.attr = self._spelled(node.attr)
        return node

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.stmt:
        self.generic_visit(node)
        node.name = self._spelled(node.name)
        return node

    def visit_Name(self, node: ast.Name) -> ast.expr:
        node.id = self._spelled(node.id)
        return node


def private_names(tree: ast.Module) -> None:
    """Spell the private names of the classes that have a base or a subclass."""
    classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
    bases = {b: name for name, s in classes.items() for b in map(ast.unparse, s.bases) if b in classes}
    for name in {
        *bases,
        *bases.values(),
        *(n for n, s in classes.items() for b in s.bases if ast.unparse(b) in classes),
    }:
        _PrivateNames(name).visit(classes[name])


def is_set_later(value: ast.expr | None) -> bool:
    """Report whether a dataclass field has init=False and no default."""
    given = (
        {(k.arg or "").removeprefix("__mgen_kw_"): k.value for k in value.keywords}
        if isinstance(value, ast.Call)
        else {}
    )
    kept = given.get("init")
    return isinstance(kept, ast.Constant) and not kept.value and not {"default", "default_factory"} & given.keys()


class _FieldOrder:
    """Follows the construction of an instance of one class, to find a field that is read before it is set."""

    def __init__(self, hierarchy: Hierarchy, name: str) -> None:
        self._hierarchy = hierarchy
        self._name = name
        self._set: set[str] = set()
        self._running: list[str] = []
        methods = [m for c in hierarchy.line(name) for m in hierarchy.methods(c).values()]
        self._fields = {
            n.attr for m in methods for n in ast.walk(m) if isinstance(n, ast.Attribute) and self._is_own(n, ast.Store)
        }

    @staticmethod
    def _is_own(node: ast.AST, ctx: type[ast.expr_context]) -> bool:
        return isinstance(node, ast.Attribute) and isinstance(node.ctx, ctx) and ast.unparse(node.value) == "self"

    def check(self) -> None:
        """Raise if a method that __init__ calls reads a field that __init__ sets later."""
        if owner := self._hierarchy.owner(self._name, "__init__"):
            self._run(owner, "__init__")

    def check_after_fields(self) -> None:
        """Raise if __post_init__ of a dataclass leaves out a field with init=False, or reads one before it sets it."""
        late = {
            s.target.id: s
            for c in self._hierarchy.line(self._name)
            for s in self._hierarchy.classes[c].body
            if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name) and is_set_later(s.value)
        }
        if not late:
            return
        self._fields = set(late)
        if owner := self._hierarchy.owner(self._name, "__post_init__"):
            self._run(owner, "__post_init__")
        stores = self._hierarchy.methods(owner)["__post_init__"].body if owner else []
        sure = {ast.unparse(t) for s in stores for t in (s.targets if isinstance(s, ast.Assign) else [])}
        for name, stmt in late.items():
            if f"self.{name}" not in sure:
                raise refusal(
                    stmt, f"'{name}' has init=False and no default: set it in __post_init__ of '{self._name}'"
                )

    def _run(self, owner: str, method: str) -> None:
        if method in self._running and method not in ("__init__", "__post_init__"):
            return
        self._running.append(method)
        for stmt in self._hierarchy.methods(owner)[method].body:
            self._visit(stmt)
        self._running.pop()

    def _visit(self, node: ast.AST) -> None:
        if isinstance(node, (ast.Assign, ast.AnnAssign)):
            if node.value is not None:
                self._visit(node.value)
                for target in node.targets if isinstance(node, ast.Assign) else [node.target]:
                    self._visit(target)
            return
        for child in ast.iter_child_nodes(node):
            self._visit(child)
        if isinstance(node, ast.Attribute) and self._is_own(node, ast.Store):
            self._set.add(node.attr)
        elif isinstance(node, ast.Attribute) and self._is_own(node, ast.Load) and node.attr in self._fields - self._set:
            shown = ast.unparse(node)
            raise refusal(
                node, f"{shown} is read before __init__ of '{self._name}' sets it: Python raises AttributeError"
            )
        elif isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute):
            value, direct = node.func.value, getattr(node.func, "direct", False)
            if direct or ast.unparse(value) == "self":
                holder = cast_to(value) if direct else self._name
                if owner := self._hierarchy.owner(holder, node.func.attr):
                    self._run(owner, node.func.attr)


class _Supers(ast.NodeTransformer):
    """Rewrite super().m(...) and Base.m(self, ...) in one method as direct calls on the base part of self."""

    def __init__(self, hierarchy: Hierarchy, name: str, method: ast.FunctionDef) -> None:
        self._hierarchy = hierarchy
        self._name = name
        self._method = method

    def visit_Expr(self, node: ast.Expr) -> ast.stmt:
        call = node.value
        if ast.unparse(call) == "super().__init__()" and self._hierarchy.base.get(self._name) is None:
            return ast.copy_location(ast.Pass(), node)  # The base is object.
        base = self._hierarchy.base.get(self._name, "")
        if ast.unparse(call) == "super().__init__()" and self._hierarchy.owner(base, "__init__") is None:
            return ast.copy_location(ast.Pass(), node)
        self.generic_visit(node)
        return node

    def visit_Call(self, node: ast.Call) -> ast.expr:
        shown = ast.unparse(node)
        self.generic_visit(node)
        func = node.func
        if called(node) == "super":
            raise refusal(node, f"{shown} is only supported to call a method, as in super().m()")
        if not isinstance(func, ast.Attribute):
            return node
        args = node.args
        above = self._hierarchy.line(self._name)[1:]
        own = self._method.args.args[0].arg if self._method.args.args else ""
        if getattr(func.value, "is_super", False):
            target = above[0] if above else ""
        elif isinstance(func.value, ast.Name) and func.value.id in above and args and ast.unparse(args[0]) == own:
            target, args = func.value.id, args[1:]
        else:
            return node
        owner = self._hierarchy.owner(target, func.attr) if target else None
        if owner is None:
            raise refusal(node, f"{shown}: no base class of '{self._name}' defines {func.attr}()")
        if self._hierarchy.is_abstract_method(owner, func.attr):
            raise refusal(node, f"{shown} calls the abstract method of '{owner}'")
        part = cast(UP, target, ast.copy_location(ast.Name(own, ast.Load()), node))
        made = ast.Call(ast.Attribute(part, func.attr, ast.Load()), args, node.keywords)
        setattr(made.func, "direct", True)  # noqa: B010  # Python does not look for an override here.
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        if ast.unparse(node.value) == "super()":
            marker = ast.copy_location(ast.Name("super", ast.Load()), node)
            setattr(marker, "is_super", True)  # noqa: B010
            node.value = marker
            return node
        self.generic_visit(node)
        return node


class _ClassNames(ast.NodeTransformer):
    """Rewrite type(x).__name__ and x.__class__.__name__."""

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        self.generic_visit(node)
        held = node.value
        if node.attr != "__name__":
            return node
        if isinstance(held, ast.Call) and called(held) == "type" and len(held.args) == 1:
            value = held.args[0]
        elif isinstance(held, ast.Attribute) and held.attr == "__class__":
            value = held.value
        else:
            return node
        made = ast.Call(ast.Name(CLASS_NAME, ast.Load()), [value], [])
        return ast.fix_missing_locations(ast.copy_location(made, node))


def _tested(test: ast.expr) -> tuple[str, str] | None:
    """Return the name and class of `isinstance(name, Class)`, once rewritten."""
    if not isinstance(test, ast.Call) or not called(test).startswith(IS):
        return None
    value = test.args[0]
    while isinstance(value, ast.Call) and cast_to(value):  # An earlier test has converted it.
        value = value.args[0]
    value = value.target if isinstance(value, ast.NamedExpr) else value
    return (value.id, called(test)[len(IS) :]) if isinstance(value, ast.Name) else None


def _shown_by(test: ast.expr, holds: bool = True) -> dict[str, str]:
    """Return the class that each name has where a test holds, or where it fails."""
    if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
        return _shown_by(test.operand, not holds)
    if isinstance(test, ast.BoolOp) and isinstance(test.op, ast.And if holds else ast.Or):
        shown: dict[str, str] = {}
        for value in test.values:
            again = set(_bound_names([value]))
            shown = {k: v for k, v in shown.items() if k not in again} | _shown_by(value, holds)
        return shown
    found = _tested(test) if holds else None
    return dict([found]) if found else {}


class _Narrowing(ast.NodeTransformer):
    """Rewrite isinstance(), and convert a name to the class that a test has shown it to have."""

    def __init__(self, hierarchy: Hierarchy) -> None:
        self._hierarchy = hierarchy

    def visit_Call(self, node: ast.Call) -> ast.expr:
        self.generic_visit(node)
        if called(node) != "isinstance" or len(node.args) != 2:
            return node
        value, wanted = node.args
        names = wanted.elts if isinstance(wanted, ast.Tuple) else [wanted]
        if not names or not all(isinstance(n, ast.Name) and n.id in self._hierarchy.classes for n in names):
            raise refusal(node, f"{ast.unparse(node)} is only supported for the classes of the module")
        if len(names) > 1 and not isinstance(value, ast.Name):
            raise refusal(node, f"{ast.unparse(node)}: bind the value to a variable first")
        tests = [ast.Call(ast.Name(f"{IS}{ast.unparse(n)}", ast.Load()), [copy.deepcopy(value)], []) for n in names]
        made: ast.expr = tests[0] if len(tests) == 1 else ast.BoolOp(ast.Or(), list(tests))
        return ast.fix_missing_locations(ast.copy_location(made, node))

    def visit_BoolOp(self, node: ast.BoolOp) -> ast.expr:
        self.generic_visit(node)
        holds = isinstance(node.op, ast.And)
        for at, value in enumerate(node.values[:-1]):
            bound = set(_bound_names(node.values[at + 1 :]))
            if shown := {name: c for name, c in _shown_by(value, holds).items() if name not in bound}:
                rest = _Converted(shown)
                node.values[at + 1 :] = [rest.visit(v) for v in node.values[at + 1 :]]
        return node

    def visit_IfExp(self, node: ast.IfExp) -> ast.expr:
        self.generic_visit(node)
        node.body = _Converted(_shown_by(node.test)).visit(node.body)
        node.orelse = _Converted(_shown_by(node.test, False)).visit(node.orelse)
        return node

    def generic_visit(self, node: ast.AST) -> ast.AST:
        super().generic_visit(node)
        if isinstance(node, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
            self._narrow_after_filters(node)
            return node
        for field in ("body", "orelse"):
            block = getattr(node, field, None)
            if isinstance(block, list):
                self._narrow_after(block)
        if isinstance(node, (ast.If, ast.While)):
            _convert_block(node.body, _shown_by(node.test))
            if isinstance(node, ast.If):
                _convert_block(node.orelse, _shown_by(node.test, False))
        return node

    @staticmethod
    def _narrow_after_filters(node: ast.ListComp | ast.SetComp | ast.DictComp | ast.GeneratorExp) -> None:
        """Convert names in what a comprehension evaluates after a filter `if isinstance(...)`."""
        for at, generator in enumerate(node.generators):
            for index, test in enumerate(generator.ifs):
                convert = _Converted(_shown_by(test))
                generator.ifs[index + 1 :] = [convert.visit(t) for t in generator.ifs[index + 1 :]]
                for later in node.generators[at + 1 :]:
                    later.iter = convert.visit(later.iter)
                    later.ifs = [convert.visit(t) for t in later.ifs]
                for field in ("elt", "key", "value"):
                    if hasattr(node, field):
                        setattr(node, field, convert.visit(getattr(node, field)))

    @staticmethod
    def _narrow_after(block: list[ast.stmt]) -> None:
        """Convert names in the statements after `assert isinstance(...)` or `if not isinstance(...): return`."""
        for at, stmt in enumerate(block):
            shown: dict[str, str] = {}
            if isinstance(stmt, ast.Assert):
                shown = _shown_by(stmt.test)
            elif isinstance(stmt, ast.If) and not stmt.orelse:
                if isinstance(stmt.body[-1], (ast.Return, ast.Raise, ast.Continue, ast.Break)):
                    shown = _shown_by(stmt.test, False)
            if shown:
                rest = block[at + 1 :]
                _convert_block(rest, shown)
                block[at + 1 :] = rest


def _bound_names(nodes: Sequence[ast.AST]) -> Iterator[str]:
    for node in (n for top in nodes for n in ast.walk(top)):
        if isinstance(node, ast.Name) and not isinstance(node.ctx, ast.Load):
            yield node.id


def _convert_block(block: list[ast.stmt], shown: dict[str, str]) -> None:
    """Convert the names a test has shown the class of, unless the block binds them again."""
    if kept := {name: c for name, c in shown.items() if name not in set(_bound_names(block))}:
        block[:] = [_Converted(kept).visit(stmt) for stmt in block]


class _Converted(ast.NodeTransformer):
    """Replace each read of a name by its conversion to a class."""

    def __init__(self, shown: dict[str, str]) -> None:
        self._shown = shown

    def visit_Name(self, node: ast.Name) -> ast.expr:
        if node.id not in self._shown or not isinstance(node.ctx, ast.Load):
            return node
        return cast(DOWN, self._shown[node.id], node)

    def visit_Call(self, node: ast.Call) -> ast.expr:
        if cast_to(node) and isinstance(node.args[0], ast.Name):
            return node if node.args[0].id not in self._shown else cast(DOWN, self._shown[node.args[0].id], node)
        self.generic_visit(node)
        return node

    def generic_visit(self, node: ast.AST) -> ast.AST:
        if isinstance(node, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
            return self._comprehension(node)
        return super().generic_visit(node)

    def _comprehension(self, node: ast.ListComp | ast.SetComp | ast.DictComp | ast.GeneratorExp) -> ast.expr:
        bound = {n.id for g in node.generators for n in ast.walk(g.target) if isinstance(n, ast.Name)}
        outer = {name: c for name, c in self._shown.items() if name not in bound}
        ast.NodeTransformer.generic_visit(_Converted(outer), node)
        return node
