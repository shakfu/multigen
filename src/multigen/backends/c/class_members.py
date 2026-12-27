"""Class attributes, properties, static and class methods, rewritten as functions, methods and constants.

- A static method becomes the function `C_m__static`. A class method becomes one such function per class it is called on.
- A property's getter becomes a method of its name, and its setter the method `P__set`.
- A class attribute that never changes and holds a scalar becomes the module constant `C_X__value`.
- Any other class attribute becomes a field of one instance, `mgen_statics`, which main() makes first.
- An attribute that an instance also assigns becomes a field that `__init__` sets first.

Reading an attribute through an instance becomes a call of a method named like it, as a subclass may redefine it.
Where a name is a member of one class and a field of another, the converter decides by the type of the object.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Iterator

from ..errors import UnsupportedFeatureError
from .enum_classes import ENUM_PREFIX
from .inheritance import NEUTRAL_BASES, Hierarchy, private_names, refusal
from .module_state import STATICS, STATICS_CLASS, literal_type, place_statics, rewrite_state
from .tuple_values import called

SETTER = "__set"


def _name(text: str, ctx: ast.expr_context | None = None) -> ast.Name:
    return ast.Name(text, ctx or ast.Load())


def _decorators(method: ast.FunctionDef) -> list[str]:
    return [ast.unparse(d) for d in method.decorator_list]


def _is_generated(node: ast.ClassDef) -> bool:
    """Report whether annotations in the body declare fields: a dataclass or NamedTuple."""
    shown = [ast.unparse(d.func if isinstance(d, ast.Call) else d) for d in node.decorator_list]
    return any(s.split(".")[-1] == "dataclass" for s in shown) or any(
        ast.unparse(b).split(".")[-1] == "NamedTuple" for b in node.bases
    )


def _attribute(node: ast.ClassDef, stmt: ast.stmt) -> tuple[str, ast.expr | None, ast.expr] | None:
    """Return the name, annotation and value of a class attribute, if a statement of the body binds one."""
    if isinstance(stmt, ast.Assign) and len(stmt.targets) == 1 and isinstance(stmt.targets[0], ast.Name):
        return stmt.targets[0].id, None, stmt.value
    if not isinstance(stmt, ast.AnnAssign) or stmt.value is None or not isinstance(stmt.target, ast.Name):
        return None
    kind = stmt.annotation
    text = ast.unparse(kind)
    if text.split("[")[0].split(".")[-1] == "ClassVar":
        return stmt.target.id, kind.slice if isinstance(kind, ast.Subscript) else None, stmt.value
    return None if _is_generated(node) else (stmt.target.id, kind, stmt.value)


class Members:
    """The class members of a module that are not plain fields or methods."""

    def __init__(self, tree: ast.Module) -> None:
        self.tree = tree
        self.hierarchy = Hierarchy(tree)
        self.static: dict[tuple[str, str], ast.FunctionDef] = {}
        self.of_class: dict[tuple[str, str], ast.FunctionDef] = {}
        self.properties: dict[tuple[str, str], ast.FunctionDef] = {}
        self.setters: dict[tuple[str, str], ast.FunctionDef] = {}
        self.attributes: dict[tuple[str, str], tuple[ast.expr | None, ast.expr]] = {}
        self.modules = {
            (a.asname or a.name).split(".")[0]
            for n in ast.walk(tree)
            if isinstance(n, (ast.Import, ast.ImportFrom))
            for a in n.names
        }
        for name, node in self.hierarchy.classes.items():
            self._collect(name, node)
        self.changed = bool(self.static or self.of_class or self.properties or self.attributes)
        self.getters: set[str] = {x for _, x in (*self.properties, *self.attributes)}
        self._lifted: dict[tuple[str, str], ast.FunctionDef] = {}
        self._forwarded: set[tuple[str, str]] = set()  # (root, method) called on an instance
        self._read: set[tuple[str, str]] = set()  # (root, attribute) read through an instance

    def _collect(self, name: str, node: ast.ClassDef) -> None:
        body: list[ast.stmt] = []
        for stmt in node.body:
            if (found := _attribute(node, stmt)) is not None:
                if found[0] not in ("__slots__", "__match_args__"):
                    self.attributes[name, found[0]] = found[1:]
                continue
            kinds = _decorators(stmt) if isinstance(stmt, ast.FunctionDef) else []
            if isinstance(stmt, ast.FunctionDef) and kinds:
                if "staticmethod" in kinds or "classmethod" in kinds:
                    if len(kinds) > 1:
                        raise refusal(stmt, f"{name}.{stmt.name}() has two decorators, which is not supported")
                    stmt.decorator_list = []
                    (self.static if kinds == ["staticmethod"] else self.of_class)[name, stmt.name] = stmt
                    continue
                if "property" in kinds:
                    stmt.decorator_list = [d for d in stmt.decorator_list if ast.unparse(d) != "property"]
                    self.properties[name, stmt.name] = stmt
                elif kinds == [f"{stmt.name}.setter"]:
                    stmt.decorator_list = []
                    self.setters[name, stmt.name] = stmt
                    stmt.name += SETTER
            body.append(stmt)
        if len(body) < len(node.body) or any(c == name for c, _ in self.properties):
            foreign = [
                b for b in map(ast.unparse, node.bases) if b not in NEUTRAL_BASES | self.hierarchy.classes.keys()
            ]
            if foreign:
                raise refusal(node, f"'{name}' inherits from {foreign[0]}, so its class members are not supported")
        node.body = body or [ast.copy_location(ast.Pass(), node)]

    # Which class a name belongs to

    def root(self, name: str) -> str:
        return self.hierarchy.line(name)[-1]

    def tree_of(self, name: str) -> list[str]:
        root = self.root(name)
        return [root, *self.hierarchy.subclasses(root)]

    def owner(self, table: dict[tuple[str, str], object], name: str, member: str) -> str | None:
        """Return the nearest class of the line of `name` that has `member` in `table`."""
        return next((c for c in self.hierarchy.line(name) if (c, member) in table), None)

    def declaring(self, name: str, attribute: str) -> list[str]:
        """Return the classes of a hierarchy that give an attribute a value."""
        return [c for c in self.tree_of(name) if (c, attribute) in self.attributes]

    def rewrite(self, set_first: list[ast.stmt]) -> None:
        """Rewrite the module in place; `set_first` holds the statements that set its variables."""
        from .converter import _fold_constant

        self.fields = self._plain_fields()
        self._find_changed()
        known: dict[str, object] = {}
        self.values: dict[tuple[str, str], ast.expr] = {}  # How to read each attribute.
        placed: dict[str, list[ast.stmt]] = {}
        state: list[ast.stmt] = []
        for stmt in self.tree.body:
            if any(stmt is s for s in set_first):
                state.append(stmt)
                continue
            if isinstance(stmt, (ast.Assign, ast.AnnAssign)) and stmt.value is not None:
                target = stmt.target if isinstance(stmt, ast.AnnAssign) else stmt.targets[0]
                try:
                    known[ast.unparse(target)] = _fold_constant(stmt.value, known)
                except UnsupportedFeatureError:  # The converter reports it.
                    pass
            if not isinstance(stmt, ast.ClassDef):
                continue
            for (name, attribute), (annotation, value) in self.attributes.items():
                if name != stmt.name:
                    continue
                value = _Uses(self, name, class_scope=True).visit(copy.deepcopy(value))
                self.attributes[name, attribute] = (annotation, value)
                constant = f"{name}_{attribute}__value"
                try:
                    folded = _fold_constant(value, known)
                except UnsupportedFeatureError:
                    folded = None
                if folded is not None and (name, attribute) not in self.altered:
                    kind = type(folded).__name__
                    if annotation is not None and ast.unparse(annotation).strip("'\"") != kind:
                        raise refusal(
                            value, f"{name}.{attribute} is annotated {ast.unparse(annotation)} but holds a {kind}"
                        )
                    known[constant] = folded
                    self.attributes[name, attribute] = (_name(kind), value)
                    placed.setdefault(name, []).append(ast.Assign([_name(constant, ast.Store())], value))
                    self.values[name, attribute] = _name(constant)
                    continue
                if annotation is None:
                    given = [
                        self.attributes[c, attribute][0]
                        for c in self.hierarchy.line(name)[1:]
                        if (c, attribute) in self.attributes
                    ]
                    annotation = next((g for g in given if g is not None), None)
                    annotation = annotation or literal_type(value, lambda v: _fold_constant(v, known))
                    self.attributes[name, attribute] = (annotation, value)
                field = ast.Attribute(_name("self"), f"{name}_{attribute}", ast.Store())
                state.append(
                    ast.AnnAssign(field, copy.deepcopy(annotation), value, 0)
                    if annotation is not None
                    else ast.Assign([field], value)
                )
                state[-1] = ast.fix_missing_locations(ast.copy_location(state[-1], value))
                self.values[name, attribute] = ast.Attribute(_name(STATICS), f"{name}_{attribute}", ast.Load())
        self._set_defaults()
        for i, stmt in enumerate(self.tree.body):
            if isinstance(stmt, ast.ClassDef):
                for method in stmt.body:
                    _Uses(self, stmt.name, method=method).visit(method)
                continue
            self.tree.body[i] = _Uses(self, "").visit(stmt)
            state = [self.tree.body[i] if s is stmt else s for s in state]
        self._add_methods()
        self._place(placed, state)

    def _plain_fields(self) -> dict[str, set[str]]:
        """Return the fields that each hierarchy's instances have, by its root."""
        found: dict[str, set[str]] = {}
        for name, node in self.hierarchy.classes.items():
            own = found.setdefault(self.root(name), set())
            own |= {s.target.id for s in node.body if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)}
            for sub in ast.walk(node):
                if (
                    isinstance(sub, ast.Attribute)
                    and isinstance(sub.ctx, ast.Store)
                    and ast.unparse(sub.value) == "self"
                ):
                    if not any((c, sub.attr) in self.properties for c in self.tree_of(name)):
                        own.add(sub.attr)
        for func in ast.walk(self.tree):  # t.x = 1 makes a field of a class attribute too.
            if isinstance(func, ast.FunctionDef):
                types = self.types(func)
                for sub in ast.walk(func):
                    if (
                        isinstance(sub, ast.Attribute)
                        and isinstance(sub.ctx, ast.Store)
                        and isinstance(sub.value, ast.Name)
                    ):
                        if holder := types.get(sub.value.id):
                            if self.owner(self.attributes, holder, sub.attr):  # type: ignore[arg-type]
                                found[self.root(holder)].add(sub.attr)
        for name, attribute in self.attributes:
            if attribute in found[self.root(name)]:
                node = self.hierarchy.classes[name]
                if len(self.declaring(name, attribute)) > 1 or _is_generated(node):
                    raise refusal(
                        node, f"'{attribute}' is a class attribute of '{name}' and also set on instances here"
                    )
        for name, member in self.properties:
            if member in found[self.root(name)]:
                raise refusal(self.properties[name, member], f"'{member}' is a property of '{name}' and also a field")
        return found

    def types(self, func: ast.FunctionDef) -> dict[str, str]:
        """Return the class of each parameter or local of a function whose binding shows it."""
        kinds: dict[str, set[str]] = {}

        def bind(name: str, kind: ast.expr | None) -> None:
            text = ast.unparse(kind).strip("'\"").removesuffix(" | None") if kind is not None else ""
            kinds.setdefault(name, set()).add(text)

        for node in ast.walk(func):
            if isinstance(node, ast.arg):
                bind(node.arg, node.annotation)
            elif isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
                bind(node.target.id, node.annotation)
            elif isinstance(node, ast.Assign) and len(node.targets) == 1 and isinstance(node.targets[0], ast.Name):
                bind(node.targets[0].id, node.value.func if isinstance(node.value, ast.Call) else None)
        stores = [n.id for n in ast.walk(func) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)]
        known = {n: k.copy().pop() for n, k in kinds.items() if len(k) == 1}
        counted = {n: 1 for n in known}
        return {n: k for n, k in known.items() if k in self.hierarchy.classes and stores.count(n) <= counted[n]}

    def _find_changed(self) -> None:
        """Find the attributes that are assigned through a class."""
        self.altered: set[tuple[str, str]] = set()
        scopes: list[tuple[str, ast.AST]] = [("", s) for s in self.tree.body if not isinstance(s, ast.ClassDef)]
        scopes += [(n, s) for n, node in self.hierarchy.classes.items() for s in node.body]
        scopes += [(n, m) for (n, _), m in (*self.static.items(), *self.of_class.items())]
        for name, scope in scopes:
            for node in ast.walk(scope):
                if not isinstance(node, ast.Attribute) or isinstance(node.ctx, ast.Load):
                    continue
                holder = self.class_named(node.value, name)
                if holder is None:
                    continue
                if isinstance(node.ctx, ast.Del) or (holder, node.attr) not in self.attributes:
                    raise refusal(
                        node, f"{ast.unparse(node)}: assign to an attribute of the class whose body defines it"
                    )
                if node.attr in self.fields[self.root(holder)]:
                    raise refusal(node, f"'{node.attr}' is set on the class '{holder}' and on its instances")
                self.altered.add((holder, node.attr))

    def class_named(self, value: ast.expr, inside: str) -> str | None:
        """Return the class that `C`, `cls`, `type(self)` or `self.__class__` names."""
        text = ast.unparse(value)
        if text in self.hierarchy.classes:
            return text
        if inside and text == "cls":
            return inside
        if inside and text in ("type(self)", "self.__class__") and not self.hierarchy.subclasses(inside):
            return inside
        return None

    def _set_defaults(self) -> None:
        """Make `__init__` set each class attribute that instances also assign."""
        for name in reversed(self.hierarchy.classes):
            node = self.hierarchy.classes[name]
            own = [x for c, x in self.attributes if c == name and x in self.fields[self.root(name)]]
            if not own:
                continue
            init = next((s for s in node.body if isinstance(s, ast.FunctionDef) and s.name == "__init__"), None)
            if init is None:
                init = self._inherited_init(name, node)
                node.body = [init, *(s for s in node.body if not isinstance(s, ast.Pass))]
                self._call_from_subclasses(name)
            first: list[ast.stmt] = []
            for x in own:
                kind, value = self.attributes[name, x]
                field = ast.Attribute(_name("self"), x, ast.Store())
                read = copy.deepcopy(self.values[name, x])
                first.append(ast.AnnAssign(field, copy.deepcopy(kind), read, 0) if kind else ast.Assign([field], read))
                ast.fix_missing_locations(ast.copy_location(first[-1], value))
            init.body[:0] = first

    def _call_from_subclasses(self, name: str) -> None:
        """Make the subclasses' own constructors call the one that a class did not have before."""
        for c in self.hierarchy.subclasses(name):
            init = self.hierarchy.methods(c).get("__init__")
            base = self.hierarchy.base[c]
            if init is None or self.hierarchy.owner(base, "__init__") is not None:
                continue
            above = ast.Attribute(ast.Call(_name("super"), [], []), "__init__", ast.Load())
            call = ast.Expr(ast.Call(above, [], []))
            if not any(ast.unparse(s) == ast.unparse(call) for s in init.body):
                init.body.insert(0, ast.fix_missing_locations(ast.copy_location(call, init)))

    def _inherited_init(self, name: str, node: ast.ClassDef) -> ast.FunctionDef:
        base = self.hierarchy.base.get(name)
        owner = self.hierarchy.owner(base, "__init__") if base else None
        args = ast.arguments([], [ast.arg("self")], None, [], [], None, [])
        body: list[ast.stmt] = [ast.Pass()]
        if owner:
            args = copy.deepcopy(self.hierarchy.methods(owner)["__init__"].args)
            above = ast.Attribute(ast.Call(_name("super"), [], []), "__init__", ast.Load())
            body = [ast.Expr(ast.Call(above, [_name(a.arg) for a in args.args[1:]], []))]
        made = ast.FunctionDef("__init__", args, body, [], ast.Constant(None))
        return ast.fix_missing_locations(ast.copy_location(made, node))

    # Uses

    def lifted(self, name: str, method: str) -> str:
        """Return the function that `name.method` calls, translated for that class."""
        owner = self.owner(self.static, name, method)  # type: ignore[arg-type]
        if owner is not None:
            source, holder = self.static[owner, method], owner
        else:
            owner = self.owner(self.of_class, name, method)  # type: ignore[arg-type]
            assert owner is not None
            source, holder = self.of_class[owner, method], name
        made_name = f"{holder}_{method}__static"
        if (holder, method) not in self._lifted:
            made = copy.deepcopy(source)
            made.name = made_name
            self._lifted[holder, method] = made
            if (owner, method) in self.of_class:
                if not made.args.args or made.args.args[0].arg != "cls":
                    raise refusal(source, f"The first parameter of the class method {name}.{method}() must be cls")
                del made.args.args[0]
            for sub in ast.walk(made):
                if called(sub) == "super":  # type: ignore[arg-type]
                    raise refusal(sub, f"super() in {name}.{method}(), which has no self, is not supported")
            _Uses(self, holder, method=made).visit(made)
        return made_name

    def is_lifted(self, name: str, method: str) -> bool:
        """Report whether a class's `method` is a static or class method."""
        line = self.hierarchy.line(name)
        return any((c, method) in self.static or (c, method) in self.of_class for c in line)

    def forward(self, name: str, method: str) -> None:
        """Give the hierarchy of a class a method that calls its static or class method."""
        self._forwarded.add((self.root(name), method))

    def read(self, name: str, attribute: str) -> None:
        """Give the hierarchy of a class a method that returns its class attribute."""
        self._read.add((self.root(name), attribute))

    def _add_methods(self) -> None:
        done: set[tuple[str, str]] = set()
        while pending := self._forwarded - done:
            done |= pending
            for root, method in sorted(pending):
                for name in self.tree_of(root):
                    if not self.is_lifted(name, method):
                        continue
                    if (name, method) in self.static or self.owner(self.of_class, name, method):  # type: ignore[arg-type]
                        self._add_forwarder(name, method)
        for root, attribute in sorted(self._read):
            for name in self.declaring(root, attribute):
                kind, value = self.attributes[name, attribute]
                if kind is None:
                    raise refusal(value, f"Annotate the class attribute {name}.{attribute}")
                body = ast.Return(copy.deepcopy(self.values[name, attribute]))
                args = ast.arguments([], [ast.arg("self")], None, [], [], None, [])
                made = ast.FunctionDef(attribute, args, [body], [], copy.deepcopy(kind))
                self.hierarchy.classes[name].body.append(ast.fix_missing_locations(ast.copy_location(made, value)))

    def _add_forwarder(self, name: str, method: str) -> None:
        target = self.lifted(name, method)
        source = next(f for f in self._lifted.values() if f.name == target)
        args = copy.deepcopy(source.args)
        call = ast.Call(_name(target), [_name(a.arg) for a in args.args], [])
        args.args.insert(0, ast.arg("self"))
        nothing = source.returns is None or ast.unparse(source.returns) == "None"
        body: ast.stmt = ast.Expr(call) if nothing else ast.Return(call)
        made = ast.FunctionDef(method, args, [body], [], copy.deepcopy(source.returns))
        self.hierarchy.classes[name].body.append(ast.fix_missing_locations(ast.copy_location(made, source)))

    def _place(self, placed: dict[str, list[ast.stmt]], state: list[ast.stmt]) -> None:
        body: list[ast.stmt] = []
        for stmt in self.tree.body:
            if isinstance(stmt, ast.ClassDef):
                body += [ast.fix_missing_locations(ast.copy_location(s, stmt)) for s in placed.get(stmt.name, [])]
            body.append(stmt)
        last = max(i for i, s in enumerate(body) if isinstance(s, ast.ClassDef))
        body[last + 1 : last + 1] = list(self._lifted.values())
        self.tree.body = body
        if state:
            place_statics(self.tree, state)


class _Uses(ast.NodeTransformer):
    """Rewrite the uses of class members in one function, or in the value of a class attribute."""

    def __init__(self, members: Members, name: str, method: ast.stmt | None = None, class_scope: bool = False) -> None:
        self._members = members
        self._name = name
        self._class_scope = class_scope
        self._types = members.types(method) if isinstance(method, ast.FunctionDef) else {}
        self._own = "" if class_scope or not name else "self"

    def visit_FunctionDef(self, node: ast.FunctionDef) -> ast.stmt:
        if not self._name:
            self._types = self._members.types(node)
        self.generic_visit(node)
        return node

    def visit_Name(self, node: ast.Name) -> ast.expr:
        members = self._members
        if self._class_scope and (self._name, node.id) in members.values:
            return ast.copy_location(copy.deepcopy(members.values[self._name, node.id]), node)
        if node.id == "cls" and self._name and isinstance(node.ctx, ast.Load):
            return ast.copy_location(_name(self._name), node)
        return node

    def _holder(self, value: ast.expr) -> str | None:
        """Return the class of an instance, '' where only its type tells, or None if it is no instance."""
        if isinstance(value, ast.Name):
            if value.id == self._own:
                return self._name
            if value.id in self._members.modules or value.id == STATICS:
                return None
            return self._types.get(value.id, "")
        if called(value) in self._members.hierarchy.classes:
            return called(value)
        if called(value) == "super":
            return self._members.hierarchy.base.get(self._name, "")
        return ""

    def _owner_of(self, holder: str, member: str) -> str | None:
        """Return a class whose hierarchy has `member` for every object it may be read from, or None if unclear."""
        members = self._members
        tables = (members.properties, members.attributes)
        if holder:
            line = members.tree_of(holder)
            return next((c for c in line if any((c, member) in t for t in tables)), None)
        for name, node in members.hierarchy.classes.items():
            own_method = any(isinstance(s, ast.FunctionDef) and s.name == member for s in node.body)
            if member in members.fields[members.root(name)] or (
                own_method and (name, member) not in members.properties
            ):
                return None
        return next((c for t in tables for c, m in t if m == member), None)

    def visit_Attribute(self, node: ast.Attribute) -> ast.expr:
        members = self._members
        if (name := members.class_named(node.value, self._name)) is not None:
            if node.attr == "__name__":
                return ast.copy_location(ast.Constant(name.removeprefix("__mgen_kw_").removeprefix(ENUM_PREFIX)), node)
            if owner := members.owner(members.attributes, name, node.attr):  # type: ignore[arg-type]
                made = copy.deepcopy(members.values[owner, node.attr])
                if isinstance(made, ast.Attribute):
                    made.ctx = node.ctx
                return ast.fix_missing_locations(ast.copy_location(made, node))
            if members.is_lifted(name, node.attr) or (name, node.attr) in members.properties:
                raise refusal(node, f"{ast.unparse(node)} is only supported in a call")
            self.generic_visit(node)
            return node
        if node.attr in members.getters and isinstance(node.ctx, ast.Load):
            holder = self._holder(node.value)
            shown = self._owner_of(holder, node.attr) if holder is not None else None
            if shown is not None and node.attr not in members.fields[members.root(shown)]:
                return self._get(node, holder or "", shown)
            if shown is None and holder is not None:  # The converter reads it by type.
                for c, x in members.attributes:
                    if x == node.attr and x not in members.fields[members.root(c)]:
                        members.read(c, x)
        self.generic_visit(node)
        return node

    def _get(self, node: ast.Attribute, holder: str, owner: str) -> ast.expr:
        """Return the value of a member read through an instance."""
        members = self._members
        declared = members.declaring(owner, node.attr)
        properties = [c for c in members.tree_of(owner) if (c, node.attr) in members.properties]
        if ast.unparse(node.value) == "self" and len(declared) == 1 and not properties:
            if declared[0] in members.hierarchy.line(holder):
                made = copy.deepcopy(members.values[declared[0], node.attr])
                return ast.fix_missing_locations(ast.copy_location(made, node))
        for c in {members.root(c) for c, x in members.attributes if x == node.attr} if not holder else {owner}:
            members.read(c, node.attr)
        self.generic_visit(node)
        return ast.copy_location(ast.Call(node, [], []), node)

    def visit_Call(self, node: ast.Call) -> ast.expr:
        members, func = self._members, node.func
        if isinstance(func, ast.Attribute):
            name = members.class_named(func.value, self._name)
            if name is not None and members.is_lifted(name, func.attr):
                node.func = ast.copy_location(_name(members.lifted(name, func.attr)), func)
            elif name is None and func.attr in {m for _, m in (*members.static, *members.of_class)}:
                holder = self._holder(func.value)
                for c, m in (*members.static, *members.of_class):
                    if m == func.attr and (not holder or members.root(holder) == members.root(c)):
                        members.forward(c, m)
            if isinstance(node.func, ast.Attribute) and node.func.attr in members.getters and name is None:
                owner = self._owner_of(self._holder(func.value) or "", func.attr)
                if owner is not None:
                    raise refusal(node, f"{ast.unparse(node)} calls the value of an attribute, which is not supported")
            if isinstance(node.func, ast.Attribute):
                node.func.value = self.visit(node.func.value)
            node.args = [self.visit(a) for a in node.args]
            node.keywords = [self.visit(k) for k in node.keywords]
            return node
        self.generic_visit(node)
        return node

    def _property(self, target: ast.expr) -> bool:
        """Report whether an assignment to `target` calls a setter; refuse one that has none."""
        if not isinstance(target, ast.Attribute):
            return False
        members = self._members
        if members.class_named(target.value, self._name) is not None or target.attr not in {
            x for _, x in members.properties
        }:
            return False
        holder = self._holder(target.value)
        owner = self._owner_of(holder, target.attr) if holder is not None else None
        if owner is None:
            return False
        if not any((c, target.attr) in members.setters for c in members.tree_of(owner)):
            raise refusal(target, f"{ast.unparse(target)}: the property has no setter, so Python raises AttributeError")
        return True

    def _set(self, target: ast.Attribute, value: ast.expr, stmt: ast.stmt) -> ast.stmt:
        if any(isinstance(n, ast.Call) for n in ast.walk(target.value)):
            raise refusal(stmt, f"{ast.unparse(stmt)}: bind the object to a variable first")
        func = ast.Attribute(self.visit(target.value), target.attr + SETTER, ast.Load())
        return ast.fix_missing_locations(ast.copy_location(ast.Expr(ast.Call(func, [value], [])), stmt))

    def visit_Assign(self, node: ast.Assign) -> ast.stmt:
        found = [t for t in node.targets if self._property(t)]
        if found and len(node.targets) == 1:
            assert isinstance(found[0], ast.Attribute)
            return self._set(found[0], self.visit(node.value), node)
        if found or any(self._property(n) for t in node.targets if isinstance(t, ast.Tuple) for n in t.elts):
            raise refusal(node, f"{ast.unparse(node)}: assign to a property in its own statement")
        self.generic_visit(node)
        return node

    def visit_AugAssign(self, node: ast.AugAssign) -> ast.stmt:
        if self._property(node.target):
            assert isinstance(node.target, ast.Attribute)
            read = copy.deepcopy(node.target)
            read.ctx = ast.Load()
            value = ast.copy_location(ast.BinOp(self.visit(read), node.op, self.visit(node.value)), node)
            return self._set(node.target, value, node)
        self.generic_visit(node)
        return node


def rewrite_members(tree: ast.Module) -> tuple[dict[str, set[str]], bool]:
    """Rewrite the class members of a module; return the methods that each class's attributes became, and whether
    `mgen_statics` exists.
    """
    state = rewrite_state(tree)
    if not any(_has_members(n) for n in tree.body if isinstance(n, ast.ClassDef)):
        if state:
            place_statics(tree, state)
        return {}, bool(state)
    private_names(tree)
    members = Members(tree)
    if members.changed or state:
        members.rewrite(state)
    getters: dict[str, set[str]] = {}
    for name, member in (*members.properties, *members.attributes):
        if member not in members.fields[members.root(name)]:
            getters.setdefault(name, set()).add(member)
    return getters, any(isinstance(s, ast.ClassDef) and s.name == STATICS_CLASS for s in tree.body)


def _has_members(node: ast.ClassDef) -> bool:
    return any(
        _attribute(node, s) is not None or (isinstance(s, ast.FunctionDef) and any(_member_decorators(s)))
        for s in node.body
    )


def _member_decorators(method: ast.FunctionDef) -> Iterator[bool]:
    for shown in _decorators(method):
        yield shown in ("staticmethod", "classmethod", "property") or shown.endswith(".setter")
