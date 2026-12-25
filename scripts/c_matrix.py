#!/usr/bin/env python3
"""Generate C backend programs from crossed tables, and test each against CPython.

Exit criterion 1 (docs/dev/c-exit-criteria.md): a program the C backend accepts must build and
match CPython's stdout and exit status. Per-row fixtures cover one form per feature, so they miss
bugs that need one type in one context. Two suites cross the tables:

- flow: each value type and form, stored in each slot type through each storing context;
- ops: each operator, builtin and method, over each operand type and form.

Each program runs under CPython and through the pipeline. The script reports each accepted program
that fails to build, or whose stdout or success differs from CPython's.

Usage: scripts/c_matrix.py [--suite flow|ops|all] [--out DIR] [--jobs N] [--filter SUBSTRING]
"""

import argparse
import itertools
import logging
import os
import shutil
import subprocess
import sys
import tempfile
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(REPO_ROOT / "src"))

SCALARS = ("int", "float", "bool", "str")
LITERALS = {
    "int": ("3", "4"),
    "float": ("2.5", "3.5"),
    "bool": ("True", "False"),
    "str": ('"ab"', '"cd"'),
    "list[int]": ("[1, 2]",),
    "list[float]": ("[1.5, 2.5]",),
    "list[str]": ('["a", "b"]',),
    "dict[str, int]": ('{"a": 1}',),
    "dict[str, float]": ('{"a": 1.5}',),
    "set[int]": ("{1, 2}",),
    "list[bool]": ("[True, False]",),
    "dict[str, bool]": ('{"a": True}',),
    "dict[str, str]": ('{"a": "x"}',),
    "dict[str, list[int]]": ('{"a": [1, 2]}',),
}
DEFAULTS = {
    "int": "0",
    "float": "0.5",
    "bool": "False",
    "str": '"z"',
    "list[int]": "[0]",
    "list[float]": "[0.5]",
    "list[str]": '["z"]',
    "dict[str, int]": '{"a": 0}',
    "dict[str, float]": '{"a": 0.5}',
    "set[int]": "{0}",
    "list[bool]": "[False]",
    "dict[str, bool]": '{"a": False}',
    "dict[str, str]": '{"a": "z"}',
    "dict[str, list[int]]": '{"a": [0]}',
}
EXPRESSIONS = {
    "int": ("n: int = 2", "n + 1"),
    "float": ("x: float = 1.25", "x * 2.0"),
    "bool": ("n: int = 2", "n > 1"),
    "str": ('s: str = "ab"', 's + "c"'),
}
# (value type, slot type): every type into its own slot, plus the crossings a static target may conflate.
PAIRS = [(t, t) for t in LITERALS] + [
    ("int", "float"),
    ("bool", "float"),
    ("bool", "int"),
    ("int", "bool"),
    ("float", "int"),
    ("str", "int"),
    ("int", "str"),
    ("list[int]", "list[float]"),
    ("dict[str, int]", "dict[str, float]"),
    ("list[bool]", "list[int]"),
    ("list[int]", "list[bool]"),
    ("dict[str, int]", "dict[str, bool]"),
]


@dataclass(frozen=True)
class Value:
    """An expression of a type, with the statements and definitions it needs."""

    form: str
    type: str
    prelude: tuple[str, ...]
    expr: str
    helpers: tuple[str, ...] = ()


def values(value_type: str) -> list[Value]:
    """Return each form of a value of value_type."""
    lit = LITERALS[value_type][0]
    forms = [
        Value("literal", value_type, (), lit),
        Value("variable", value_type, (f"src: {value_type} = {lit}",), "src"),
        Value("call", value_type, (), "make()", (f"def make() -> {value_type}:\n    return {lit}",)),
        Value(
            "field",
            value_type,
            (f"box: Src = Src({lit})",),
            "box.v",
            (f"class Src:\n    def __init__(self, v: {value_type}) -> None:\n        self.v = v",),
        ),
        Value(
            "element_field",
            value_type,
            (f"boxes: list[Src] = [Src({lit})]",),
            "boxes[0].v",
            (f"class Src:\n    def __init__(self, v: {value_type}) -> None:\n        self.v = v",),
        ),
    ]
    if value_type in SCALARS:
        second = LITERALS[value_type][1]
        forms.append(Value("subscript", value_type, (f"pool: list[{value_type}] = [{lit}, {second}]",), "pool[0]"))
        setup, expr = EXPRESSIONS[value_type]
        forms.append(Value("expression", value_type, (setup,), expr))
    return forms


def observe(slot_type: str, name: str) -> str:
    """Return a statement that prints what a slot of slot_type holds."""
    if slot_type.startswith("list["):
        return f"print(len({name}), {name}[0])"
    if slot_type.startswith("dict["):
        return f'print(len({name}), {name}["a"])'
    if slot_type.startswith("set["):
        return f"print(len({name}), 1 in {name})"
    return f"print({name})"


def contexts(slot: str) -> dict[str, tuple[tuple[str, ...], tuple[str, ...]]]:
    """Return (helpers, main body) per context; `{E}` is the value, `{P}` its prelude."""
    d = DEFAULTS[slot]
    out = {
        "annotated": ((), ("{P}", f"dst: {slot} = {{E}}", observe(slot, "dst"))),
        "reassign": ((), ("{P}", f"dst: {slot} = {d}", "dst = {E}", observe(slot, "dst"))),
        "param": (
            (f"def take(p: {slot}) -> int:\n    {observe(slot, 'p')}\n    return 0",),
            ("{P}", "r: int = take({E})"),
        ),
        "return": (
            (f"def give() -> {slot}:\n    {{P}}\n    return {{E}}",),
            (f"dst: {slot} = give()", observe(slot, "dst")),
        ),
        "constructor": (
            (f"class Holder:\n    def __init__(self, v: {slot}) -> None:\n        self.v = v",),
            ("{P}", "h: Holder = Holder({E})", observe(slot, "h.v")),
        ),
        "field_store": (
            (f"class Holder:\n    def __init__(self, v: {slot}) -> None:\n        self.v = v",),
            ("{P}", f"h: Holder = Holder({d})", "h.v = {E}", observe(slot, "h.v")),
        ),
        "element_field_store": (
            (f"class Holder:\n    def __init__(self, v: {slot}) -> None:\n        self.v = v",),
            ("{P}", f"hs: list[Holder] = [Holder({d})]", "hs[0].v = {E}", observe(slot, "hs[0].v")),
        ),
        "method": (
            (
                "class Taker:\n    def __init__(self) -> None:\n        self.n = 0\n\n"
                f"    def take(self, p: {slot}) -> int:\n        {observe(slot, 'p')}\n        return self.n",
            ),
            ("{P}", "t: Taker = Taker()", "r: int = t.take({E})"),
        ),
        "list_literal": ((), ("{P}", f"xs: list[{slot}] = [{{E}}]", observe(slot, "xs[0]"))),
        "append": ((), ("{P}", f"xs: list[{slot}] = []", "xs.append({E})", observe(slot, "xs[0]"))),
        "list_store": ((), ("{P}", f"xs: list[{slot}] = [{d}]", "xs[0] = {E}", observe(slot, "xs[0]"))),
        "dict_literal": ((), ("{P}", f'd: dict[str, {slot}] = {{{{"k": {{E}}}}}}', observe(slot, 'd["k"]'))),
        "dict_store": ((), ("{P}", f"d: dict[str, {slot}] = {{{{}}}}", 'd["k"] = {E}', observe(slot, 'd["k"]'))),
        "conditional": (
            (),
            ("{P}", "flag: bool = True", f"dst: {slot} = {{E}} if flag else {d}", observe(slot, "dst")),
        ),
    }
    if slot in SCALARS:
        out["set_add"] = ((), ("{P}", f"bag: set[{slot}] = set()", "bag.add({E})", "print(len(bag), {E} in bag)"))
        out["fstring"] = ((), ("{P}", 'print(f"<{{E}}>")'))
        out["list_augment"] = ((), ("{P}", f"xs: list[{slot}] = [{d}]", "xs[0] += {E}", observe(slot, "xs[0]")))
        out["dict_augment"] = (
            (),
            ("{P}", f'd: dict[str, {slot}] = {{{{"k": {d}}}}}', 'd["k"] += {E}', observe(slot, 'd["k"]')),
        )
        out["negative_index"] = (
            (),
            ("{P}", f"xs: list[{slot}] = [{d}]", "xs.append({E})", observe(slot, "xs[-1]"), observe(slot, "xs[-2]")),
        )
    return out


def render(value: Value, slot: str, context: str) -> str:
    """Return the program for one combination."""
    helpers, body = contexts(slot)[context]
    prelude = "\n    ".join(value.prelude) or "pass"

    def fill(text: str) -> str:
        return text.replace("{P}", prelude).replace("{E}", value.expr).replace("{{", "{").replace("}}", "}")

    defs = list(value.helpers) + [fill(h) for h in helpers]
    lines = "\n    ".join(fill(b) for b in body)
    return "\n\n\n".join(defs + [f"def main() -> int:\n    {lines}\n    return 0"]) + (
        '\n\n\nif __name__ == "__main__":\n    main()\n'
    )


def flow_cases() -> list[tuple[str, str]]:
    """Return (name, source) for every storing combination."""
    out = []
    for value_type, slot in PAIRS:
        for value, context in itertools.product(values(value_type), contexts(slot)):
            if context == "fstring" and value_type != slot:
                continue
            name = f"{context}__{slot}__{value.form}_{value_type}"
            out.append((name, render(value, slot, context)))
    return out


# Operands per type: (left, right). The left int is negative, so // % and ** show Python's signs.
OPERANDS = {
    "int": ("-7", "2"),
    "float": ("-2.5", "0.5"),
    "bool": ("True", "False"),
    "str": ('"ab"', '"cd"'),
    "list[int]": ("[3, 1, 2]", "[5]"),
    "list[float]": ("[2.5, -1.5]", "[0.5]"),
    "list[str]": ('["b", "a"]', '["c"]'),
    "dict[str, int]": ('{"a": 1, "b": 2}', '{"c": 3}'),
    "set[int]": ("{1, 2}", "{2, 3}"),
    "list[bool]": ("[True, False]", "[True]"),
    "dict[str, str]": ('{"a": "x", "b": "y"}', '{"c": "z"}'),
    "dict[str, bool]": ('{"a": True, "b": False}', '{"c": True}'),
    "dict[str, list[int]]": ('{"a": [1], "b": [2, 3]}', '{"c": [4]}'),
}
# Extra right operands that reach a raise or a sign rule: zero divisors, a negative exponent.
EXTRA_RIGHT = {
    ("/", "int"): "0",
    ("//", "int"): "0",
    ("%", "int"): "0",
    ("/", "float"): "0.0",
    ("//", "float"): "0.0",
    ("%", "float"): "0.0",
    ("**", "int"): "(-2)",
}
NUMERIC = ("int", "float", "bool")


def operand(form: str, value_type: str, lit: str, tag: str) -> Value:
    """Return one operand: lit as a literal, variable, call, field, subscript or expression."""
    if form == "literal":
        return Value(form, value_type, (), lit)
    if form == "variable":
        return Value(form, value_type, (f"{tag}: {value_type} = {lit}",), tag)
    if form == "call":
        return Value(form, value_type, (), f"make_{tag}()", (f"def make_{tag}() -> {value_type}:\n    return {lit}",))
    if form == "field":
        cls = f"Box{tag.upper()}"
        return Value(
            form,
            value_type,
            (f"box_{tag}: {cls} = {cls}({lit})",),
            f"box_{tag}.v",
            (f"class {cls}:\n    def __init__(self, v: {value_type}) -> None:\n        self.v = v",),
        )
    if form == "subscript":
        return Value(form, value_type, (f"pool_{tag}: list[{value_type}] = [{lit}, {lit}]",), f"pool_{tag}[1]")
    # expression: the same value through an operation of its own type
    same = {"int": "{} + 0", "float": "{} * 1.0", "bool": "not (not {})", "str": '{} + ""'}[value_type]
    return Value(form, value_type, (f"{tag}_e: {value_type} = {lit}",), "(" + same.format(f"{tag}_e") + ")")


def forms(value_type: str) -> tuple[str, ...]:
    """Return the operand forms of value_type."""
    base = ("literal", "variable", "call", "field")
    return base + ("subscript", "expression") if value_type in SCALARS else base


def op_table() -> list[tuple[str, str, tuple[str, ...], str]]:
    """Return (name, template, operand types, result kind); the result kind is scalar or list."""
    pairs = list(itertools.product(SCALARS, SCALARS))
    table: list[tuple[str, str, tuple[str, ...], str]] = []
    for op in ("+", "-", "*", "/", "//", "%", "**"):
        table += [(op, f"{{a}} {op} {{b}}", pair, "scalar") for pair in pairs]
    table += [
        ("+", "{a} + {b}", ("list[int]", "list[int]"), "list"),
        ("+", "{a} + {b}", ("list[float]", "list[float]"), "list"),
        ("+", "{a} + {b}", ("list[str]", "list[str]"), "list"),
        ("+", "{a} + {b}", ("list[bool]", "list[bool]"), "list"),
        ("*", "{a} * {b}", ("list[int]", "int"), "list"),
    ]
    for op in ("==", "!=", "<", "<=", ">", ">="):
        table += [(op, f"{{a}} {op} {{b}}", pair, "scalar") for pair in pairs]
        if op not in ("==", "!="):
            table += [(op, f"{{a}} {op} {{b}}", ("list[int]", "list[int]"), "scalar")]
    for op in ("and", "or"):
        table += [(op, f"{{a}} {op} {{b}}", pair, "scalar") for pair in pairs]
    for op in ("in", "not in"):
        for pair in [
            ("int", "list[int]"),
            ("int", "set[int]"),
            ("str", "dict[str, int]"),
            ("str", "str"),
            ("float", "list[float]"),
            ("int", "list[float]"),
            ("str", "list[str]"),
            ("bool", "list[int]"),
            ("float", "list[int]"),
            ("float", "set[int]"),
            ("str", "list[int]"),
            ("bool", "list[bool]"),
            ("int", "list[bool]"),
            ("str", "dict[str, str]"),
            ("str", "dict[str, list[int]]"),
        ]:
            table.append((op, f"{{a}} {op} {{b}}", pair, "scalar"))
    for op in ("&", "|", "^", "<<", ">>"):
        table += [(op, f"{{a}} {op} {{b}}", pair, "scalar") for pair in itertools.product(("int", "bool"), repeat=2)]
    for name, template in (("neg", "-{a}"), ("pos", "+{a}"), ("not", "not {a}"), ("invert", "~{a}")):
        table += [(name, template, (t,), "scalar") for t in SCALARS]
    table += [("not", "not {a}", (t,), "scalar") for t in ("list[int]", "dict[str, int]", "set[int]")]
    table += [("truth", "1 if {a} else 0", (t,), "scalar") for t in OPERANDS]
    table += [
        ("len", "len({a})", (t,), "scalar") for t in ("str", "list[int]", "list[str]", "dict[str, int]", "set[int]")
    ]
    table += [("abs", "abs({a})", (t,), "scalar") for t in NUMERIC]
    for fn in ("min", "max"):
        table += [(fn, f"{fn}({{a}}, {{b}})", pair, "scalar") for pair in pairs]
        table += [
            (f"{fn}_list", f"{fn}({{a}})", (t,), "scalar")
            for t in ("list[int]", "list[float]", "list[str]", "list[bool]")
        ]
    table += [("sum", "sum({a})", (t,), "scalar") for t in ("list[int]", "list[float]", "list[str]", "list[bool]")]
    table += [("round", "round({a})", (t,), "scalar") for t in NUMERIC]
    table += [("round2", "round({a}, 1)", (t,), "scalar") for t in NUMERIC]
    for fn in ("int", "float", "str", "bool"):
        table += [(f"{fn}_of", f"{fn}({{a}})", (t,), "scalar") for t in SCALARS]
    lists = {"list[int]": "int", "list[float]": "float", "list[str]": "str", "list[bool]": "bool"}
    table += [("sorted", "sorted({a})", (t,), "list") for t in lists]
    table += [("sorted_reverse", "sorted({a}, reverse=True)", (t,), "list") for t in lists]
    for op in ("==", "!="):
        table += [(op, f"{{a}} {op} {{b}}", pair, "scalar") for pair in itertools.product(lists, repeat=2)]
    for method in ("index", "count"):
        table += [
            (f"list_{method}", f"{{a}}.{method}({{b}})", pair, "scalar") for pair in itertools.product(lists, SCALARS)
        ]
    table += [("pop", "{a}.pop()", (t,), "scalar") for t in lists]
    table += [("pop_at", "{a}.pop({b})", pair, "scalar") for pair in itertools.product(lists, SCALARS)]
    for held in ("dict[str, int]", "dict[str, str]", "dict[str, bool]", "dict[str, list[int]]"):
        table += [("dict_pop", "{a}.pop({b})", (held, t), "scalar") for t in SCALARS]
        table += [("dict_pop_default", '{a}.pop("b", {b})', (held, t), "scalar") for t in (*SCALARS, "list[int]")]
        table += [("dict_get", '{a}.get("b", {b})', (held, t), "scalar") for t in (*SCALARS, "list[int]")]
        table += [("dict_get_missing", '{a}.get("z", {b})', (held, t), "scalar") for t in (*SCALARS, "list[int]")]
        table += [("setdefault", '{a}.setdefault("z", {b})', (held, t), "scalar") for t in SCALARS]
    table += [
        ("upper", "{a}.upper()", ("str",), "scalar"),
        ("strip", "{a}.strip()", ("str",), "scalar"),
        ("find", "{a}.find({b})", ("str", "str"), "scalar"),
        ("count", "{a}.count({b})", ("str", "str"), "scalar"),
        ("startswith", "{a}.startswith({b})", ("str", "str"), "scalar"),
        ("replace", '{a}.replace({b}, "x")', ("str", "str"), "scalar"),
        ("split", "{a}.split()", ("str",), "list"),
        ("join", '"-".join({a})', ("list[str]",), "scalar"),
        ("index", "{a}[{b}]", ("list[int]", "int"), "scalar"),
        ("index", "{a}[{b}]", ("list[float]", "int"), "scalar"),
        ("index", "{a}[{b}]", ("str", "int"), "scalar"),
        ("index", "{a}[{b}]", ("list[int]", "bool"), "scalar"),
        ("index", "{a}[{b}]", ("dict[str, int]", "str"), "scalar"),
        ("index", "{a}[{b}]", ("dict[str, str]", "str"), "scalar"),
        ("index", '{a}["b"][{b}]', ("dict[str, list[int]]", "int"), "scalar"),
        ("index", "{a}[{b}]", ("list[bool]", "int"), "scalar"),
        ("slice", "{a}[1:]", ("list[int]",), "list"),
        ("slice", "{a}[1:]", ("str",), "scalar"),
        ("fstring", 'f"<{a}>"', ("int",), "scalar"),
        ("fstring", 'f"<{a}>"', ("float",), "scalar"),
        ("fstring", 'f"<{a}>"', ("bool",), "scalar"),
        ("fstring_spec", 'f"<{a:.2f}>"', ("float",), "scalar"),
        ("fstring_spec", 'f"<{a:.2f}>"', ("int",), "scalar"),
        ("fstring_spec", 'f"<{a:>4}>"', ("str",), "scalar"),
    ]
    return table


def ops_cases() -> list[tuple[str, str]]:
    """Return (name, source) per operation, operand forms and context.

    One operand varies over its forms while the other is a literal. The result is printed, and,
    when both operands are literals or variables, also bound to an unannotated name first.
    """
    out = []
    for name, template, types, kind in op_table():
        rights = [OPERANDS[types[1]][1]] if len(types) == 2 else [None]
        if len(types) == 2 and (extra := EXTRA_RIGHT.get((name, types[1]))):
            rights.append(extra)
        for right_lit in rights:
            combos: list[tuple[str, ...]] = [(f,) for f in forms(types[0])]
            if len(types) == 2:
                combos = [(f, "literal") for f in forms(types[0])] + [("literal", f) for f in forms(types[1])[1:]]
            for combo in combos:
                lits = (OPERANDS[types[0]][0], right_lit)
                ops = [operand(f, t, lit, tag) for f, t, lit, tag in zip(combo, types, lits, ("a", "b"))]
                # f-string templates keep their braces: {a:.2f} becomes {expr:.2f}.
                expr = template.replace("{a", "{$a") if name.startswith("fstring") else template
                expr = expr.replace("{a}", "$a").replace("{b}", "$b")
                for tag, op in zip("ab", ops):
                    expr = expr.replace(f"${tag}", op.expr)
                prelude = [line for op in ops for line in op.prelude]
                helpers = [h for op in ops for h in op.helpers]
                contexts_ = ["print", "bind"] if set(combo) <= {"literal", "variable"} else ["print"]
                for ctx in contexts_:
                    if kind == "list":
                        body = prelude + [f"r = {expr}", "print(len(r), r[0])"]
                    elif ctx == "bind":
                        body = prelude + [f"r = {expr}", "print(r)"]
                    else:
                        body = prelude + [f"print({expr})"]
                    label = "_".join(f"{t}-{f}" for t, f in zip(types, combo))
                    suffix = "" if right_lit == rights[0] else "__edge"
                    program = (
                        "\n\n\n".join(helpers + ["def main() -> int:\n    " + "\n    ".join(body + ["return 0"])])
                        + '\n\n\nif __name__ == "__main__":\n    main()\n'
                    )
                    out.append((f"{name}__{label}__{ctx}{suffix}", program))
    return out


SUITES = {"flow": flow_cases, "ops": ops_cases}


_BUILD = ("Direct compilation failed", "Build phase")


def run(case: tuple[str, str], out_dir: str) -> tuple[str, str, str]:
    """Return (name, outcome, detail) for one program."""
    logging.disable(logging.CRITICAL)
    from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

    name, source = case
    safe = "".join(c if c.isalnum() or c == "_" else "_" for c in name)
    work = Path(tempfile.mkdtemp(prefix="flow_", dir=out_dir))
    program = work / f"{safe}.py"
    program.write_text(source)
    expected = subprocess.run([sys.executable, str(program)], capture_output=True, text=True, timeout=30, cwd=work)
    config = PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT)
    result = MultiGenPipeline(config=config).convert(program, output_path=work / "c")
    if not result.success:
        # Refusals come from several phases, not all prefixed; only the compiler's errors are build failures.
        if any(e.startswith(_BUILD) for e in result.errors):
            return name, "BUILD_FAIL", str(program)
        return name, "refused", (result.errors or ["no message"])[0][:200]
    try:
        proc = subprocess.run([str(result.executable_path)], capture_output=True, text=True, timeout=10, cwd=work)
    except subprocess.TimeoutExpired:
        return name, "WRONG", f"{program}: timed out"
    # docs/dev/semantic-contracts.md: a value C cannot represent stops the program, after CPython's earlier output.
    contract_stop = proc.stderr.startswith(("OverflowError: ", "multigen: ")) and proc.returncode == 1
    if contract_stop and expected.stdout.startswith(proc.stdout):
        return name, "stops", proc.stderr.strip()[:120]
    # A program CPython stops with an exception must stop in C too, after the same output.
    if proc.stdout != expected.stdout or (proc.returncode == 0) != (expected.returncode == 0):
        got = (proc.stdout + proc.stderr).strip().replace("\n", " | ")
        want = (expected.stdout + expected.stderr.strip().split("\n")[-1]).strip().replace("\n", " | ")
        return (
            name,
            "WRONG",
            f"{program}: want {want!r} (exit {expected.returncode}), got {got!r} (exit {proc.returncode})",
        )
    return name, "matches" if expected.returncode == 0 else "raises", ""


def main() -> int:
    """Run the selected suites and print each failing program."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--out", default=None, help="directory for generated programs (default: a new temp dir)")
    parser.add_argument("--jobs", type=int, default=os.cpu_count() or 1)
    parser.add_argument("--filter", default="", help="run only cases whose name contains this")
    parser.add_argument("--suite", choices=[*SUITES, "all"], default="all")
    args = parser.parse_args()
    out_dir = args.out or tempfile.mkdtemp(prefix="c_matrix_")
    Path(out_dir).mkdir(parents=True, exist_ok=True)
    suites = list(SUITES) if args.suite == "all" else [args.suite]
    selected = [c for suite in suites for c in SUITES[suite]() if args.filter in c[0]]
    with ProcessPoolExecutor(args.jobs) as pool:
        results = list(pool.map(run, selected, itertools.repeat(out_dir)))
    counts = Counter(outcome for _, outcome, _ in results)
    for name, outcome, detail in sorted(results):
        if outcome in ("BUILD_FAIL", "WRONG"):
            print(f"{outcome:10} {name}\n           {detail}")
    print(f"\n{len(results)} programs in {out_dir}: " + ", ".join(f"{k} {v}" for k, v in sorted(counts.items())))
    failed = counts["BUILD_FAIL"] or counts["WRONG"]
    if not failed and not args.out:
        shutil.rmtree(out_dir)  # Only failing programs are worth keeping.
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
