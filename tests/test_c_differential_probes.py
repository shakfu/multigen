"""C backend differential probes from REVIEW_C.md.

Each fixture in fixtures/differential_c is a small program for one finding,
named by its finding ID. CPython is the oracle. Programs go through the full
pipeline. A program listed in REFUSED must be refused with the given message;
every other program must build and match CPython.
"""

import os
import subprocess
import sys
from pathlib import Path

import pytest
from right_to_left import right_to_left

from multigen.backends.c.builder import CBuilder
from multigen.pipeline import BuildMode, MultiGenPipeline, PipelineConfig

FIXTURES = Path(__file__).parent / "fixtures" / "differential_c"

# Constructs the C backend cannot translate faithfully, keyed by fixture stem.
# The value is a substring of the expected error.
REFUSED: dict[str, str] = {
    "c53_bool_in_container": "3 > 2 is a bool where an int is declared",
    "c75_or_mixed_types": "n or 2.5 may yield double or int",
    "c427_named_rebinds_operand": "`:=` binds 'n', which the same statement uses",
    "c431_comprehension_reads_later_loop": "reads 'y' before its `for` binds it",
    "c432_comprehension_inner_set_order": "may depend on the order of a set",
    "c428_named_in_lambda": "`:=` in a lambda is not supported",
    "c94_typevar": "TypeVar 'T' is not supported",
    "c95_typevar_annotated": "TypeVar 'T' is not supported",
    "c97_with_without_as": "Context manager requires 'as' variable binding",
    "c116_int_as_float_list_arg": "1 is an int where a float is declared",
    "c117_int_as_float_list_return": "1 is an int where a float is declared",
    "c118_int_as_float_nested_arg": "2 is an int where a float is declared",
    "c119_int_as_float_scalar_arg": "1 is an int where a float is declared",
    "c120_int_as_float_return": "n is an int where a float is declared",
    "c121_int_as_float_constructor": "1 is an int where a float is declared",
    "c122_int_as_float_dataclass": "1 is an int where a float is declared",
    "c123_int_as_float_method_arg": "2 is an int where a float is declared",
    "c124_int_as_float_annotated": "1 is an int where a float is declared",
    "c125_int_as_float_reassign": "2 is an int where a float is declared",
    "c126_int_as_float_dict_value": "1 is an int where a float is declared",
    "c127_int_as_float_set_literal": "1 is an int where a float is declared",
    "c128_int_as_float_append": "1 is an int where a float is declared",
    "c129_int_as_float_store": "3 is an int where a float is declared",
    "c130_int_list_as_float_list": "a is a list[int] where a list[float] is declared",
    "c131_bool_as_float": "True is a bool where a float is declared",
    "c132_int_expr_as_float": "len(xs) is an int where a float is declared",
    "c136_int_as_float_dict_key_store": "1 is an int where a float is declared",
    "c137_bool_as_int": "True is a bool where an int is declared",
    "c138_int_as_bool": "3 is an int where a bool is declared",
    "c139_float_as_int": "2.5 is a float where an int is declared",
    "c140_str_as_int": "'ab' is a str where an int is declared",
    "c141_int_as_str": "3 is an int where a str is declared",
    "c142_str_map_value_type": "src is a dict[str, int] where a dict[str, float] is declared",
    "c143_nested_list_store": "1 is an int where a float is declared",
    "c144_str_minus_str": "a - 'cd' is not supported for operands str and str",
    "c145_str_plus_bool": "name() + True is not supported for operands str and bool",
    "c146_str_compared_with_number": "name() == 1 compares a str with a number",
    "c148_invert_float": "~x is not supported for an operand float",
    "c156_dict_comprehension_float_key": "builds a dict[float, int]",
    "c159_bare_annotation_append": "a bare 'list' annotation holds int here",
    "c163_print_set": "CPython's set order is not reproduced",
    "c297_get_on_unannotated_dict": "returns None for a missing key",
    "c187_generator_expression_len": "is only supported as the argument of sum(), min(), max(), sorted(), any() or all()",
    "c188_generator_expression_truth": "is only supported as the argument of sum(), min(), max(), sorted(), any() or all()",
    "c258_any_over_set_may_raise": "CPython's set order is not reproduced",
    "c263_set_order_shown_by_exception": "CPython's set order is not reproduced",
    "c264_float_sum_over_set": "CPython's set order is not reproduced",
    "c271_sort_set_by_key": "CPython's set order is not reproduced",
    "c277_max_key_over_set": "may depend on the order of a set",
    "c286_tuple_key_with_effects": "has effects",
    "c281_keyword_effects_out_of_order": "in the order of the parameters",
    "c287_shared_default_instance": "use a number, str, bool or None",
    "c282_mutable_default": "use a number, str, bool or None",
    "c294_none_before_effects": "may be None, which Python finds after the other operand has run",
    "c295_optional_identity": "compares values by identity",
    "c296_union": "does not support union types",
    "c272_sort_key_changes_list": "so it cannot be a sort key",
    "c688_named_tuple_list_default": "would share the one default object",
    "c689_named_tuple_own_len": "defines __len__(), which is not supported in a NamedTuple",
    "c690_named_tuple_subclass": "'B' inherits from the NamedTuple 'A'",
    "c195_print_list_of_instances": "which Python prints by address",
    "c208_delete_name": "del takes a list or dict element",
    "c209_exception_object": "a caught exception can only be read as text",
    "c07_with_non_open_manager": "with is only supported for open()",
    "c09_min_mixed_int_float": "min(1, 2.5) is not supported",
    "c13_field_assigned_two_types": "Field 'v' of 'P' is assigned both",
    "c27_set_loop_order_dependent": "Iterating over set 's' is only supported when the result does not depend on order",
    "c41_int_literal_beyond_64_bits": "Integer literal 18446744073709551616 needs more than 64 bits",
    "h02_reannotate_other_type": "'x' is annotated as both float and int",
    "s06_bind_python_type_name": "Binding the name 'int' is not supported",
    "s08_unhandled_builtin": "Built-in ascii() is not supported",
    "c604_literal_of_another_kind": "{} is a dict where a list[int] is declared",
    "c605_compare_dicts_of_two_types": "compares containers, which is not supported",
    "c636_prints_function": "print() of f is not supported",
    "c637_callable_without_types": "write the types of the parameters and the result",
    "c638_closure_over_comprehension": "reads 'i', which a comprehension binds",
    "c639_nested_function_bound_twice": "the nested function 'f' is bound more than once",
    "c640_lambda_arity": "does not take the arguments of Callable[[int], int]",
    "c641_keyword_to_function_value": "a call of a function value takes plain arguments",
    "c642_set_of_functions": "cannot be a key",
    "c643_unknown_decorator": "@functools.lru_cache(maxsize=None) on 'fib' is not supported",
    "c647_hidden_by_comprehension": "which a comprehension around the call hides",
    "c648_named_before_nested_call": "the function reads a name that `:=` binds here",
    "c677_unpacked_value_of_another_type": "{k: 1 for k in ['a']}['a'] is an int where a str is declared",
    "c678_two_unpacked_dicts": "merge the dicts first",
    "c679_keyword_to_named_function_value": "a call of a function value takes plain arguments",
    "c667_merge_dicts_of_two_types": "`|` takes dicts of one type",
    "c668_default_in_lambda": "bind the values to variables first",
    "c669_popitem_of_result": "bind g() to a variable first",
    "c703_slice_from_dict": "Assigning d to a slice is not supported: use list(d)",
    "c704_augmented_slice": "Assigning to the slice xs[1:3] is not supported",
    "c705_slice_of_deque": "assigning to a slice of 'deque[int]' is not supported",
    "c725_int_shown_from_float_place": "3 is an int where a float is declared; convert it with float() (`print(x)` may",
    "c726_int_in_float_field_shown": "The field 'x' of 'P' may hold an int, which its repr() would show as a float",
    "c727_int_product_in_float_place": "`w * h` may be 0, which a float shows as -0.0",
    "c728_alias_of_itself": "the type alias 'Json' refers to itself",
    "c729_alias_as_value": "the type alias 'Grid' is used as a value",
    "c730_heapq_merge": "heapq.merge() is not supported",
    "c731_heap_without_order": "'A' does not define __lt__(), which orders a heap",
    "c706_default_after_star": "Python takes default= only with one iterable, without `*`",
    "c671_default_of_another_type": "max(xs, default=0) may yield double or int",
    "c658_missing_global": "declare `global count`",
    "c659_never_bound": "'total' has no value here",
    "c225_in_list_of_other_type": "'a' is a str where an int is declared",
    "c308_tuple_index_not_constant": "the index of a tuple must be a constant in range",
    "c309_tuple_wrong_length": "t has 2 elements, not 3",
    "c310_tuple_any_length": "a tuple has a fixed number of elements",
    "c311_tuple_changes_type": "'a' is a str where an int is declared",
    "c312_tuple_of_list_as_key": "tuple[int, list[int]] as a dict key or set element",
    "c314_tuple_plus_tuple": "cannot determine the type of (1, 2) + (3",
    "c319_keep_dict_view": "use list(ages.keys())",
    "c320_compare_dict_view": "use list(ages.keys())",
    "c321_index_type": "'a' is a str where an int is declared",
    "c328_keep_reversed": "use list(reversed(xs))",
    "c329_reversed_of_changing_list": "is not supported where its list may change",
    "c349_two_base_classes": "only one base class is supported",
    "c350_override_adds_parameter": "must take the parameters of A.f()",
    "c351_list_of_subclass_as_list_of_base": "bs is a list[B] where a list[A] is declared",
    "c352_field_read_before_set": "is read before __init__ of 'B' sets it",
    "c353_field_of_a_subclass": "test isinstance(x, B) first",
    "c354_truth_of_a_subclass": "'B' defines __bool__(), but its base 'A' does not",
    "c355_dataclass_eq_with_subclasses": "== of a dataclass that has subclasses",
    "c356_abstract_instance": "A() raises TypeError: f is abstract",
    "c357_missing_super_init": "does not call super().__init__()",
    "c378_class_attribute_set_on_subclass": "assign to an attribute of the class whose body defines it",
    "c379_property_without_setter": "the property has no setter",
    "c380_exception_text_is_a_tuple": "call super().__init__(text)",
    "c387_module_variable_used_early": "f() runs before the module defines 'LATER'",
    "c389_module_container_unannotated": "Annotate the module variable 'xs'",
    "c406_module_name_may_be_unbound": "'kind' may have no value after the module's statements",
    "c414_member_stored_as_int": "Level.LOW is stored as int, which would lose that it is a member of Level",
    "c419_member_printed_as_int": "Level.TOP is stored as int, which would lose that it is a member of Level",
    "c435_starred_empty_tuple_part": "a starred target takes one or more elements of a tuple",
    "c442_match_never": "x is int, which never matches str",
    "c443_match_mapping_rest": "`**rest` is not supported",
    "c448_star_parameter_printed": "use list(xs)",
    "c449_star_over_defaults": "none of them may have a default",
    "c463_lines_left_unread": "use sys.stdin.readlines()",
    "c464_file_as_value": "the file 'f' is only supported in a loop",
    "c465_loop_over_written_file": "'f' is opened for writing, so it cannot be read",
    "c466_assign_arguments": "sys.argv cannot be given another value here",
    "c467_read_printed_file": "print(file=f): the file is opened for reading",
    "c474_file_read_after_call": "may leave lines that 'f' reads later: use f.readlines()",
    "c475_write_to_read_file": "w writes 'f', and 'f' is opened for reading",
    "c476_file_as_iterable": "annotate 'xs' of w as TextIO, or give it f.readlines()",
    "c477_str_as_file": "'abc' is not an open file where one is declared",
    "c478_file_read_and_written": "g both reads and writes the file 'f'",
    "c479_file_or_none": "a file can only be a parameter annotated TextIO or IO[str], and cannot be None",
    "c480_file_after_with": "f is not an open file where one is declared",
    "c482_lines_left_by_earlier_call": "use sys.stdin.readlines()",
    "c483_default_stream_twice": "may leave lines that 'f' reads later",
    "c485_file_as_str_of_method": "'f' is a file where another type is declared",
    "c489_percent_tuple_name": "`%` with the tuple t: write its elements, or use an f-string",
    "c490_percent_count": "it gives 2 value(s); the text takes 1",
    "c491_computed_template": "Unsupported string method: format",
    "c492_list_with_width": "a format needs a str, int, float or bool, not list[int]",
    "c493_float_as_hex": "Unknown format code 'x' for object of type 'float'",
    "c494_format_reorders_calls": "bind show('a') to a name first, as the text reorders it",
    "c481_file_name_reused": "the file 'f' cannot be given another value",
    "c416_exit_with_list": "use an int, bool, str or None",
    "c522_key_without_hash": "it defines __eq__() and no __hash__()",
    "c523_key_field_changes": "'A' is a key, and its hash reads x",
    "c524_computed_hash": "its __hash__() must be `return hash(self.x)`",
    "c525_key_with_list_field": "its xs is a list[int]",
    "c526_reflected_in_subclass": "a subclass has its own __radd__()",
    "c527_order_with_effects": "has effects, and is called implicitly",
    "c528_defines_del": "defines __del__(), which is not supported",
    "c529_defines_ne": "defines __ne__(), which is not supported",
    "c530_operator_missing": "'V' defines no __add__()",
    "c531_iterates_by_getitem": "has no `def __iter__` that is `return iter(xs)`",
    "c532_int_of_instance": "its class does not define __int__()",
    "c533_instance_as_index": "c is a 'C' where an int is needed",
    "c534_sets_frozen_field": "'P' is frozen, so Python raises FrozenInstanceError",
    "c535_object_parameter": "the type 'object' is only supported for the operand of __eq__()",
    "c574_factory_reads_local": "the factory reads the local variable 'n'",
    "c575_deque_changed_in_comprehension": "may change the deque it runs over: use a loop",
    "c576_untyped_defaultdict": "annotate d as defaultdict[K, V] with its types",
    "c577_dict_where_defaultdict": "is not a defaultdict[str, int] where one is declared",
    "c578_ordered_dict": "from collections import OrderedDict is not supported",
    "c579_factory_with_maxlen": "fill it, or give it a maxlen, in __post_init__()",
}

# Programs whose last print needs what C does not reproduce: an int beyond 64 bits, a complex
# number, or a text that varies between CPython versions. Keyed by fixture stem; the value is a substring of the stderr message.
# C must print every earlier line, then stop with exit status 1.
STOPS: dict[str, str] = {
    "c680_unpacked_into_another_type_stop": "multigen: the dict after `**` gives 'name' of f() a value of another type",
    "c723_int_too_large_for_float_stop": "an int too large for a float is stored where a float is declared",
    "c702_star_of_one_str_stop": "min(*xs) or max(*xs) of one value, which Python reads as an iterable",
    "c29_overflow_uncatchable": "int result of * needs more than 64 bits",
    "c30_overflow_augmented": "int result of + needs more than 64 bits",
    "c31_overflow_shift": "int result of << needs more than 64 bits",
    "c32_overflow_int_of_str": "int() of '9223372036854775808' needs more than 64 bits",
    "c397_stop_other_digits": "multigen: int() of a str with digits other than 0-9",
    "c33_overflow_float_to_int": "int result of a float conversion needs more than 64 bits",
    "c34_overflow_negate": "int result of unary - needs more than 64 bits",
    "c35_overflow_abs": "int result of abs() needs more than 64 bits",
    "c36_overflow_pow": "int result of ** needs more than 64 bits",
    "c37_overflow_floordiv": "int result of // needs more than 64 bits",
    "c38_overflow_sum": "int result of + needs more than 64 bits",
    "c48_stop_complex_pow": "multigen: a negative float to a non-integer power is complex",
    "c49_stop_int_pow_negative": "multigen: int ** negative int gives a float",
    "c66_stop_chr_surrogate": "multigen: chr() of a surrogate has no UTF-8 encoding",
    "c212_stop_exception_text": "may differ from CPython's",
    "c213_stop_dict_changed_same_size": "a dict's keys changed during iteration",
    "c52_stop_math_floor_beyond_64_bits": "int result of a float conversion needs more than 64 bits",
    "c536_stop_unordered_set": "multigen: sorted() of a set: __lt__() leaves two elements unordered",
    "c495_stop_negative_width": "multigen: a computed width or precision is negative or too large",
    "c580_stop_deque_remove_text": "which may differ from CPython's: the element is not in deque",
    "c55_stop_float_sum_empty": "multigen: sum() of an empty list[float] is the int 0",
}

# What a probe reads from stdin (nothing otherwise), its arguments, and the probes whose stderr must match too.
STDIN: dict[str, str] = {
    "c451_stdin": "head\r\na b c\nskip\nd e\nstop\nq1\nq2\n\nq4",
    "c452_stdin_in_functions": "10\n11\nx\n\ny z\n",
    "c453_input": "Ann Lee\n 7 \n1\nx\n\n4",
    "c456_streams_in_module": "1 2\n3\n\n4 5 6\n",
    "c461_nul_in_input": "a\0b\n",
    "c468_file_parameters": "q w e\nr t\n",
    "c471_file_parameter_names": "in\r\nput",
    "c473_comprehension_over_stdin": "1\n2\n",
    "c733_nul_characters": "l\0ine\nre\0\0st\0",
}
ARGUMENTS = {"c454_arguments": ["alpha", "12", "héllo"], "c455_main_takes_arguments": ["p", "q"]}
SAME_STDERR = {"c454_arguments", "c456_streams_in_module", "c457_file_lines", "c471_file_parameter_names"}

# examples/demo_c.py shows users what works today, so it must keep building and matching CPython.
DEMO = Path(__file__).parent.parent / "examples" / "demo_c.py"
# A program of several files has a directory with its name.
PROBES = [*sorted(p for p in FIXTURES.glob("*.py") if p.stem not in REFUSED), DEMO]
PROBES += sorted(p for p in FIXTURES.glob("*/*.py") if p.stem == p.parent.name)

# Known failures, keyed by fixture stem. strict=True turns a fix into an XPASS
# failure, so an entry must be deleted once its probe passes.
KNOWN_FAILURES: dict[str, str] = {}


def _params() -> list:
    return [
        pytest.param(
            program,
            marks=[pytest.mark.xfail(strict=True, reason=KNOWN_FAILURES[program.stem])]
            if program.stem in KNOWN_FAILURES
            else [],
            id=program.stem,
        )
        for program in PROBES
    ]


def _check_probe(
    program: Path, tmp_path: Path, compiler_flags: list[str] | None = None, env: dict[str, str] | None = None
) -> subprocess.CompletedProcess[str]:
    """Build and run a probe; its stdout must equal CPython's, and both must agree on success."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    # Each run gets its own empty directory, so files a probe writes neither litter the repo nor leak between runs.
    py_dir, c_dir = tmp_path / "py", tmp_path / "c"
    py_dir.mkdir()
    c_dir.mkdir()
    given, arguments = STDIN.get(program.stem, ""), ARGUMENTS.get(program.stem, [])
    expected = subprocess.run(
        [sys.executable, str(program), *arguments], input=given, capture_output=True, text=True, timeout=30, cwd=py_dir
    )

    config = PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT, compiler_flags=compiler_flags)
    result = MultiGenPipeline(config=config).convert(program, output_path=tmp_path)
    assert result.success, result.errors
    executable = Path(result.executable_path or "")
    assert executable.is_file(), f"no executable at {executable}"

    # C1 hangs, so the timeout is short and expiry is a failure. Sanitized builds run several times slower.
    timeout = 30 if compiler_flags else 5
    try:
        proc = subprocess.run(
            [str(executable), *arguments],
            input=given,
            capture_output=True,
            text=True,
            timeout=timeout,
            cwd=c_dir,
            env=env,
        )
    except subprocess.TimeoutExpired:
        pytest.fail("executable timed out")
    if program.stem in STOPS:
        assert expected.returncode == 0, expected.stderr
        assert proc.stdout == "".join(expected.stdout.splitlines(keepends=True)[:-1]), proc.stderr
        assert proc.returncode == 1
        assert proc.stderr.startswith(("OverflowError: ", "multigen: ")), proc.stderr
        assert STOPS[program.stem] in proc.stderr, proc.stderr
        return proc
    assert proc.stdout == expected.stdout, proc.stderr
    if program.stem in SAME_STDERR:
        assert proc.stderr == expected.stderr
    # An uncaught exception ends C with another status than CPython's 1.
    assert proc.returncode == expected.returncode or (expected.returncode == 1 and proc.returncode), proc.stderr
    return proc


@pytest.mark.slow
@pytest.mark.parametrize("program", _params())
def test_c_probe_matches_cpython(program: Path, tmp_path: Path) -> None:
    """Compiled stdout must equal CPython's, and both must agree on success."""
    _check_probe(program, tmp_path)


@pytest.mark.slow
def test_c_stops_at_input_that_is_not_utf8(tmp_path: Path) -> None:
    """CPython raises UnicodeDecodeError; a C str must not hold such bytes."""
    from test_compilation import toolchain_available

    if not toolchain_available("c"):
        pytest.skip("gcc not installed")
    source = tmp_path / "read.py"
    source.write_text("import sys\n\nprint(sys.stdin.read())\n")
    config = PipelineConfig(target_language="c", build_mode=BuildMode.DIRECT)
    result = MultiGenPipeline(config=config).convert(source, output_path=tmp_path)
    assert result.success, result.errors
    for text in (b"\xff", b"\xc3", b"\xc0\x80", b"\xed\xa0\x80", b"\xf5\x80\x80\x80"):
        proc = subprocess.run([str(result.executable_path)], input=text, capture_output=True, timeout=30)
        assert (proc.returncode, proc.stderr) == (1, b"multigen: the input is not valid UTF-8\n"), text
    proc = subprocess.run([str(result.executable_path)], input="\u00e9\ud7ff\U0010ffff".encode(), capture_output=True)
    assert proc.stdout == "\u00e9\ud7ff\U0010ffff\n".encode()


# Programs that depend on evaluation order. MULTIGEN_RIGHT_TO_LEFT=1 checks every probe instead.
ORDERED = {
    "c506_operators_with_effects",
    "c102_mutated_params",
    "c198_string_temporaries_in_order",
    "c199_evaluation_order",
    "c205_list_methods",
    "c206_dict_methods",
    "c61_loop_else",
    "c69_module_constants",
    "c82_classes",
    "c83_lists",
}


@pytest.mark.slow
@pytest.mark.parametrize(
    "program",
    [p for p in PROBES if p.stem in ORDERED or os.environ.get("MULTIGEN_RIGHT_TO_LEFT")],
    ids=lambda p: p.stem,
)
def test_c_probe_ignores_argument_order(program: Path, tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """A probe matches CPython even when the compiler runs call arguments right to left."""
    build = CBuilder.compile_direct

    def build_right_to_left(self: CBuilder, source_file: str, output_dir: str, **kwargs: object) -> bool:
        source = Path(source_file)
        source.write_text(right_to_left(source.read_text()))
        return build(self, source_file, output_dir, **kwargs)

    monkeypatch.setattr(CBuilder, "compile_direct", build_right_to_left)
    _check_probe(program, tmp_path)


# Criterion 6 of docs/dev/c-exit-criteria.md. Opt-in (`make test-c-sanitize`): it rebuilds every probe.
# MGEN_CYCLE_LIMIT=0 looks for dead cycles before most new instances: freeing a live one shows as a bad read.
SANITIZE_FLAGS = [
    "-fsanitize=address,undefined",
    "-fno-sanitize-recover=all",
    "-fno-omit-frame-pointer",
    "-g",
    "-O1",
    "-DMGEN_CYCLE_LIMIT=0",
]


# The collector looks at one reference per new instance, so the program changes the graph within every step of a round.
SMALL_SLICES = ["-DMGEN_CYCLE_LIMIT=3", "-DMGEN_CYCLE_TICK=1", "-DMGEN_CYCLE_WORK=1"]


@pytest.mark.slow
@pytest.mark.skipif(not os.environ.get("MULTIGEN_SANITIZE"), reason="set MULTIGEN_SANITIZE=1")
@pytest.mark.parametrize("program", _params())
def test_c_probe_is_sanitizer_clean(program: Path, tmp_path: Path) -> None:
    """Built with ASan and UBSan, a probe still matches CPython and reports nothing."""
    # A cycle may still exist at exit, so leak detection stays off.
    env = {**os.environ, "ASAN_OPTIONS": "detect_leaks=0", "UBSAN_OPTIONS": "print_stacktrace=1"}
    proc = _check_probe(program, tmp_path, SANITIZE_FLAGS, env)
    assert "runtime error:" not in proc.stderr, proc.stderr
    assert "Sanitizer" not in proc.stderr, proc.stderr


@pytest.mark.parametrize("name", sorted(REFUSED))
def test_c_probe_is_refused(name: str, tmp_path: Path) -> None:
    """The pipeline refuses constructs the C backend would mistranslate."""
    result = MultiGenPipeline(config=PipelineConfig(target_language="c", build_mode=BuildMode.NONE)).convert(
        FIXTURES / f"{name}.py", output_path=tmp_path
    )
    assert not result.success
    assert any(REFUSED[name] in error for error in result.errors), result.errors


@pytest.mark.parametrize("name", sorted(REFUSED))
def test_c_probe_is_reported_by_check(name: str) -> None:
    """`multigen check --profile c` reports each refusal before generation runs (criterion 1)."""
    from multigen.backends.c.check import conversion_refusal
    from multigen.frontend.static_profile import get_profile
    from multigen.frontend.static_validation import StaticValidator

    path = FIXTURES / f"{name}.py"
    report = StaticValidator(get_profile("c")).validate_file(str(path))
    diagnostics = report.diagnostics if not report.is_valid else [conversion_refusal(path.read_text())]
    errors = [d for d in diagnostics if d is not None and d.is_error]
    assert any(REFUSED[name] in d.message for d in errors), [d.message for d in errors]
    assert all(d.span is not None for d in errors), "each refusal names its line"


@pytest.mark.slow
@pytest.mark.parametrize("stem", ["c274_cycles", "c420_cycles_while_the_graph_changes"])
def test_c_cycles_are_found_in_small_slices(stem: str, tmp_path: Path) -> None:
    """Freeing an instance that a change made reachable again shows as a bad read."""
    env = {**os.environ, "ASAN_OPTIONS": "detect_leaks=0"}
    proc = _check_probe(FIXTURES / f"{stem}.py", tmp_path, [*SANITIZE_FLAGS[:-1], *SMALL_SLICES], env)
    assert "runtime error:" not in proc.stderr and "Sanitizer" not in proc.stderr, proc.stderr
