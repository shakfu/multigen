"""Tests for validation profiles."""

import pytest

from multigen.backends.c.converter import MultiGenPythonToCConverter
from multigen.backends.errors import UnsupportedFeatureError
from multigen.frontend.static_profile import (
    DEFAULT_PROFILE,
    PORTABLE,
    STRICT_STATIC,
    get_profile,
    profile_names,
)
from multigen.frontend.static_validation import StaticValidator

# Union is the remaining experimental construct, and the parameter's type
# cannot be pinned down, so this exercises both policy switches. Do not
# substitute a construct whose status may change: that is what broke these
# tests when generics were reclassified.
UNCERTAIN_CODE = "from typing import Union\n\n\ndef pick(x: Union[int, float]) -> int:\n    return 1\n"


class TestProfileRegistry:
    """Looking profiles up by name."""

    def test_default_is_permissive(self):
        assert DEFAULT_PROFILE is PORTABLE
        assert not PORTABLE.reject_low_confidence
        assert not PORTABLE.warnings_are_errors

    def test_strict_static_rejects_uncertainty(self):
        assert STRICT_STATIC.reject_low_confidence
        assert STRICT_STATIC.warnings_are_errors

    def test_names_cover_policies_and_backends(self):
        """Every backend is selectable by name, alongside the policy profiles.

        Asserted against the registry rather than a literal list, so adding a
        backend does not require editing this test.
        """
        from multigen.backends.registry import registry

        names = profile_names()

        assert {"portable", "strict-static"} <= set(names)
        assert set(registry.list_backends()) <= set(names)
        assert names == sorted(names)

    def test_none_selects_the_default(self):
        assert get_profile(None) is DEFAULT_PROFILE

    def test_unknown_name_is_rejected_with_the_alternatives(self):
        with pytest.raises(ValueError, match="portable"):
            get_profile("nonexistent")


class TestProfileApplication:
    """The same source, judged differently."""

    def test_profile_decides_validity(self):
        portable = StaticValidator(PORTABLE).validate_code(UNCERTAIN_CODE)
        strict = StaticValidator(STRICT_STATIC).validate_code(UNCERTAIN_CODE)

        assert portable.is_valid
        assert not strict.is_valid
        # Same findings either way; only their severity differs.
        assert {d.rule_id for d in portable.diagnostics} <= {d.rule_id for d in strict.diagnostics}

    def test_report_records_its_profile(self):
        report = StaticValidator(STRICT_STATIC).validate_code(UNCERTAIN_CODE)

        assert report.profile is STRICT_STATIC
        assert report.profile_name == "strict-static"

    def test_keyword_arguments_override_the_profile(self):
        """A caller can take a profile's stance on all but one setting."""
        relaxed = StaticValidator(STRICT_STATIC, warnings_are_errors=False, reject_low_confidence=False)

        assert relaxed.validate_code(UNCERTAIN_CODE).is_valid

    def test_portable_accepts_the_translation_corpus(self):
        """The default profile must not reject what the backends translate."""
        import glob

        validator = StaticValidator(PORTABLE)
        offenders = {}
        for path in sorted(glob.glob("tests/translation/*.py")):
            report = validator.validate_code(open(path, encoding="utf-8").read())
            if not report.is_valid:
                offenders[path] = report.violations

        assert offenders == {}


class TestPermittedForms:
    """Only a backend that translates a refused form may permit it."""

    def test_only_c_permits_forms(self):
        from multigen.backends.registry import registry

        permitting = {name for name in registry.list_backends() if get_profile(name).permitted_forms}
        assert permitting == {"c"}
        assert not PORTABLE.permitted_forms
        assert not STRICT_STATIC.permitted_forms

    def test_a_default_factory_may_be_a_lambda(self):
        made = "def f() -> None:\n    d: defaultdict[str, int] = defaultdict(lambda: 5)\n"
        taking = made.replace("lambda:", "lambda x:")
        assert StaticValidator(get_profile("c")).validate_code(made).is_valid
        assert not StaticValidator(PORTABLE).validate_code(made).is_valid
        assert not StaticValidator(PORTABLE).validate_code(taking).is_valid
        with pytest.raises(UnsupportedFeatureError, match="lambda x: 5"):
            MultiGenPythonToCConverter().convert_code("from collections import defaultdict\n\n\n" + taking)

    def test_only_c_accepts_lambdas_and_nested_functions(self):
        sort = "def f(xs: list[int]) -> None:\n    xs.sort(key=lambda x: -x)\n"
        best = "def f(xs: list[int]) -> int:\n    return max(xs, key=lambda x: -x)\n"
        two = "def f(xs: list[int]) -> None:\n    xs.sort(key=lambda x, y=1: -x)\n"
        bound = "def f() -> int:\n    g = lambda x: x\n    return 0\n"
        c = StaticValidator(get_profile("c"))
        assert c.validate_code(sort).is_valid
        assert c.validate_code(best).is_valid
        assert not StaticValidator(PORTABLE).validate_code(sort).is_valid
        pair = "def f(xs: list[int]) -> None:\n    xs.sort(key=lambda x: (x % 2, x))\n"
        assert c.validate_code(pair).is_valid
        assert not StaticValidator(PORTABLE).validate_code(pair).is_valid
        value = "def f() -> int:\n    g = (1, 2)\n    return 0\n"
        assert c.validate_code(value).is_valid
        assert not StaticValidator(PORTABLE).validate_code(value).is_valid
        nested = "def f() -> int:\n    n = 0\n\n    def g() -> int:\n        nonlocal n\n        n += 1\n        return n\n\n    return g()\n"
        for code in (two, bound, nested):
            assert c.validate_code(code).is_valid
            assert not StaticValidator(PORTABLE).validate_code(code).is_valid
        with pytest.raises(UnsupportedFeatureError, match="lambda x, y=1: -x"):  # The backend refuses this one.
            MultiGenPythonToCConverter().convert_code(two)

    def test_c_accepts_only_decorators_that_the_module_defines(self):
        code = (
            "from typing import Callable\n\n\ndef d(f: Callable[[], int]) -> Callable[[], int]:\n    return f\n\n\n"
            "@d\ndef g() -> int:\n    return 1\n"
        )
        assert StaticValidator(get_profile("c")).validate_code(code).is_valid
        assert not StaticValidator(get_profile("c")).validate_code(code.replace("@d", "@other")).is_valid
        assert not StaticValidator(PORTABLE).validate_code(code).is_valid

    def test_only_c_accepts_an_instance_field_in_a_dataclass(self):
        code = (
            "from dataclasses import dataclass\n\n\nclass P:\n    def __init__(self) -> None:\n        self.v: int = 1\n\n\n"
            "@dataclass\nclass D:\n    p: P\n"
        )
        assert StaticValidator(get_profile("c")).validate_code(code).is_valid
        assert not StaticValidator(PORTABLE).validate_code(code).is_valid

    def test_c_accepts_optional_but_no_other_union(self):
        code = "from typing import {0}\n\n\ndef f(x: {0}[{1}]) -> int:\n    return 0\n"
        c = StaticValidator(get_profile("c"))
        assert c.validate_code(code.format("Optional", "int")).is_valid  # The backend checks what may be None.
        assert not c.validate_code(code.format("Union", "int, str")).is_valid

    def test_portable_still_refuses_try_else(self):
        code = (
            "def f() -> None:\n    try:\n        pass\n    except ValueError:\n        pass\n    else:\n        pass\n"
        )
        assert not StaticValidator(PORTABLE).validate_code(code).is_valid
        assert StaticValidator(get_profile("c")).validate_code(code).is_valid
