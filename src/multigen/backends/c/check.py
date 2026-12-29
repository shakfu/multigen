"""Report what the C converter refuses, for `multigen check --profile c`.

The converter is the authority on what C translates: many refusals depend on inferred types.
Running it without writing output reports exactly what generation would refuse.
"""

from typing import Optional

from ...errors import UnsupportedFeatureError
from ...frontend.diagnostics import Diagnostic, DiagnosticSeverity, RuleId, SourceSpan
from .converter import MultiGenPythonToCConverter


def as_diagnostic(error: UnsupportedFeatureError) -> Diagnostic:
    """Return a refusal as a diagnostic."""
    location = error.context.location
    return Diagnostic(
        rule_id=RuleId.BACKEND_UNSUPPORTED,
        severity=DiagnosticSeverity.ERROR,
        message=f"The c backend cannot translate: {error}",
        span=SourceSpan(line=location.line, column=location.column) if location else None,
        evidence={"profile": "c"},
    )


def conversion_refusal(source: str) -> Optional[Diagnostic]:
    """Return the converter's first refusal of source as a diagnostic, or None if it converts."""
    try:
        MultiGenPythonToCConverter().convert_code(source)
    except UnsupportedFeatureError as e:
        return as_diagnostic(e)
    return None
