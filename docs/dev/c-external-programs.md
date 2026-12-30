# C backend on programs we did not write

Two samples from GitHub code search, 2026-12-29. Both measure what `multigen check --profile c` accepts.
No program was run, so each count is an upper bound on programs that match CPython.

| Sample | Allowed imports | Accepted |
|-|-|-|
| 1 | standard library | 0 of 20 |
| 2 | modules the C backend supports | 2 of 20 |

The bar set in `TODO.md` was 15 of 20. Both accepted programs are pure algorithms.

## Method

- Query: `"def main() -> None:" "if __name__ ==" language:python size:1500..40000`.
  Sample 2 adds `NOT argparse NOT pathlib NOT subprocess NOT json`.
- Sample 1 used 300 hits. Sample 2 used 900 hits, then the same query for sizes 2500-4500, 4501-9000, 1500-2499 and
  9001-40000, because the first 900 hits gave too few programs.
- Skipped: other licences, unannotated functions, installed packages, network modules, tests, copies, and programs whose
  own files import other modules. One program was skipped as a sixth pure algorithm, and one because it edits files.
- `__init__` without a return annotation counted as annotated.

## Sample 2

The reason is the first refusal. The section after this one lists the later ones.

| | Program | Commit | Lines | First refusal |
|-|-|-|-|-|
| 1 | `santiagovOK/Varela_Santiago_P1_POO` `main.py` | `b86958b706` | 226 | `except AttributeError` |
| 2 | `aku-79/oeis-refined-atlas` `src/oeis_refined_atlas/a395436.py` | `9163a010c1` | 111 | relative import in the program itself |
| 3 | `arxanas/advent-of-code` `year2021/day08/__init__.py` | `2df545dee6` | 205 | `from collections import *` |
| 4 | `cheah20/DigitalIncubation` `docs/curriculum/18-ethics-safety-alignment/27-data-provenance-training-governance/code/main.py` | `ac53935a1b` | 92 | bare `dict` annotation |
| 5 | `eltrick/Tomfooleries` `Eltrick/_SimonForgets/main.py` | `71abfd229f` | 584 | module variable set to `[]` without annotation |
| 6 | `h18340637145-blip/ai-engineering-from-scratch-zh` `site/phases/22-android-framework-system-basics/01-boot-chain-and-bootanimation/code/main.py` | `8320efb04a` | 80 | generator expression unpacked into three names |
| 7 | `JayBhatt2021/python-basics-i` `src/section8/SumMatrixColumns.py` | `eb7139eb22` | 60 | `except KeyboardInterrupt` |
| 8 | `Landaluce/python-random-code` `adventureGame.py` | `518e6e310d` | 207 | `__init__` without `-> None`; then an unannotated module-level dict of instances |
| 9 | `mario-asenjo/42NextPythonModules` `M3/ex6/ft_analytics_dashboard.py` | `6e8edbf2b7` | 126 | bare `dict` annotation |
| 10 | `morganlinton/VulcanBench` `traces/muse-spark-1.3-cii-v4/extra-high/legacy-metercore-binary-parity-e08cef16/workspace/metercore.py` | `8c9f31310e` | 161 | `__init__` without `-> None`; then a variable tuple index |
| 11 | `Nayekah/TLS-Diffie-Hellman` `handshake.py` | `2c3c983ced` | 150 | `__init__` without `-> None`; accepted once added |
| 12 | `thejesh23/LearnPython` `sorts/shell_sort.py` | `d42f3279b6` | 57 | accepted |
| 13 | `Void-Gamess/TEST-GAME` `35_Even_Wins/python/evenwins.py` | `8b40cc8dde` | 190 | formats a variable typed with an alias of `Literal[...]` |
| 14 | `jromero132/advent-of-code` `year/2019/day14/task2/main.py` | `4b76ced94f` | 109 | loop variable of unknown type |
| 15 | `thejesh23/LearnPython` `number_theory/tonelli_shanks.py` | `d42f3279b6` | 87 | accepted |
| 16 | `udaykumarjangra/algorithms` `trie.py` | `114859d96f` | 127 | `d.get(k)` without a default and without annotation |
| 17 | `ContextLab/llmXive` `projects/PROJ-961-llmxive-follow-up-extending-videokr-towa/code/utils/graph_utils.py` | `186e2b59c9` | 183 | `Any` in a tuple |
| 18 | `Pandacli/JupyterProject` `ai-engineering-from-scratch/phases/14-agent-engineering/17-claude-agent-sdk/code/main.py` | `785579bd42` | 218 | `f(**args)` of a function value |
| 19 | `shrincsnet/shrincs.review` `findings/FND-007604/evidence/verify_p2mr_activation_offbyone.py` | `d7cde183ec` | 140 | bare `dict` annotation |
| 20 | `pierrelgol/ustream` `ref.py` | `d855d1dc8b` | 75 | generator function |

## Every blocker of sample 2

2026-12-30. A copy of each program was edited until `multigen check --profile c` accepted it. All 20 were accepted in the
end. The edits were not checked against CPython.

Found on 2026-12-30: with the types done, programs 3, 5, 6, 7 and 10 need no annotation once their other blockers are gone.

"Types" means a type that the reader can work out but C needs written: a bare `dict` or `list`, a variable that starts as
`[]`, `{}` or `None`, or `d.get(k)` without a default.

| | Blockers |
|-|-|
| 1 | `AttributeError`; `tuple[T, ...]`; `type(x) is bool`; a property of a call's result; an int for a float parameter; types; a class in a function; a `Protocol` that classes do not name as a base |
| 2 | relative import in the program itself; `@lru_cache`; integers over 64 bits |
| 3 | star import; types |
| 4 | types |
| 5 | types; one variable with two types; a call with a missing argument, which is a bug in the program |
| 6 | generator expression unpacked into names; types |
| 7 | `KeyboardInterrupt`; `zip(*rows)`; types |
| 8 | `__init__`; types |
| 9 | dict with values of several types |
| 10 | `__init__`; variable tuple index; types |
| 11 | `__init__` |
| 13 | alias of `Literal[...]` |
| 14 | types |
| 16 | types |
| 17 | `Any`; `[]` as the default for a set; loop over a set |
| 18 | `f(**args)` of a function value; `Any`; `d.pop(k, None)` of a list; `type(e).__name__`; one variable with two types |
| 19 | dict with values of several types; `is True` |
| 20 | generator function; `bytes` and binary files |

Programs accepted as features are added, in this order:

| Added | Accepted |
|-|-|
| at the time of the sample | 2 |
| `__init__` without `-> None` (done) | 3 |
| types (done) | 7 |
| variable tuple index, star import, `Literal` alias, unpacked generator expression: one program each | 11 |
| dicts with values of several types, `is True` | 13 |
| `KeyboardInterrupt`, `zip(*rows)` | 14 |
| generator functions that yield instances, `bytes`, binary files | 15 |

Programs 1, 2, 5, 17 and 18 stay refused. Program 2 needs integers over 64 bits, 17 needs `Any` and the order of a set,
and 5 calls a function with a missing argument.

This order was chosen with the sample in view, so a new sample would score lower.
