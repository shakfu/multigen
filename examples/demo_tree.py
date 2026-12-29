"""A module that demo_c.py imports. multigen compiles both into one program."""

from __future__ import annotations

from dataclasses import dataclass


@dataclass
class Tree:
    name: str
    kids: list[Tree]


def size(tree: Tree) -> int:
    return 1 + sum(size(kid) for kid in tree.kids)


def endless(depth: int) -> int:
    return endless(depth + 1)


def section(tree: Tree) -> str:
    """The name of a function of demo_c.py too, which is no conflict."""
    return f"<{tree.name}: {size(tree)}>"
