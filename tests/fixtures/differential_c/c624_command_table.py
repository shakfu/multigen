"""C624: a command table read with .get(), and List, Dict and Tuple from typing."""

from typing import Callable, Dict, List, Optional, Tuple

Handler = Callable[[List[str]], Optional[str]]


def help_(args: List[str]) -> Optional[str]:
    return "commands: " + " ".join(sorted(COMMANDS))


def echo(args: List[str]) -> Optional[str]:
    return " ".join(args) if args else None


def count(args: List[str]) -> Optional[str]:
    return str(len(args))


COMMANDS: Dict[str, Handler] = {"help": help_, "echo": echo, "count": count}
MENU: List[Tuple[str, Handler]] = [("e", echo), ("c", count)]


def execute(line: str) -> None:
    name, *args = line.split()
    handler = COMMANDS.get(name)
    if handler is None:
        print("unknown", name)
        return
    out = handler(args)
    print(out if out is not None else "-")


for line in ["help", "echo a b", "echo", "count 1 2 3", "nope"]:
    execute(line)
for key, handler in MENU:
    print(key, handler(["x"]))
