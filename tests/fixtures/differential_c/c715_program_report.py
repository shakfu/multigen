"""Reads an access log, groups it, and prints a text report."""

import os
import sys
from collections import Counter, defaultdict
from dataclasses import dataclass


@dataclass
class Request:
    host: str
    day: str
    method: str
    path: str
    status: int
    size: int

    @property
    def failed(self) -> bool:
        return self.status >= 400


HOSTS = ["10.0.0.1", "10.0.0.2", "192.168.1.7", "172.16.4.20", "8.8.8.8"]
PATHS = ["/", "/index.html", "/about", "/api/users", "/api/items?id=7", "/static/app.js", "/static/style.css"]
STATUSES = [200, 200, 200, 200, 304, 404, 500]


def write_log(path: str, lines: int) -> None:
    state = 7
    with open(path, "w") as f:
        for i in range(lines):
            state = (state * 1103515245 + 12345) % 2147483648
            pick = state >> 9
            host = HOSTS[pick % len(HOSTS)]
            page = PATHS[(pick // 5) % len(PATHS)]
            status = STATUSES[(pick // 35) % len(STATUSES)]
            method = "POST" if pick % 11 == 0 else "GET"
            f.write(
                f'{host} - - [{1 + i * 28 // lines:02d}/Feb/2026] "{method} {page} HTTP/1.1" {status} {pick % 9000}\n'
            )
            if i % 997 == 0:
                f.write("garbage line\n")


def parse(line: str) -> Request | None:
    parts = line.split('"')
    if len(parts) != 3:
        return None
    before, request, after = parts
    try:
        method, path, _ = request.split(" ")
        status, size = after.split()
        day = before[before.index("[") + 1 : before.index("]")]
        return Request(before.split()[0], day, method, path.split("?")[0], int(status), int(size))
    except ValueError:
        return None


def human(size: float) -> str:
    for unit in ("B", "KB", "MB"):
        if size < 1024:
            return f"{size:.1f} {unit}"
        size /= 1024
    return f"{size:.1f} GB"


def table(title: str, rows: list[tuple[str, int]], total: int) -> None:
    print(title.upper())
    width = max(len(name) for name, _ in rows)
    for name, count in rows:
        bar = "#" * (count * 40 // total)
        print(f"  {name.ljust(width)} {count:>8,} {count / total:6.1%} {bar}")
    print()


def main() -> None:
    path = "access.log"
    write_log(path, 3000)
    requests: list[Request] = []
    skipped = 0
    with open(path) as f:
        for number, line in enumerate(f, start=1):
            request = parse(line.strip())
            if request is None:
                skipped += 1
                if skipped == 1:
                    print(f"line {number}: cannot read {line.strip()!r}", file=sys.stderr)
            else:
                requests.append(request)
    os.remove(path)
    print(f"{len(requests):,} requests, {skipped} lines skipped, {human(sum(r.size for r in requests))}")
    print()
    table("pages", Counter(r.path for r in requests).most_common(5), len(requests))
    table("hosts", Counter(r.host for r in requests).most_common(), len(requests))
    failures: defaultdict[str, list[Request]] = defaultdict(list)
    for r in requests:
        if r.failed:
            failures[r.path].append(r)
    for page, failed in sorted(failures.items(), key=lambda item: (-len(item[1]), item[0])):
        kinds = Counter(r.status for r in failed)
        print(page, len(failed), " ".join(f"{status}x{count}" for status, count in sorted(kinds.items())))
    days: dict[str, set[str]] = {}
    sizes: dict[str, int] = {}
    for r in requests:
        days.setdefault(r.day, set()).add(r.host)
        sizes[r.day] = sizes.get(r.day, 0) + r.size
    busiest = max(sizes, key=lambda day: sizes[day])
    print("busiest:", busiest, human(sizes[busiest]), len(days[busiest]))
    words = " ".join(r.path.replace("/", " ").replace(".", " ") for r in requests).split()
    print(Counter(words).most_common(4))


if __name__ == "__main__":
    main()
