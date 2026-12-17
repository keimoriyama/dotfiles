"""org-files の TODO・agenda・journal・org-roam ノードを扱う。

org-files コマンドのサブコマンドから呼ばれる。ルートは ORG_FILES_ROOT で受け取る。
"""

import argparse
import calendar
import datetime as dt
import os
import re
import sys
from collections.abc import Iterator
from dataclasses import dataclass
from pathlib import Path

OPEN_KEYWORDS = ("TODO", "NEXT", "DOING", "WAIT", "PLANNING")
DONE_KEYWORDS = ("DONE",)
KEYWORDS = OPEN_KEYWORDS + DONE_KEYWORDS

HEADING_RE = re.compile(r"^(\*+)\s+(?:(" + "|".join(KEYWORDS) + r")\s+)?(.*?)\s*$")
TAGS_RE = re.compile(r"\s+(:[\w@#%:]+:)$")
PLANNING_RE = re.compile(
    r"(SCHEDULED|DEADLINE):\s*<(\d{4}-\d{2}-\d{2})(?:\s+\w+)?(?:\s+(\d{1,2}:\d{2}))?(?:[^>]*?\s(\.?\+\+?\d+[dwmy]))?[^>]*>"
)
TITLE_RE = re.compile(r"^#\+title:\s*(.+)$", re.IGNORECASE)
ALIASES_RE = re.compile(r"^:ROAM_ALIASES:\s*(.+)$", re.IGNORECASE)
ALIAS_TOKEN_RE = re.compile(r'"([^"]+)"|(\S+)')


@dataclass(frozen=True)
class Planning:
    kind: str
    date: dt.date
    time: str | None
    repeater: str | None


@dataclass(frozen=True)
class Heading:
    path: Path
    line: int
    keyword: str | None
    title: str
    tags: tuple[str, ...]
    plannings: tuple[Planning, ...]


@dataclass(frozen=True)
class AgendaEntry:
    date: dt.date
    heading: Heading
    planning: Planning
    overdue_days: int


def parse_heading(text: str) -> tuple[str | None, str, tuple[str, ...]] | None:
    match = HEADING_RE.match(text)
    if match is None:
        return None
    title = match.group(3)
    tags: tuple[str, ...] = ()
    tag_match = TAGS_RE.search(title)
    if tag_match:
        tags = tuple(t for t in tag_match.group(1).split(":") if t)
        title = title[: tag_match.start()]
    return match.group(2), title, tags


def parse_plannings(text: str) -> tuple[Planning, ...]:
    return tuple(
        Planning(kind=m.group(1), date=dt.date.fromisoformat(m.group(2)), time=m.group(3), repeater=m.group(4))
        for m in PLANNING_RE.finditer(text)
    )


def iter_headings(path: Path) -> Iterator[Heading]:
    lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
    for index, text in enumerate(lines):
        if not text.startswith("*"):
            continue
        parsed = parse_heading(text)
        if parsed is None:
            continue
        keyword, title, tags = parsed
        # SCHEDULED/DEADLINE は見出しの直後の行に置かれる。
        following = lines[index + 1] if index + 1 < len(lines) else ""
        yield Heading(path, index + 1, keyword, title, tags, parse_plannings(following))


def iter_org_files(root: Path, include_archive: bool) -> Iterator[Path]:
    for path in sorted(root.rglob("*.org")):
        relative = path.relative_to(root).parts
        if any(part.startswith(".") for part in relative):
            continue
        if not include_archive and relative[0] == "archive":
            continue
        yield path


def add_interval(date: dt.date, amount: int, unit: str) -> dt.date:
    if unit == "d":
        return date + dt.timedelta(days=amount)
    if unit == "w":
        return date + dt.timedelta(weeks=amount)
    months = amount * (12 if unit == "y" else 1)
    month_index = date.month - 1 + months
    year, month = date.year + month_index // 12, month_index % 12 + 1
    # 月末日を超える日付は、その月の末日に丸める。
    return dt.date(year, month, min(date.day, calendar.monthrange(year, month)[1]))


def first_occurrence_on_or_after(planning: Planning, start: dt.date) -> dt.date:
    if planning.repeater is None or planning.date >= start:
        return planning.date
    match = re.fullmatch(r"\.?\+\+?(\d+)([dwmy])", planning.repeater)
    if match is None:
        return planning.date
    amount, unit = int(match.group(1)), match.group(2)
    date = planning.date
    while date < start:
        date = add_interval(date, amount, unit)
    return date


def agenda_entries(headings: list[Heading], start: dt.date, end: dt.date, today: dt.date) -> list[AgendaEntry]:
    entries = []
    for heading in headings:
        if heading.keyword not in OPEN_KEYWORDS:
            continue
        for planning in heading.plannings:
            if planning.repeater is None and planning.date < today:
                if start <= today <= end:
                    entries.append(AgendaEntry(today, heading, planning, (today - planning.date).days))
                continue
            date = first_occurrence_on_or_after(planning, start)
            if date <= end:
                entries.append(AgendaEntry(date, heading, planning, 0))
    return sorted(entries, key=lambda e: (e.date, -e.overdue_days, e.planning.time or "99:99", e.heading.title))


def agenda_range(span: str, today: dt.date) -> tuple[dt.date, dt.date]:
    if span == "today":
        return today, today
    if span == "week":
        return today, today + dt.timedelta(days=6)
    date = dt.date.fromisoformat(span)
    return date, date


def journal_path(root: Path, date: dt.date) -> Path:
    return root / "journal" / f"{date:%Y%m%d}.org"


def journal_day_heading(date: dt.date) -> str:
    return f"* {date:%A}, {date:%m/%d/%Y}\n"


def journal_entry(title: str, body: str, now: dt.datetime) -> str:
    text = f"** {now:%H:%M} {title}\n"
    if body.strip():
        text += body.rstrip("\n") + "\n"
    return text


def node_titles(path: Path) -> tuple[str | None, tuple[str, ...]]:
    title, aliases = None, ()
    with path.open(encoding="utf-8", errors="replace") as handle:
        for _, text in zip(range(30), handle):
            if title is None and (m := TITLE_RE.match(text.strip())):
                title = m.group(1).strip()
            if m := ALIASES_RE.match(text.strip()):
                aliases = tuple(a or b for a, b in ALIAS_TOKEN_RE.findall(m.group(1)))
    return title, aliases


def relative(root: Path, path: Path) -> str:
    return str(path.relative_to(root))


def format_heading(root: Path, heading: Heading) -> str:
    tags = f"  :{':'.join(heading.tags)}:" if heading.tags else ""
    plans = "".join(f"  {p.kind[0]}:{p.date.isoformat()}" for p in heading.plannings)
    return f"{relative(root, heading.path)}:{heading.line}\t{heading.keyword}\t{heading.title}{tags}{plans}"


def command_todo(root: Path, args: argparse.Namespace) -> None:
    for path in iter_org_files(root, args.include_archive):
        for heading in iter_headings(path):
            if heading.keyword not in OPEN_KEYWORDS:
                continue
            if args.tag and args.tag not in heading.tags:
                continue
            if args.state and heading.keyword != args.state:
                continue
            print(format_heading(root, heading))


def command_agenda(root: Path, args: argparse.Namespace) -> None:
    today = dt.date.today()
    start, end = agenda_range(args.span, today)
    directory = root if args.all else root / "projects"
    headings = [h for path in iter_org_files(directory, args.include_archive) for h in iter_headings(path)]
    current = None
    for entry in agenda_entries(headings, start, end, today):
        if entry.date != current:
            current = entry.date
            print(f"{entry.date:%Y-%m-%d %a}")
        time = entry.planning.time or "     "
        note = f" (期限切れ {entry.overdue_days}日)" if entry.overdue_days else ""
        repeat = f" [{entry.planning.repeater}]" if entry.planning.repeater else ""
        location = f"{relative(root, entry.heading.path)}:{entry.heading.line}"
        print(
            f"  {time}  {entry.planning.kind}{note}{repeat}  {entry.heading.keyword}  {entry.heading.title}  {location}"
        )


def command_journal(root: Path, args: argparse.Namespace) -> None:
    date = dt.date.fromisoformat(args.date) if args.date else dt.date.today()
    path = journal_path(root, date)
    if not path.exists():
        print(f"journal がない: {relative(root, path)}", file=sys.stderr)
        sys.exit(1)
    sys.stdout.write(path.read_text(encoding="utf-8"))


def command_journal_add(root: Path, args: argparse.Namespace) -> None:
    now = dt.datetime.now()
    path = journal_path(root, now.date())
    body = "" if sys.stdin.isatty() else sys.stdin.read()
    path.parent.mkdir(parents=True, exist_ok=True)
    prefix = "" if path.exists() else journal_day_heading(now.date())
    if path.exists() and not path.read_text(encoding="utf-8").endswith("\n"):
        prefix = "\n"
    with path.open("a", encoding="utf-8") as handle:
        handle.write(prefix + journal_entry(args.title, body, now))
    print(relative(root, path))


def command_node(root: Path, args: argparse.Namespace) -> None:
    query = args.query.casefold()
    for path in iter_org_files(root, args.include_archive):
        title, aliases = node_titles(path)
        if title is None:
            continue
        if any(query in name.casefold() for name in (title, *aliases)):
            print(f"{relative(root, path)}\t{title}")


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="org-files")
    sub = parser.add_subparsers(dest="command", required=True)

    todo = sub.add_parser("todo", help="未完了の見出しを一覧する")
    todo.add_argument("--tag")
    todo.add_argument("--state", choices=OPEN_KEYWORDS)
    todo.add_argument("--include-archive", action="store_true")
    todo.set_defaults(handler=command_todo)

    agenda = sub.add_parser("agenda", help="SCHEDULED/DEADLINE を日付順に出す")
    agenda.add_argument("span", nargs="?", default="today", help="today | week | YYYY-MM-DD")
    agenda.add_argument("--all", action="store_true", help="projects/ 以外も対象にする")
    agenda.add_argument("--include-archive", action="store_true")
    agenda.set_defaults(handler=command_agenda)

    journal = sub.add_parser("journal", help="journal を読む")
    journal.add_argument("date", nargs="?", help="YYYY-MM-DD (省略時は今日)")
    journal.set_defaults(handler=command_journal)

    journal_add = sub.add_parser("journal-add", help="今日の journal に追記する (本文は標準入力)")
    journal_add.add_argument("title")
    journal_add.set_defaults(handler=command_journal_add)

    node = sub.add_parser("node", help="org-roam ノードをタイトルと別名で探す")
    node.add_argument("query")
    node.add_argument("--include-archive", action="store_true")
    node.set_defaults(handler=command_node)
    return parser


def main() -> None:
    root = Path(os.environ.get("ORG_FILES_ROOT", Path.home() / "ghq/github.com/keimoriyama/org-files"))
    args = build_parser().parse_args()
    args.handler(root, args)


if __name__ == "__main__":
    main()
