import datetime as dt
from pathlib import Path

import pytest

from org_query import (
    Heading,
    Planning,
    add_interval,
    agenda_entries,
    first_occurrence_on_or_after,
    iter_headings,
    journal_day_heading,
    journal_entry,
    node_titles,
    parse_heading,
    parse_plannings,
)

D = dt.date


def heading(keyword: str | None, *plannings: Planning) -> Heading:
    return Heading(Path("p.org"), 1, keyword, "task", (), plannings)


def test_parse_heading_reads_keyword_title_and_tags() -> None:
    assert parse_heading("** TODO 論文を読む  :lab:paper:") == ("TODO", "論文を読む", ("lab", "paper"))


def test_parse_heading_without_keyword() -> None:
    assert parse_heading("* メモ") == (None, "メモ", ())


def test_parse_heading_rejects_non_heading() -> None:
    assert parse_heading("*強調* の文") is None


def test_parse_plannings_reads_time_and_repeater() -> None:
    assert parse_plannings("SCHEDULED: <2026-08-05 Wed 10:00 +1w> DEADLINE: <2026-08-10 Mon>") == (
        Planning("SCHEDULED", D(2026, 8, 5), "10:00", "+1w"),
        Planning("DEADLINE", D(2026, 8, 10), None, None),
    )


def test_parse_plannings_ignores_closed_timestamp() -> None:
    assert parse_plannings("CLOSED: [2026-04-07 Tue 09:45]") == ()


def test_iter_headings_takes_planning_from_next_line(tmp_path: Path) -> None:
    path = tmp_path / "a.org"
    path.write_text("* TODO a\nDEADLINE: <2026-01-02 Fri>\n* DONE b\n", encoding="utf-8")
    result = list(iter_headings(path))
    assert [(h.line, h.keyword, h.plannings) for h in result] == [
        (1, "TODO", (Planning("DEADLINE", D(2026, 1, 2), None, None),)),
        (3, "DONE", ()),
    ]


@pytest.mark.parametrize(
    ("date", "amount", "unit", "expected"),
    [
        (D(2026, 1, 1), 3, "d", D(2026, 1, 4)),
        (D(2026, 1, 1), 1, "w", D(2026, 1, 8)),
        (D(2026, 12, 15), 1, "m", D(2027, 1, 15)),
        (D(2026, 1, 31), 1, "m", D(2026, 2, 28)),
        (D(2024, 2, 29), 1, "y", D(2025, 2, 28)),
    ],
)
def test_add_interval(date: dt.date, amount: int, unit: str, expected: dt.date) -> None:
    assert add_interval(date, amount, unit) == expected


def test_first_occurrence_advances_repeater_into_range() -> None:
    planning = Planning("SCHEDULED", D(2026, 12, 2), None, "+1w")
    assert first_occurrence_on_or_after(planning, D(2026, 12, 17)) == D(2026, 12, 23)


def test_first_occurrence_keeps_future_date() -> None:
    planning = Planning("SCHEDULED", D(2026, 12, 20), None, "+1w")
    assert first_occurrence_on_or_after(planning, D(2026, 12, 17)) == D(2026, 12, 20)


def test_agenda_shows_open_items_in_range_and_overdue_on_today() -> None:
    today = D(2026, 12, 17)
    in_range = heading("TODO", Planning("DEADLINE", D(2026, 12, 19), None, None))
    overdue = heading("WAIT", Planning("DEADLINE", D(2026, 12, 14), None, None))
    done = heading("DONE", Planning("DEADLINE", D(2026, 12, 18), None, None))
    later = heading("TODO", Planning("DEADLINE", D(2026, 12, 30), None, None))
    entries = agenda_entries([in_range, overdue, done, later], today, D(2026, 12, 23), today)
    assert [(e.date, e.heading.keyword, e.overdue_days) for e in entries] == [
        (today, "WAIT", 3),
        (D(2026, 12, 19), "TODO", 0),
    ]


def test_agenda_omits_overdue_when_range_excludes_today() -> None:
    today = D(2026, 12, 17)
    overdue = heading("TODO", Planning("DEADLINE", D(2026, 12, 1), None, None))
    assert agenda_entries([overdue], D(2026, 12, 20), D(2026, 12, 20), today) == []


def test_journal_format_matches_org_journal() -> None:
    now = dt.datetime(2026, 12, 17, 9, 5)
    assert journal_day_heading(now.date()) == "* Thursday, 12/17/2026\n"
    assert journal_entry("進捗", "本文\n", now) == "** 09:05 進捗\n本文\n"
    assert journal_entry("見出しだけ", "", now) == "** 09:05 見出しだけ\n"


def test_node_titles_reads_title_and_quoted_aliases(tmp_path: Path) -> None:
    path = tmp_path / "n.org"
    path.write_text(
        ':PROPERTIES:\n:ID: x\n:ROAM_ALIASES: "Bayes Opt" BO\n:END:\n#+title: ベイズ最適化\n',
        encoding="utf-8",
    )
    assert node_titles(path) == ("ベイズ最適化", ("Bayes Opt", "BO"))


def test_node_titles_without_title(tmp_path: Path) -> None:
    path = tmp_path / "n.org"
    path.write_text("* 見出し\n", encoding="utf-8")
    assert node_titles(path) == (None, ())
