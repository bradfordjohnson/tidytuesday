#!/usr/bin/env python3
"""CLI utilities for managing TidyTuesday weeks and generating the standalone gallery."""

from __future__ import annotations

import argparse
import re
import sys
from datetime import date, timedelta
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent
TIDYTUESDAY_DIR = REPO_ROOT / "tidytuesday"
GALLERY_QMD = REPO_ROOT / "tidytuesday.qmd"

GITHUB_USER = "bradfordjohnson"
GITHUB_REPO = "tidytuesday"
GITHUB_BRANCH = "main"
RAW_BASE = f"https://raw.githubusercontent.com/{GITHUB_USER}/{GITHUB_REPO}/{GITHUB_BRANCH}/tidytuesday"
BLOB_BASE = f"https://github.com/{GITHUB_USER}/{GITHUB_REPO}/blob/{GITHUB_BRANCH}/tidytuesday"

WEEK_RE = re.compile(r"^\d{4}-\d{2}-\d{2}$")
QMD_ENTRY_RE = re.compile(
    r"^\[(?P<title>.+?)\]\{\.tt-title\}\s+\[(?P<week>\d{4}-\d{2}-\d{2})",
    re.MULTILINE,
)


def upcoming_tuesday() -> date:
    today = date.today()
    days_ahead = (1 - today.weekday()) % 7
    if days_ahead == 0:
        days_ahead = 7
    return today + timedelta(days=days_ahead)


def parse_week(value: str | None, force: bool = False) -> date:
    if value is None:
        return upcoming_tuesday()
    try:
        parsed = date.fromisoformat(value)
    except ValueError as exc:
        raise SystemExit(f"Invalid date '{value}'. Expected YYYY-MM-DD.") from exc
    if parsed.weekday() != 1 and not force:
        raise SystemExit(
            f"{parsed.isoformat()} is a {parsed.strftime('%A')}, not a Tuesday. "
            "Pass --force to create it anyway."
        )
    return parsed


def parse_existing_titles() -> dict[str, str]:
    if not GALLERY_QMD.exists():
        return {}
    text = GALLERY_QMD.read_text(encoding="utf-8")
    return {
        m.group("week"): m.group("title").strip()
        for m in QMD_ENTRY_RE.finditer(text)
    }


def discover_week_dirs() -> list[Path]:
    weeks: list[Path] = []
    if not TIDYTUESDAY_DIR.exists():
        return weeks
    for year_dir in sorted(TIDYTUESDAY_DIR.iterdir(), reverse=True):
        if not year_dir.is_dir() or not year_dir.name.isdigit():
            continue
        for week_dir in sorted(year_dir.iterdir(), reverse=True):
            if week_dir.is_dir() and WEEK_RE.match(week_dir.name):
                weeks.append(week_dir)
    return weeks


def cmd_new(args: argparse.Namespace) -> int:
    d = parse_week(args.date, force=args.force)
    week_str = d.isoformat()
    rel_dir = f"tidytuesday/{d.year}/{week_str}"
    folder = REPO_ROOT / rel_dir
    folder.mkdir(parents=True, exist_ok=True)

    code_path = folder / "code.R"
    if code_path.exists():
        print(f"Already exists: {rel_dir}/code.R")
    else:
        template = (
            "library(tidyverse)\n"
            "library(tidytuesdayR)\n"
            "library(camcorder)\n\n"
            f'tuesdata <- tt_load("{week_str}")\n\n'
            "gg_record(\n"
            f'  dir = "{rel_dir}/temp",\n'
            '  device = "png",\n'
            "  width = 10,\n"
            "  height = 8,\n"
            '  units = "in",\n'
            "  dpi = 320\n"
            ")\n\n"
            f'# ggsave("{rel_dir}/image.png", width = 10, height = 8, dpi = 320)\n\n'
            "# gg_playback(\n"
            "#   frame_duration = 0.15,\n"
            "#   image_resize = 1080,\n"
            f'#   name = "{rel_dir}/animated.gif",\n'
            "#   playback = FALSE\n"
            "# )\n"
        )
        code_path.write_text(template, encoding="utf-8")
        print(f"Created {rel_dir}/code.R")

    return 0


def build_gallery_items() -> list[dict]:
    titles = parse_existing_titles()
    items: list[dict] = []

    for week_dir in discover_week_dirs():
        if not (week_dir / "image.png").exists():
            continue
        week = week_dir.name
        year = int(week[:4])
        item: dict = {
            "week": week,
            "year": year,
            "title": titles.get(week, week),
            "image": f"{RAW_BASE}/{year}/{week}/image.png",
        }
        if (week_dir / "code.R").exists():
            item["code"] = f"{BLOB_BASE}/{year}/{week}/code.R"
        items.append(item)

    items.sort(key=lambda x: x["week"], reverse=True)
    return items


QMD_HEADER = """---
title: TidyTuesday
description: Weekly visualizations in R and ggplot2 exploring public datasets.
toc-title: Year
lightbox: true
---

```{=html}
<style>
  h2.tt-year {
    font-size: 1.15rem;
    font-weight: 700;
    letter-spacing: -0.01em;
    color: var(--bs-heading-color);
    border-bottom: 1px solid var(--bs-border-color);
    padding-bottom: 0.5rem;
    margin-top: 3.25rem;
    margin-bottom: 0.75rem;
  }

  h2.tt-year::after {
    content: attr(data-count);
    margin-left: 0.6rem;
    font-size: 0.85rem;
    font-weight: 400;
    color: var(--bs-secondary-color);
  }

  .tt-grid {
    display: grid;
    grid-template-columns: repeat(3, minmax(0, 1fr));
    gap: 2.75rem 1.75rem;
    margin: 0.5rem 0 3.25rem;
  }

  @media (max-width: 900px) {
    .tt-grid {
      grid-template-columns: repeat(2, minmax(0, 1fr));
    }
  }

  @media (max-width: 560px) {
    .tt-grid {
      grid-template-columns: 1fr;
      gap: 3rem;
    }

    .tt-card > p:first-child {
      aspect-ratio: auto;
    }
  }

  .tt-card {
    display: flex;
    flex-direction: column;
  }

  .tt-card > p:first-child {
    margin: 0;
    aspect-ratio: 1 / 1;
    display: flex;
    align-items: center;
    justify-content: center;
  }

  .tt-card > p:first-child a {
    display: flex;
    align-items: center;
    justify-content: center;
    width: 100%;
    height: 100%;
  }

  .tt-card img {
    max-width: 100%;
    max-height: 100%;
    width: auto;
    height: auto;
    object-fit: contain;
    display: block;
    border-radius: 4px;
  }

  .tt-card > p:last-child {
    margin: 0.6rem 0 0;
    font-size: 0.8rem;
    line-height: 1.4;
    color: var(--bs-secondary-color);
  }

  .tt-grid .tt-title {
    display: block;
    font-size: 0.88rem;
    font-weight: 600;
    color: var(--bs-heading-color);
    margin-bottom: 0.12rem;
  }

  .tt-grid .tt-meta {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 0.5rem;
  }

  .tt-grid .tt-meta a {
    color: inherit;
    text-decoration: none;
    white-space: nowrap;
  }

  .tt-grid .tt-meta a:hover {
    color: var(--bs-link-color);
  }
</style>
```
"""


def cmd_gallery(_args: argparse.Namespace) -> int:
    items = build_gallery_items()
    by_year: dict[int, list[dict]] = {}
    for item in items:
        by_year.setdefault(item["year"], []).append(item)

    sections: list[str] = [QMD_HEADER.rstrip()]
    for year in sorted(by_year.keys(), reverse=True):
        year_items = by_year[year]
        count_label = f"{len(year_items)} visual{'s' if len(year_items) != 1 else ''}"
        lines = [f'## {year} {{#year-{year} .tt-year data-count="{count_label}"}}', "", "::: {.tt-grid}"]
        for item in year_items:
            title_attr = item["title"].replace('"', "'")
            element_text = f"{item['title']} ({item['week']})".replace('"', "'")
            meta = item["week"]
            if item.get("code"):
                code_attrs = (
                    'data-ui-section="tidytuesday-gallery" '
                    'data-element-type="code-link" '
                    f'data-element-text="{element_text}"'
                )
                meta += f" [Source \u2197]({item['code']}){{{code_attrs}}}"
            img_attrs = (
                f'group="{year}" loading="lazy" '
                f'fig-alt="{title_attr}" '
                f'description="{title_attr} \u2014 {item["week"]}" '
                'data-track-click="true" '
                'data-ui-section="tidytuesday-gallery" '
                'data-element-type="visual" '
                f'data-element-text="{element_text}" '
                f'data-target-url="{item["image"]}"'
            )
            lines.extend(
                [
                    ":::: {.tt-card}",
                    f'![]({item["image"]}){{{img_attrs}}}',
                    "",
                    f"[{item['title']}]{{.tt-title}} [{meta}]{{.tt-meta}}",
                    "::::",
                    "",
                ]
            )
        lines.append(":::")
        sections.append("\n".join(lines))

    GALLERY_QMD.write_text("\n\n".join(sections) + "\n", encoding="utf-8")
    print(f"Generated {GALLERY_QMD.name} with {len(items)} visuals.")
    return 0


def cmd_check(_args: argparse.Namespace) -> int:
    issues: list[str] = []
    week_dirs = discover_week_dirs()
    disk_weeks = {d.name: d for d in week_dirs}
    qmd_weeks = set(parse_existing_titles().keys())

    for week, folder in sorted(disk_weeks.items()):
        rel = folder.relative_to(REPO_ROOT)
        if not (folder / "image.png").exists():
            issues.append(f"Missing image.png: {rel}")
        code = folder / "code.R"
        if not code.exists():
            issues.append(f"Missing code.R: {rel}")
        elif code.stat().st_size == 0:
            issues.append(f"Empty code.R: {rel}")
        if (folder / "animation.gif").exists():
            issues.append(f"Non-standard GIF name (expected animated.gif): {rel}/animation.gif")
        if (folder / "image.png").exists() and week not in qmd_weeks:
            issues.append(f"Missing from tidytuesday.qmd (run `gallery`): {week}")

    for week in sorted(qmd_weeks):
        if week not in disk_weeks:
            issues.append(f"Orphaned entry in tidytuesday.qmd (no folder): {week}")
        elif not (disk_weeks[week] / "image.png").exists():
            issues.append(f"Entry in tidytuesday.qmd has no image.png: {week}")

    if issues:
        print(f"Found {len(issues)} issue(s):")
        for issue in issues:
            print(f"  - {issue}")
        return 1

    print(f"All checks passed ({len(disk_weeks)} weeks verified).")
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="tt.py",
        description="TidyTuesday repository utilities.",
    )
    sub = parser.add_subparsers(dest="command", required=True)

    p_new = sub.add_parser("new", help="Scaffold a new TidyTuesday week folder.")
    p_new.add_argument("date", nargs="?", help="Week date (YYYY-MM-DD). Defaults to upcoming Tuesday.")
    p_new.add_argument("--force", action="store_true", help="Allow non-Tuesday dates.")
    p_new.set_defaults(func=cmd_new)

    p_gallery = sub.add_parser("gallery", help="Sync standalone tidytuesday.qmd gallery with repo weeks.")
    p_gallery.set_defaults(func=cmd_gallery)

    p_check = sub.add_parser("check", help="Validate week folders and tidytuesday.qmd.")
    p_check.set_defaults(func=cmd_check)

    return parser


def main() -> int:
    parser = build_parser()
    args = parser.parse_args()
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
