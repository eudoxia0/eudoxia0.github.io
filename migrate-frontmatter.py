#!/usr/bin/env python3
"""Convert Jekyll YAML frontmatter to Zola TOML frontmatter in-place."""

import argparse
import datetime
import re
from pathlib import Path
from typing import Any
import yaml

# Standard Zola page frontmatter keys that stay at the top level
ZOLA_STANDARD_KEYS = {
    "title",
    "description",
    "date",
    "updated",
    "weight",
    "draft",
    "slug",
    "path",
    "aliases",
    "authors",
    "in_search_index",
    "template",
}

# Jekyll keys to rename to Zola equivalents
KEY_MAP = {
    "summary": "description",
}

# Jekyll keys that belong under [taxonomies] in Zola
TAXONOMY_KEYS = {"tags", "categories"}

FRONTMATTER_RE = re.compile(r"\A---\r?\n(.*?)\r?\n---(?:\r?\n|\Z)", re.DOTALL)


def format_toml_value(value: Any) -> str:
    """Serialize a Python value to a TOML-formatted string."""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, (int, float)):
        return str(value)
    if isinstance(value, (datetime.datetime, datetime.date)):
        return value.isoformat()
    if isinstance(value, list):
        items = ", ".join(format_toml_value(item) for item in value)
        return f"[{items}]"
    if isinstance(value, str):
        # Use multiline basic strings for strings containing newlines
        if "\n" in value:
            cleaned = value.rstrip("\n")
            escaped = cleaned.replace("\\", "\\\\").replace('"""', '\\"""')
            return f'"""\n{escaped}"""'
        escaped = value.replace("\\", "\\\\").replace('"', '\\"')
        return f'"{escaped}"'
    raise TypeError(f"Unsupported frontmatter value type: {type(value).__name__}")


def build_toml_frontmatter(data: dict[str, Any]) -> str:
    """Convert a parsed YAML dict into Zola TOML frontmatter."""
    top_level: dict[str, Any] = {}
    taxonomies: dict[str, Any] = {}
    extra: dict[str, Any] = {}

    for key, value in data.items():
        if value is None:
            continue
        mapped_key = KEY_MAP.get(key, key)

        if mapped_key in ZOLA_STANDARD_KEYS:
            top_level[mapped_key] = value
        elif mapped_key in TAXONOMY_KEYS:
            taxonomies[mapped_key] = value
        else:
            extra[mapped_key] = value

    lines = ["+++"]

    for key, value in top_level.items():
        lines.append(f"{key} = {format_toml_value(value)}")

    if taxonomies:
        lines.append("")
        lines.append("[taxonomies]")
        for key, value in taxonomies.items():
            # Zola taxonomies expect lists of strings
            if isinstance(value, str):
                value = value.split()
            lines.append(f"{key} = {format_toml_value(value)}")

    if extra:
        lines.append("")
        lines.append("[extra]")
        for key, value in extra.items():
            lines.append(f"{key} = {format_toml_value(value)}")

    lines.append("+++")
    return "\n".join(lines) + "\n"


def process_file(path: Path, dry_run: bool = False) -> bool:
    """Update a single Markdown file's frontmatter. Returns True if modified."""
    content = path.read_text(encoding="utf-8")
    match = FRONTMATTER_RE.match(content)

    if not match:
        return False

    yaml_text = match.group(1)
    data = yaml.safe_load(yaml_text)

    if not isinstance(data, dict):
        return False

    new_frontmatter = build_toml_frontmatter(data)
    body = content[match.end() :]
    new_content = new_frontmatter + body

    if dry_run:
        print(f"=== {path} ===")
        print(new_frontmatter)
    else:
        path.write_text(new_content, encoding="utf-8")
        print(f"Updated: {path}")

    return True


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Convert Jekyll YAML frontmatter to Zola TOML in-place."
    )
    parser.add_argument(
        "target",
        type=Path,
        help="Path to a Markdown file or directory of Markdown files.",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Print converted frontmatter without modifying files.",
    )
    args = parser.parse_args()

    if args.target.is_file():
        files = [args.target]
    elif args.target.is_dir():
        files = sorted(args.target.rglob("*.md"))
    else:
        raise SystemExit(f"Path not found: {args.target}")

    updated = sum(process_file(f, dry_run=args.dry_run) for f in files)
    action = "Would update" if args.dry_run else "Updated"
    print(f"\n{action} {updated} of {len(files)} file(s).")


if __name__ == "__main__":
    main()
