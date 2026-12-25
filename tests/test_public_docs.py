"""Links in the documentation resolve, and no tracked file carries a private path."""

from __future__ import annotations

import os
import re
import subprocess
from pathlib import Path
from urllib.parse import unquote

import pytest

ROOT = Path(__file__).resolve().parents[1]
TEXT_SUFFIXES = {".bat", ".csv", ".json", ".md", ".py", ".R", ".toml", ".txt", ".yaml", ".yml"}
LINK = re.compile(r"\]\(<?([^)\s>]+)|<img[^>]+src=\"([^\"]+)")
PRIVATE_PATH = re.compile(r"[A-Za-z]:[\\/]+Users[\\/]")
LONG_DASHES = ("\u2013", "\u2014")


def skipped(folder: str) -> bool:
    """Hidden folders hold tool settings, not project files."""
    return folder.startswith(".")


def project_files() -> list[Path]:
    """Files git would publish, so local notes are ignored. Without git, every file in the tree."""
    try:
        out = subprocess.run(
            ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
            cwd=ROOT, capture_output=True, check=True,
        ).stdout.decode("utf-8")
        files = [ROOT / name for name in out.split("\0") if name]
    except (OSError, subprocess.CalledProcessError):
        files = []
        for folder, dirs, names in os.walk(ROOT):
            dirs[:] = [d for d in dirs if not skipped(d)]
            files += [Path(folder) / name for name in names]
    return [f for f in files if f.is_file() and not any(map(skipped, f.relative_to(ROOT).parts[:-1]))]


FILES = project_files()
MARKDOWN = [f for f in FILES if f.suffix == ".md"]


def test_the_front_page_is_checked() -> None:
    assert ROOT / "README.md" in MARKDOWN


@pytest.mark.parametrize("page", MARKDOWN, ids=lambda p: p.relative_to(ROOT).as_posix())
def test_markdown_links_resolve_and_use_plain_dashes(page: Path) -> None:
    text = page.read_text(encoding="utf-8")
    targets = [unquote(a or b).split("#")[0] for a, b in LINK.findall(text)]
    missing = [t for t in targets if t and not re.match(r"[a-z]+:", t) and not (page.parent / t).exists()]
    assert not missing
    if "archive" not in page.relative_to(ROOT).parts:  # archived pages keep their original wording
        assert not [dash for dash in LONG_DASHES if dash in text]


def test_no_private_paths() -> None:
    # Raw data tables are skipped for speed: they are downloads, not something we write.
    texts = [f for f in FILES if f.suffix in TEXT_SUFFIXES and not (f.suffix == ".csv" and (ROOT / "data") in f.parents)]
    found = [f.relative_to(ROOT).as_posix() for f in texts if PRIVATE_PATH.search(f.read_text(encoding="utf-8", errors="replace"))]
    assert not found
