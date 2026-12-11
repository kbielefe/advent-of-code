#!/usr/bin/env python3
"""Rebuild docs/ from the year directories and the pictures in advent.db.

The page shows a scenario picture and highlighted Haskell. It does not run code.
"""

import html
import json
import re
import shutil
import sqlite3
import sys
from pathlib import Path

PRIVATE_LINE = 40
KEYWORDS = set(
    "case class data default deriving do else foreign if import in infix infixl infixr instance let module newtype of then type where ccall export qualified hiding as".split()
)
ASSETS = Path(__file__).resolve().parents[1] / "assets"


def repo_root() -> Path:
    for parent in Path(__file__).resolve().parents:
        if (parent / "AGENTS.md").is_file() and (parent / "haskell").is_dir():
            return parent
    raise SystemExit("Could not find the repository root.")


def main() -> None:
    root = repo_root()
    db_path = root / "advent.db"
    out = root / "docs"
    if out.resolve() == root.resolve() or out.resolve() == Path("/"):
        raise SystemExit("Refusing to replace that directory.")
    days = source_days(root)
    snippets, titles = private_material(db_path, days)
    kept = []
    skipped = []
    rendered = []
    for day in days:
        page = render_day(day, titles.get((day.year, day.day), ""), len(days))
        blob = "\n".join(page.texts)
        if quoted(blob, snippets):
            skipped.append(day)
            continue
        kept.append(day)
        rendered.append(page)
    # Prev and next only walk days that are actually published.
    final = []
    for index, page in enumerate(rendered):
        final.append(render_day(page.day, titles.get((page.day.year, page.day.day), ""), len(rendered), index, rendered))
        if quoted("\n".join(final[-1].texts), snippets):
            raise SystemExit(f"Skipped check failed for {page.day.year}/{page.day.day}.")
    write_site(out, final, snippets)
    for day in final:
        print(f"Published {day.day.year}/{day.day.day}.")
    for day in skipped:
        print(f"Skipped {day.year}/{day.day}: the source quotes a stored puzzle or input line.")


class Day:
    def __init__(self, year: int, day: int, directory: Path):
        self.year = year
        self.day = day
        self.directory = directory

    @property
    def scope(self) -> str:
        return f"{self.year}/{self.day}"


class Page:
    def __init__(self, day: Day, html_text: str, picture: bytes | None, picture_name: str | None):
        self.day = day
        self.html_text = html_text
        self.picture = picture
        self.picture_name = picture_name

    @property
    def texts(self) -> list[str]:
        return [self.html_text]


def source_days(root: Path) -> list[Day]:
    found = []
    for year_dir in sorted(path for path in root.iterdir() if path.is_dir() and re.fullmatch(r"\d{4}", path.name)):
        year = int(year_dir.name)
        for day_dir in sorted(year_dir.iterdir(), key=lambda path: int(path.name) if path.name.isdigit() else 0):
            if not day_dir.is_dir() or not day_dir.name.isdigit():
                continue
            if (day_dir / "Parse.hs").is_file() or (day_dir / "Solve.hs").is_file():
                found.append(Day(year, int(day_dir.name), day_dir))
    return found


def private_material(db_path: Path, days: list[Day]) -> tuple[list[str], dict[tuple[int, int], str]]:
    titles = {}
    snippets: list[str] = []
    if not db_path.is_file():
        return snippets, titles
    db = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        for year, day, text in db.execute("SELECT year, day, text FROM pages WHERE part = 1"):
            title = puzzle_title(text)
            if title:
                titles[(year, day)] = title
        allowed = {title for title in titles.values() if title}
        for (text,) in db.execute("SELECT text FROM pages"):
            snippets.extend(page_lines(text, allowed))
        for (body,) in db.execute("SELECT body FROM inputs"):
            add_snippet(snippets, body)
        for (body,) in db.execute("SELECT input FROM fixtures"):
            add_snippet(snippets, body)
        try:
            for (body,) in db.execute("SELECT input FROM scaffold_fixtures"):
                add_snippet(snippets, body)
        except sqlite3.OperationalError:
            pass
        for (value,) in db.execute("SELECT session_id FROM session"):
            add_snippet(snippets, value, minimum=8)
        try:
            for (value,) in db.execute("SELECT api_key FROM xai_key"):
                add_snippet(snippets, value, minimum=8)
        except sqlite3.OperationalError:
            pass
    finally:
        db.close()
    # A title is allowed on the page. Drop it if it was also collected as a long line.
    titles_only = {title for title in titles.values() if title}
    snippets = [snippet for snippet in snippets if snippet not in titles_only]
    return snippets, {key: titles.get(key, "") for key in ((day.year, day.day) for day in days)}


def add_snippet(snippets: list[str], value: str | None, minimum: int = PRIVATE_LINE) -> None:
    if not isinstance(value, str):
        return
    text = value.strip()
    if len(text) > minimum:
        snippets.append(text)


def puzzle_title(page: str | None) -> str:
    if not isinstance(page, str):
        return ""
    match = re.search(r"<h2\b[^>]*>([\s\S]*?)</h2>", page, re.IGNORECASE)
    if not match:
        return ""
    text = re.sub(r"\s+", " ", decode_text(re.sub(r"<[^>]+>", " ", match.group(1)))).strip()
    text = re.sub(r"^---\s*", "", text)
    text = re.sub(r"\s*---$", "", text).strip()
    named = re.search(r"Day\s+\d+\s*:\s*(.+)$", text, re.IGNORECASE)
    if not named:
        return ""
    return re.sub(r"\s*---$", "", named.group(1)).strip()


def page_lines(page: str, allowed: set[str]) -> list[str]:
    text = decode_text(page)
    text = re.sub(r"<script\b[^>]*>[\s\S]*?</script>", "\n", text, flags=re.IGNORECASE)
    text = re.sub(r"<style\b[^>]*>[\s\S]*?</style>", "\n", text, flags=re.IGNORECASE)
    text = re.sub(r"</(?:p|div|li|h1|h2|h3|article|pre|tr)>", "\n", text, flags=re.IGNORECASE)
    text = re.sub(r"<br\s*/?>", "\n", text, flags=re.IGNORECASE)
    text = re.sub(r"<[^>]+>", " ", text)
    lines = []
    for raw in text.splitlines():
        line = re.sub(r"\s+", " ", raw).strip()
        if len(line) <= PRIVATE_LINE or line in allowed or re.match(r"^(?:---\s*)?Day\s+\d+\s*:", line, re.IGNORECASE):
            continue
        lines.append(line)
    return lines


def decode_text(value: str) -> str:
    value = re.sub(r"&nbsp;", " ", value, flags=re.IGNORECASE)
    value = re.sub(r"&quot;", '"', value, flags=re.IGNORECASE)
    value = re.sub(r"&#39;|&apos;", "'", value, flags=re.IGNORECASE)
    value = re.sub(r"&lt;", "<", value, flags=re.IGNORECASE)
    value = re.sub(r"&gt;", ">", value, flags=re.IGNORECASE)
    return re.sub(r"&amp;", "&", value, flags=re.IGNORECASE)


def quoted(text: str, snippets: list[str]) -> str | None:
    for snippet in snippets:
        if snippet and snippet in text:
            return snippet
    return None


def render_day(day: Day, title: str, _count: int, index: int | None = None, pages: list[Page] | None = None) -> Page:
    picture, picture_name = load_picture(day)
    prev_href, next_href = neighbor_hrefs(day, index, pages)
    body = day_html(day, title, picture_name, prev_href, next_href)
    return Page(day, body, picture, picture_name)


def neighbor_hrefs(day: Day, index: int | None, pages: list[Page] | None) -> tuple[str | None, str | None]:
    if index is None or pages is None:
        return None, None

    def href(other: Day) -> str:
        if other.year == day.year:
            return f"../{other.day}/"
        return f"../../{other.year}/{other.day}/"

    prev_href = href(pages[index - 1].day) if index > 0 else None
    next_href = href(pages[index + 1].day) if index + 1 < len(pages) else None
    return prev_href, next_href


def load_picture(day: Day) -> tuple[bytes | None, str | None]:
    db_path = day.directory.parents[1] / "advent.db"
    if not db_path.is_file():
        return None, None
    db = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        row = db.execute(
            "SELECT media_type, bytes FROM pictures WHERE scope = ?",
            (day.scope,),
        ).fetchone()
    except sqlite3.OperationalError:
        return None, None
    finally:
        db.close()
    if row is None:
        return None, None
    media, blob = row
    if media == "image/jpeg":
        return blob, "picture.jpg"
    if media == "image/png":
        return blob, "picture.png"
    return None, None


def day_html(day: Day, title: str, picture_name: str | None, prev_href: str | None, next_href: str | None) -> str:
    prefix = "../../"
    sources = []
    for name in ("Parse.hs", "Solve.hs"):
        path = day.directory / name
        if path.is_file():
            sources.append(
                f'<section><h2 class="file-name">{html.escape(name)}</h2>'
                f'<pre class="source"><code>{highlight(path.read_text(encoding="utf-8"))}</code></pre></section>'
            )
    picture = ""
    if picture_name:
        picture = (
            f'<a class="scenario-link" href="{picture_name}">'
            f'<img class="scenario" src="{picture_name}" alt="Scenario picture" width="1024" height="1024">'
            f"</a>"
        )
    title_html = ""
    if title:
        href = f"https://adventofcode.com/{day.year}/day/{day.day}"
        title_html = (
            f'<a class="puzzle-title" href="{href}" target="_blank" rel="noreferrer">{html.escape(title)}</a>'
        )
    return f"""<!doctype html>
<html lang="en">
<head>
	<meta charset="UTF-8">
	<meta name="viewport" content="width=device-width, initial-scale=1.0">
	<title>December {day.day}</title>
	<link rel="icon" href="{prefix}favicon.svg" type="image/svg+xml">
	<link rel="preconnect" href="https://fonts.googleapis.com">
	<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
	<link href="https://fonts.googleapis.com/css2?family=Inter:wght@400;600&family=Mountains+of+Christmas:wght@700&display=swap" rel="stylesheet">
	<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css">
	<link rel="stylesheet" href="{prefix}site.css">
</head>
<body>
	<div class="snow" id="snow" aria-hidden="true"></div>
	<header class="site-header">
		<a class="brand" href="{prefix}">
			<i class="bi bi-tree-fill" aria-hidden="true"></i>
			<span class="brand-name">Workshop</span>
		</a>
		<a class="repo-link" href="https://github.com/kbielefe/advent-of-code">
			<i class="bi bi-github" aria-hidden="true"></i>
			GitHub
		</a>
	</header>
	<main>
		<section class="hero">
			<div class="day-heading">
				{jump(prev_href, "Previous day", "bi-chevron-left")}
				<h1>December {day.day}</h1>
				{jump(next_href, "Next day", "bi-chevron-right")}
			</div>
			<p class="year-note">{day.year}</p>
			{title_html}
		</section>
		<section class="card day">
			{picture}
			{"".join(sources)}
		</section>
	</main>
	<script type="module">
		import {{ renderSnow }} from "{prefix}snow.js";
		renderSnow(document);
	</script>
</body>
</html>
"""


def jump(href: str | None, label: str, icon: str) -> str:
    if href is None:
        return '<span class="day-jump is-empty"></span>'
    return f'<a class="day-jump" href="{href}" aria-label="{label}"><i class="bi {icon}" aria-hidden="true"></i></a>'


def highlight(source: str) -> str:
    html_out = []
    index = 0
    while index < len(source):
        if source.startswith("{-", index):
            end = close_comment(source, index + 2)
            html_out.append(span("comment", source[index:end]))
            index = end
            continue
        if source.startswith("--", index):
            newline = source.find("\n", index)
            end = len(source) if newline < 0 else newline
            html_out.append(span("comment", source[index:end]))
            index = end
            continue
        if source[index] == '"':
            end = close_string(source, index)
            html_out.append(span("string", source[index:end]))
            index = end
            continue
        if source[index] == "'":
            end = close_char(source, index)
            html_out.append(span("string", source[index:end]))
            index = end
            continue
        word = re.match(r"[A-Za-z_][A-Za-z0-9_']*", source[index:])
        if word:
            text = word.group(0)
            kind = "hole" if text == "undefined" else "kw" if text in KEYWORDS else ""
            html_out.append(span(kind, text) if kind else escape(text))
            index += len(text)
            continue
        html_out.append(escape(source[index]))
        index += 1
    return "".join(html_out)


def close_comment(source: str, index: int) -> int:
    depth = 1
    cursor = index
    while cursor < len(source) and depth > 0:
        if source.startswith("{-", cursor):
            depth += 1
            cursor += 2
            continue
        if source.startswith("-}", cursor):
            depth -= 1
            cursor += 2
            continue
        cursor += 1
    return cursor


def close_string(source: str, index: int) -> int:
    cursor = index + 1
    while cursor < len(source):
        if source[cursor] == "\\":
            cursor += 2
            continue
        cursor += 1
        if source[cursor - 1] == '"':
            return cursor
    return len(source)


def close_char(source: str, index: int) -> int:
    cursor = index + 1
    if cursor < len(source) and source[cursor] == "\\":
        cursor += 2
    else:
        cursor += 1
    if cursor < len(source) and source[cursor] == "'":
        return cursor + 1
    return index + 1


def span(kind: str, text: str) -> str:
    return f'<span class="{kind}">{escape(text)}</span>'


def escape(text: str) -> str:
    return html.escape(text, quote=False)


def write_site(out: Path, pages: list[Page], snippets: list[str]) -> None:
    if out.exists():
        for child in out.iterdir():
            if child.is_dir():
                shutil.rmtree(child)
            else:
                child.unlink()
    else:
        out.mkdir(parents=True)
    for name in ("site.css", "snow.js", "favicon.svg"):
        shutil.copyfile(ASSETS / name, out / name)
    (out / ".nojekyll").write_text("", encoding="utf-8")
    catalog = []
    for page in pages:
        day_dir = out / str(page.day.year) / str(page.day.day)
        day_dir.mkdir(parents=True)
        (day_dir / "index.html").write_text(page.html_text, encoding="utf-8")
        picture_path = None
        if page.picture is not None and page.picture_name is not None:
            (day_dir / page.picture_name).write_bytes(page.picture)
            picture_path = f"{page.day.scope}/{page.picture_name}"
        catalog.append(
            {
                "year": page.day.year,
                "day": page.day.day,
                "title": puzzle_title_from_html(page.html_text),
                "picture": picture_path,
            }
        )
    (out / "catalog.json").write_text(json.dumps({"days": catalog}, indent=2) + "\n", encoding="utf-8")
    newest = pages[-1] if pages else None
    index = index_html(newest)
    (out / "index.html").write_text(index, encoding="utf-8")
    for path in out.rglob("*"):
        if path.suffix in {".html", ".css", ".js", ".json", ".svg"} and quoted(path.read_text(encoding="utf-8"), snippets):
            raise SystemExit(f"{path.relative_to(out)} quotes a stored puzzle or input line.")


def puzzle_title_from_html(page: str) -> str:
    match = re.search(r'class="puzzle-title"[^>]*>([^<]*)</a>', page)
    return html.unescape(match.group(1)) if match else ""


def index_html(newest: Page | None) -> str:
    if newest is None:
        return "<!doctype html><title>Workshop</title><p>Nothing is published yet.</p>\n"
    href = f"{newest.day.year}/{newest.day.day}/"
    return (
        "<!doctype html>\n"
        '<html lang="en"><head><meta charset="UTF-8">'
        f'<meta http-equiv="refresh" content="0; url={href}">'
        f'<link rel="canonical" href="{href}">'
        f"<title>December {newest.day.day}</title></head>"
        f'<body><p><a href="{href}">December {newest.day.day}</a></p></body></html>\n'
    )


def _self_check() -> None:
    sample = highlight('module Parse where -- note\npart1 = "x"\n')
    if 'class="kw"' not in sample or 'class="comment"' not in sample or 'class="string"' not in sample:
        raise SystemExit("The highlighter missed a token.")
    if "&lt;" not in highlight("f x = x < y\n"):
        raise SystemExit("The highlighter did not escape HTML.")


if __name__ == "__main__":
    _self_check()
    try:
        main()
    except BrokenPipeError:
        sys.exit(0)
