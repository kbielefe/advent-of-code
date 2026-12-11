#!/usr/bin/env python3
"""Store one scenario picture in advent.db.

Usage: store-picture.py YEAR DAY FILE
"""

import sqlite3
import sys
from pathlib import Path

LIMIT = 2 * 1024 * 1024


def main() -> None:
    if len(sys.argv) != 4:
        raise SystemExit("usage: store-picture.py YEAR DAY FILE")
    year = int(sys.argv[1])
    day = int(sys.argv[2])
    image = Path(sys.argv[3])
    blob = image.read_bytes()
    if not blob or len(blob) > LIMIT:
        raise SystemExit("The picture must be a file of at most 2 MiB.")
    if blob.startswith(b"\x89PNG\r\n\x1a\n"):
        media = "image/png"
    elif blob.startswith(b"\xff\xd8\xff"):
        media = "image/jpeg"
    else:
        raise SystemExit("The picture must be a PNG or a JPEG.")
    root = next(
        parent
        for parent in Path(__file__).resolve().parents
        if (parent / "AGENTS.md").is_file() and (parent / "haskell").is_dir()
    )
    db = sqlite3.connect(root / "advent.db")
    try:
        db.execute(
            """CREATE TABLE IF NOT EXISTS pictures (
                scope TEXT NOT NULL PRIMARY KEY,
                media_type TEXT NOT NULL CHECK (media_type IN ('image/png', 'image/jpeg')),
                bytes BLOB NOT NULL
            ) STRICT"""
        )
        db.execute(
            """INSERT INTO pictures (scope, media_type, bytes) VALUES (?, ?, ?)
               ON CONFLICT (scope) DO UPDATE SET media_type = excluded.media_type, bytes = excluded.bytes""",
            (f"{year}/{day}", media, blob),
        )
        db.commit()
    finally:
        db.close()
    print(f"Stored the {year} day {day} picture.")


if __name__ == "__main__":
    main()
