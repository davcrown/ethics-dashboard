"""Updates the dashboard's data from the RUPD daily crime log and keeps a permanent record of it.

Usage:
  python update_data.py                    scrape the live log
  python update_data.py --backfill         also recover older data from Internet Archive copies
  python update_data.py --deploy           also redeploy the dashboard to shinyapps.io afterwards
  python update_data.py --history 123456   show what is stored for a case, and how it changed

Needs Python 3.9+ and no extra packages.

Where things are kept:
  records/crimelog.sqlite   every charge ever seen, every change to it, and every scrape
  records/pages/            the live log page exactly as it looked at each scrape (gzipped HTML)
  records/update.log        what each run did
  data/                     crimelog_<semester>.csv, coverage_log.csv and wayback_snapshots.csv,
                            exported from the database for the dashboard to read

The log only shows about the last two months, so rows that have scrolled off it are kept, and
rows still on it are refreshed (e.g. a disposition changing from Open/Active to Closed).

Rows added or changed in the CSVs by hand are copied into the database at the start of the next run. Rows deleted from a CSV are NOT deleted from the database: they come
back on the next export, so that a damaged CSV can never destroy records.
"""
from __future__ import annotations

import argparse
import csv
import gzip
import hashlib
import io
import logging
import os
import re
import shutil
import sqlite3
import subprocess
import sys
import time
import urllib.request
from datetime import date, datetime, timedelta
from html.parser import HTMLParser
from pathlib import Path

URL = "https://rupdadmin.rice.edu/crimelog/unskinned/"
ARCHIVE = "https://web.archive.org"
APP_NAME = "ethicsdashboard"

# CSV column -> class of the table cell it comes from (Nature_Split is derived from Nature)
CELLS = {
    "Nature": "classification",
    "CaseNumber": "case_number",
    "Location": "location",
    "TimeReported": "datetime_reported",
    "TimeOccurredStart": "datetime_occurred_start",
    "TimeOccurredEnd": "datetime_occurred_end",
    "Disposition": "disposition",
    "Status": "status",
}
COLUMNS = [*CELLS, "Nature_Split"]
KEY = ("CaseNumber", "Nature_Split", "TimeReported")  # what makes a row unique
DETAILS = [c for c in COLUMNS if c not in KEY]  # what can change between scrapes

SCHEMA = """
CREATE TABLE IF NOT EXISTS charges (
  CaseNumber TEXT NOT NULL, Nature_Split TEXT NOT NULL, TimeReported TEXT NOT NULL,
  Nature TEXT, Location TEXT, TimeOccurredStart TEXT, TimeOccurredEnd TEXT,
  Disposition TEXT, Status TEXT,
  semester    TEXT NOT NULL,     -- 'fall2026': which CSV the row is exported to
  position    INTEGER NOT NULL,  -- row order within that CSV
  first_seen  TEXT NOT NULL,     -- date of the first copy of the log known to list it
  last_seen   TEXT NOT NULL,     -- date of the newest copy of the log known to list it
  delisted_on TEXT,              -- set when the log still shows the case but not this charge
  source      TEXT NOT NULL,     -- where the row first came from
  PRIMARY KEY (CaseNumber, Nature_Split, TimeReported)
);
CREATE TABLE IF NOT EXISTS changes (
  id INTEGER PRIMARY KEY,
  CaseNumber TEXT NOT NULL, Nature_Split TEXT NOT NULL, TimeReported TEXT NOT NULL,
  field TEXT NOT NULL, old_value TEXT, new_value TEXT,
  seen_on TEXT NOT NULL, source TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS changes_case ON changes (CaseNumber);
CREATE TABLE IF NOT EXISTS scrapes (
  source TEXT PRIMARY KEY, start_date TEXT NOT NULL, end_date TEXT NOT NULL,
  position INTEGER NOT NULL,     -- row order within coverage_log.csv
  scraped_at TEXT, cases INTEGER, new_charges INTEGER, changed_charges INTEGER,
  page_file TEXT, page_sha256 TEXT
);
-- Fingerprints of the last two exports of each CSV, used to tell outside edits from our own output
CREATE TABLE IF NOT EXISTS exports (file TEXT PRIMARY KEY, sha256 TEXT NOT NULL, previous_sha256 TEXT);
"""

log = logging.getLogger("update_data")


class UpdateError(Exception):
    """Something is wrong with a source; nothing from it was stored."""


# 1. READING THE LOG PAGE ------------------------------------------------------------------------

class LogPageParser(HTMLParser):
    """Collects each table row as {cell class: [lines of text]}; <br> separates lines."""

    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.rows, self.row, self.lines = [], None, None

    def handle_starttag(self, tag, attrs):
        if tag == "tr":
            self.row, self.lines = {}, None
            self.rows.append(self.row)
        elif tag == "td" and self.row is not None:
            self.lines = [""]
            for cls in (dict(attrs).get("class") or "").split():
                self.row.setdefault(cls, self.lines)
        elif tag == "br" and self.lines is not None:
            self.lines.append("")

    def handle_endtag(self, tag):
        if tag in ("td", "tr", "table"):
            self.lines = None

    def handle_data(self, data):
        if self.lines is not None:
            self.lines[-1] += data


def squish(text: str) -> str:
    return " ".join(text.split())


def parse_date(time_reported: str | None) -> date | None:
    try:
        return datetime.strptime((time_reported or "")[:10], "%m/%d/%Y").date()
    except ValueError:
        return None


def semester_of(d: date) -> str:
    return f"{'spring' if d.month <= 5 else 'summer' if d.month <= 7 else 'fall'}{d.year}"


def parse_log(html: str) -> list[dict]:
    """One dict per charge, in page order."""
    parser = LogPageParser()
    parser.feed(html)
    parser.close()
    cases = [row for row in parser.rows if "case_number" in row]
    if not cases:
        raise UpdateError("no cases found on the page (site down, or its layout changed?)")
    missing = [cls for cls in CELLS.values() if not any(cls in row for row in cases)]
    if missing:
        raise UpdateError(f"the page layout changed, columns not found: {', '.join(missing)}")

    charges, skipped = {}, []
    for row in cases:
        # Some archived copies double-escaped "&" as "&amp;amp;"
        cells = {col: [line for line in (squish(x.replace("&amp;", "&")) for x in row.get(cls, [])) if line]
                 for col, cls in CELLS.items()}
        record = {col: " ".join(lines) or None for col, lines in cells.items()}
        record["Location"] = cells["Location"][0] if cells["Location"] else None
        if not record["CaseNumber"] or parse_date(record["TimeReported"]) is None or not cells["Nature"]:
            skipped.append(f"{record['CaseNumber'] or 'no case number'} ({record['TimeReported'] or 'no date'})")
            continue
        for line in cells["Nature"]:  # one line per charge
            charge = re.sub(r"\s*\(Clery\)\s*$", "", line)
            if charge:
                new = {**record, "Nature_Split": charge}
                charges.setdefault(tuple(new[k] for k in KEY), new)
    if skipped:
        log.warning("Skipped %d unreadable case(s): %s", len(skipped), ", ".join(skipped))
    if not charges:
        raise UpdateError("cases were found on the page but none could be read")
    return list(charges.values())


def fetch(url: str, tries: int = 3) -> bytes:
    request = urllib.request.Request(url, headers={"User-Agent": "crimelog-updater/1.0"})
    for attempt in range(1, tries + 1):
        try:
            with urllib.request.urlopen(request, timeout=60) as response:
                return response.read()
        except OSError as e:  # includes HTTP errors, timeouts and no network
            if attempt == tries:
                raise UpdateError(f"could not download {url}: {e}") from e
            time.sleep(5 * attempt)


# 2. STORING RECORDS -----------------------------------------------------------------------------

class Store:
    """The SQLite database, plus the CSVs exported from it."""

    def __init__(self, folder: Path):
        self.data = folder / "data"
        self.data.mkdir(exist_ok=True)
        self.records = folder / "records"
        (self.records / "pages").mkdir(parents=True, exist_ok=True)
        self.db = sqlite3.connect(self.records / "crimelog.sqlite")
        self.db.row_factory = sqlite3.Row
        self.db.executescript(SCHEMA)

    # -- merging --

    def merge(self, rows: list[dict], source: str, as_of: date) -> tuple[int, int]:
        """Adds one copy of the log. Returns (new charges, changed charges)."""
        seen_on = as_of.isoformat()
        new = changed = 0
        by_semester: dict[str, list[dict]] = {}
        for row in rows:
            by_semester.setdefault(semester_of(parse_date(row["TimeReported"])), []).append(row)

        for semester, group in by_semester.items():
            newest_first, older = [], []
            for row in group:
                key = tuple(row[k] for k in KEY)
                stored = self._get(key)
                if stored is None:
                    self._insert(row, semester, first_seen=seen_on, last_seen=seen_on, source=source)
                    new += 1
                    newest_first.append(key)
                elif seen_on >= stored["last_seen"]:
                    changed += self._apply_changes(stored, row, seen_on, source)
                    self.db.execute("UPDATE charges SET last_seen = ?, delisted_on = NULL"
                                    " WHERE CaseNumber = ? AND Nature_Split = ? AND TimeReported = ?",
                                    (seen_on, *key))
                    newest_first.append(key)
                else:  # an old archived copy must not undo newer information
                    self.db.execute("UPDATE charges SET first_seen = min(first_seen, ?)"
                                    " WHERE CaseNumber = ? AND Nature_Split = ? AND TimeReported = ?",
                                    (seen_on, *key))
            self._reorder(semester, newest_first)

        self._flag_delisted(rows, seen_on)
        return new, changed

    def _get(self, key):
        return self.db.execute("SELECT * FROM charges WHERE CaseNumber = ? AND Nature_Split = ?"
                               " AND TimeReported = ?", key).fetchone()

    def _insert(self, row, semester, first_seen, last_seen, source, position=0):
        self.db.execute(
            f"INSERT INTO charges ({', '.join(COLUMNS)}, semester, position, first_seen, last_seen, source)"
            f" VALUES ({', '.join('?' * (len(COLUMNS) + 5))})",
            (*(row[c] for c in COLUMNS), semester, position, first_seen, last_seen, source))

    def _apply_changes(self, stored, row, seen_on, source) -> bool:
        key = tuple(row[k] for k in KEY)
        different = [c for c in DETAILS if stored[c] != row[c]]
        for col in different:
            self.db.execute("INSERT INTO changes (CaseNumber, Nature_Split, TimeReported, field, old_value,"
                            " new_value, seen_on, source) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
                            (*key, col, stored[col], row[col], seen_on, source))
            self.db.execute(f"UPDATE charges SET {col} = ?"
                            " WHERE CaseNumber = ? AND Nature_Split = ? AND TimeReported = ?", (row[col], *key))
        return bool(different)

    def _reorder(self, semester: str, first: list[tuple]):
        """Newest report first; within a day, the latest scrape's rows first, in page order.
        The dashboard matches a case's charges to its dispositions by order, so the order matters."""
        existing = [tuple(r) for r in self.db.execute(
            f"SELECT {', '.join(KEY)} FROM charges WHERE semester = ? ORDER BY position, rowid", (semester,))]
        in_first = set(first)
        keys = first + [k for k in existing if k not in in_first]
        keys.sort(key=lambda k: parse_date(k[2]) or date.min, reverse=True)  # stable
        self.db.executemany("UPDATE charges SET position = ?"
                            " WHERE CaseNumber = ? AND Nature_Split = ? AND TimeReported = ?",
                            [(i, *k) for i, k in enumerate(keys)])

    def _flag_delisted(self, rows, seen_on):
        """Charges stored for a case the log still shows, but without that charge (RUPD usually
        reclassified it). They are kept and exported, since dropping them is a judgement call."""
        listed: dict[str, set] = {}
        for row in rows:
            listed.setdefault(row["CaseNumber"], set()).add(tuple(row[k] for k in KEY))
        for case, keys in listed.items():
            years = {parse_date(k[2]).year for k in keys}
            for stored in self.db.execute("SELECT * FROM charges WHERE CaseNumber = ? AND delisted_on IS NULL"
                                          " AND last_seen < ?", (case, seen_on)).fetchall():
                key = tuple(stored[k] for k in KEY)
                reported = parse_date(key[2])
                if key not in keys and reported and reported.year in years:
                    self.db.execute("UPDATE charges SET delisted_on = ? WHERE CaseNumber = ?"
                                    " AND Nature_Split = ? AND TimeReported = ?", (seen_on, *key))
                    log.warning("Case %s no longer lists '%s' (reported %s); kept, but check whether it was"
                                " reclassified", *key)

    def add_coverage(self, source: str, start: date, end: date, **details):
        position = self.db.execute("SELECT coalesce(max(position), -1) + 1 FROM scrapes").fetchone()[0]
        values = {"source": source, "start_date": start.isoformat(), "end_date": end.isoformat(),
                  "position": position, **details}
        self.db.execute(f"INSERT OR REPLACE INTO scrapes ({', '.join(values)})"
                        f" VALUES ({', '.join('?' * len(values))})", tuple(values.values()))

    def coverage(self) -> list[sqlite3.Row]:
        return self.db.execute("SELECT * FROM scrapes ORDER BY start_date, position").fetchall()

    def save_page(self, name: str, content: bytes) -> str:
        path = self.records / "pages" / f"{name}.html.gz"
        replace_file(path, gzip.compress(content, mtime=0))
        return path.relative_to(self.records).as_posix()

    # -- CSVs --

    def import_csvs(self):
        """Copies in anything that changed in the CSVs since this script last wrote them: everything
        on the first run, later only edits made by hand."""
        today = date.today().isoformat()

        content = self._outside_edit("coverage_log.csv")
        if content is not None:
            have = {r["source"]: (r["start_date"], r["end_date"]) for r in self.coverage()}
            for r in read_csv(content, ["Source", "Start", "End"], "coverage_log.csv"):
                if have.get(r["Source"]) != (r["Start"], r["End"]):
                    self.add_coverage(r["Source"], date.fromisoformat(r["Start"]), date.fromisoformat(r["End"]))
        ranges = [(r["start_date"], r["end_date"]) for r in self.coverage()]

        for path in sorted(self.data.glob("crimelog_*.csv")):
            content = self._outside_edit(path.name)
            if content is None:
                continue
            semester, source = path.stem[len("crimelog_"):], f"csv:{path.name}"
            added = changed = 0
            order = []
            for row in read_csv(content, COLUMNS, path.name):
                if not all(row[k] for k in KEY):
                    raise UpdateError(f"{path.name} has a row without {' / '.join(KEY)}: {row}")
                key = tuple(row[k] for k in KEY)
                stored = self._get(key)
                if stored is None:
                    # Best guess at when the log listed it: the scrapes whose range includes its date
                    reported = parse_date(row["TimeReported"])
                    day = reported.isoformat() if reported else today
                    ends = [end for start, end in ranges if start <= day <= end] or [day]
                    self._insert(row, semester, min(ends), max(ends), source)
                    added += 1
                    order.append(key)
                else:
                    changed += self._apply_changes(stored, row, today, source)
                    if stored["semester"] == semester:
                        order.append(key)
            self._reorder(semester, list(dict.fromkeys(order)))
            if added or changed:
                log.info("%s: %d charges imported, %d edited", path.name, added, changed)

    def _outside_edit(self, name: str) -> bytes | None:
        path = self.data / name
        if not path.exists():
            return None
        content = path.read_bytes()
        ours = self.db.execute("SELECT sha256, previous_sha256 FROM exports WHERE file = ?", (name,)).fetchone()
        # Matching the previous export means the last run stopped before replacing the file
        return None if ours and sha256(content) in tuple(ours) else content

    def export_csvs(self) -> list[str]:
        """Saves the database, then rewrites the CSVs that differ from it. Returns their names."""
        files = {}
        for (semester,) in self.db.execute("SELECT DISTINCT semester FROM charges").fetchall():
            files[f"crimelog_{semester}.csv"] = to_csv(COLUMNS, self.db.execute(
                f"SELECT {', '.join(COLUMNS)} FROM charges WHERE semester = ? ORDER BY position", (semester,)))
        coverage = self.coverage()
        files["coverage_log.csv"] = to_csv(
            ["Source", "Start", "End"], [(r["source"], r["start_date"], r["end_date"]) for r in coverage])
        snapshots = sorted((r["source"].split(":", 1)[1], r["start_date"], r["end_date"])
                           for r in coverage if r["source"].startswith("wayback:"))
        files["wayback_snapshots.csv"] = to_csv(
            ["Snapshot", "SavedOn", "CoversFrom", "CoversTo", "ArchiveURL"],
            [(ts, snapshot_date(ts).isoformat(), start, end, f"{ARCHIVE}/web/{ts}/{URL}")
             for ts, start, end in snapshots])

        for name, content in files.items():
            self.db.execute(
                "INSERT INTO exports (file, sha256) VALUES (?, ?) ON CONFLICT (file) DO UPDATE SET"
                " previous_sha256 = sha256, sha256 = excluded.sha256 WHERE sha256 <> excluded.sha256",
                (name, sha256(content)))
        self.db.commit()

        written = []
        for name, content in files.items():
            path = self.data / name
            if not path.exists() or path.read_bytes() != content:
                replace_file(path, content)
                written.append(name)
        return written


def sha256(content: bytes) -> str:
    return hashlib.sha256(content).hexdigest()


def read_csv(content: bytes, columns: list[str], name: str) -> list[dict]:
    reader = csv.DictReader(io.StringIO(content.decode("utf-8-sig"), newline=""))
    missing = [c for c in columns if c not in (reader.fieldnames or [])]
    if missing:
        raise UpdateError(f"{name} is missing the column(s) {', '.join(missing)}")
    return [{c: row[c] or None for c in columns} for row in reader]


def to_csv(header, rows) -> bytes:
    out = io.StringIO(newline="")
    writer = csv.writer(out, lineterminator="\n")
    writer.writerow(header)
    writer.writerows(rows)
    return out.getvalue().encode("utf-8")


def replace_file(path: Path, content: bytes):
    """Replaces a file in one step, so the app never reads a half-written one."""
    temp = path.with_name(path.name + ".tmp")
    temp.write_bytes(content)
    for attempt in range(1, 6):
        try:
            os.replace(temp, path)
            return
        except PermissionError:  # OneDrive or Excel has it open
            if attempt == 5:
                temp.unlink()
                raise UpdateError(f"{path.name} is open in another program; close it and run again")
            time.sleep(attempt)


# 3. SOURCES -------------------------------------------------------------------------------------

def covered_from(rows: list[dict]) -> date:
    """The oldest report reachable from the newest without a gap of more than 30 days, so one
    stray old case doesn't make the copy look like it covers months."""
    dates = sorted({parse_date(r["TimeReported"]) for r in rows}, reverse=True)
    start = dates[0]
    for d in dates[1:]:
        if (start - d).days > 30:
            break
        start = d
    return start


def add_copy(store: Store, html: bytes, source: str, as_of: date, keep_page: str | None = None):
    rows = parse_log(html.decode("utf-8", errors="replace"))
    start = covered_from(rows)
    new, changed = store.merge(rows, source, as_of)
    cases = len({r["CaseNumber"] for r in rows})
    page = {"page_file": store.save_page(keep_page, html), "page_sha256": sha256(html)} if keep_page else {}
    store.add_coverage(source, start, as_of, scraped_at=datetime.now().isoformat(timespec="seconds"),
                       cases=cases, new_charges=new, changed_charges=changed, **page)
    log.info("%s: %d cases covering %s to %s; %d new charges, %d changed", source, cases, start, as_of, new, changed)
    return start


def scrape_live(store: Store):
    today = date.today()
    earlier = [r["end_date"] for r in store.coverage() if r["end_date"] < today.isoformat()]
    start = add_copy(store, fetch(URL), f"live:{today}", today, keep_page=f"live_{today}")
    if earlier and start > date.fromisoformat(max(earlier)) + timedelta(days=1):
        log.warning("Possible gap: nothing was collected between %s and %s. Run more often, or try --backfill.",
                    max(earlier), start)


def snapshot_date(timestamp: str) -> date:
    return datetime.strptime(timestamp[:8], "%Y%m%d").date()


def choose_snapshots(timestamps: list[str]) -> list[str]:
    """Each copy holds about 60 days, so take the latest one within 40 days of the previous pick:
    that leaves overlap without downloading every daily copy."""
    picks, last, remaining = [], None, sorted(timestamps)
    while remaining:
        in_range = [t for t in remaining if last and snapshot_date(t) <= last + timedelta(days=40)]
        picks.append(in_range[-1] if in_range else remaining[0])
        last = snapshot_date(picks[-1])
        remaining = [t for t in remaining if snapshot_date(t) > last]
    return picks


def backfill(store: Store):
    listing = fetch(f"{ARCHIVE}/cdx/search/cdx?url={URL}&fl=timestamp&filter=statuscode:200&collapse=timestamp:8")
    picks = choose_snapshots(re.findall(r"^\d{14}$", listing.decode(), flags=re.M))
    done = {r["source"] for r in store.coverage()}
    todo = [t for t in picks if f"wayback:{t}" not in done]
    log.info("Internet Archive: %d copies selected, %d not yet processed", len(picks), len(todo))
    for ts in todo:
        try:
            add_copy(store, fetch(f"{ARCHIVE}/web/{ts}id_/{URL}"), f"wayback:{ts}", snapshot_date(ts))
        except UpdateError as e:
            log.warning("wayback:%s skipped: %s", ts, e)
        time.sleep(2)  # be polite to the archive


# 4. DEPLOYING -----------------------------------------------------------------------------------

def find_rscript() -> str:
    found = shutil.which("Rscript")
    if found:
        return found
    installed = Path(os.environ.get("ProgramFiles", r"C:\Program Files")).glob("R/R-*/bin/Rscript.exe")
    versions = sorted(installed, key=lambda p: [int(n) for n in re.findall(r"\d+", p.parts[-3])])
    if not versions:
        raise UpdateError("Rscript was not found, so the dashboard was not deployed")
    return str(versions[-1])


def deploy(folder: Path):
    code = (f"rsconnect::deployApp(appName = '{APP_NAME}', launch.browser = FALSE, appFiles = c('app.R',"
            " list.files(c('R', 'data'), pattern = '[.](R|csv)$', full.names = TRUE)))")
    log.info("Deploying to shinyapps.io...")
    result = subprocess.run([find_rscript(), "-e", code], cwd=folder, stdin=subprocess.DEVNULL,
                            capture_output=True, text=True, encoding="utf-8", errors="replace",
                            # No console window when run by the task scheduler
                            creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0))
    if result.returncode != 0:
        raise UpdateError("deploying failed:\n" + (result.stdout + result.stderr).strip()[-2000:])
    log.info("Deployed")


# 5. COMMAND LINE --------------------------------------------------------------------------------

def show_history(store: Store, case: str) -> bool:
    rows = store.db.execute("SELECT * FROM charges WHERE CaseNumber = ? ORDER BY semester, position", (case,)).fetchall()
    for r in rows:
        print(f"{r['CaseNumber']}  {r['Nature_Split']}  -  {r['Location']}\n"
              f"  reported {r['TimeReported']}; on the log from {r['first_seen']} (or earlier) to {r['last_seen']}\n"
              f"  disposition: {r['Disposition']}")
        if r["delisted_on"]:
            print(f"  no longer listed under this case since {r['delisted_on']}")
        for c in store.db.execute("SELECT * FROM changes WHERE CaseNumber = ? AND Nature_Split = ? AND TimeReported = ?"
                                  " ORDER BY id", tuple(r[k] for k in KEY)):
            print(f"  {c['seen_on']}: {c['field']} changed from '{c['old_value']}' to '{c['new_value']}' ({c['source']})")
    if not rows:
        print(f"No records for case {case}")
    return bool(rows)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Update the dashboard's data from the RUPD crime log.")
    parser.add_argument("--backfill", action="store_true", help="also recover older data from the Internet Archive")
    parser.add_argument("--deploy", action="store_true", help="redeploy the dashboard to shinyapps.io afterwards")
    parser.add_argument("--history", metavar="CASE", help="show the stored record of a case, then exit")
    parser.add_argument("--folder", type=Path, default=Path(__file__).resolve().parent, help=argparse.SUPPRESS)
    args = parser.parse_args(argv)

    store = Store(args.folder)
    try:
        if args.history:
            return 0 if show_history(store, args.history) else 1

        handlers: list[logging.Handler] = [logging.FileHandler(store.records / "update.log", encoding="utf-8")]
        if sys.stderr is not None:  # there is no console when run by the task scheduler
            handlers.append(logging.StreamHandler())
        logging.basicConfig(level=logging.INFO, format="%(asctime)s %(levelname)s %(message)s",
                            datefmt="%Y-%m-%d %H:%M:%S", handlers=handlers, force=True)
        # Each step is saved only once it has fully succeeded
        store.import_csvs()
        store.export_csvs()
        if args.backfill:
            backfill(store)
        scrape_live(store)  # last, so its dispositions are the freshest
        written = store.export_csvs()
        log.info("Files updated: %s", ", ".join(written) or "none, already up to date")
        if args.deploy:
            deploy(args.folder)
        return 0
    except UpdateError as e:
        store.db.rollback()
        log.error("%s", e)
        return 1
    except Exception:
        store.db.rollback()
        log.exception("Update failed")
        return 1
    finally:
        store.db.close()


if __name__ == "__main__":
    sys.exit(main())
