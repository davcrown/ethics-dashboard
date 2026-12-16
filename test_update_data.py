"""Tests for update_data.py. They use made-up cases and no network:  python -m unittest"""
import csv
import logging
import tempfile
import unittest
from datetime import date
from pathlib import Path
from unittest import mock

import update_data as u


def page(*cases):
    """A log page. Each case is (number, charges separated by <br/>, date reported, disposition)."""
    return ("<table><tr><th class='case_number'>Case #</th></tr>" + "".join(
        f"""<tr class="even"><td class="classification">{charges}<br/></td><td class="case_number">{number}</td>
        <td class="location">Facilities &amp;amp; Engineering<br/></td><td class="datetime_reported">{day} 1:05 p.m.</td>
        <td class="datetime_occurred_start">{day} noon</td><td class="datetime_occurred_end"></td>
        <td class="disposition">{disposition}<br/></td><td class="status">Active</td></tr>"""
        for number, charges, day, disposition in cases) + "</table>").encode()


class UpdateTest(unittest.TestCase):
    def setUp(self):
        logging.disable(logging.CRITICAL)
        self.addCleanup(logging.disable, logging.NOTSET)
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.folder = Path(temp.name)
        # main() attaches a log file inside the temporary folder; release it before cleanup
        self.addCleanup(lambda: logging.basicConfig(handlers=[logging.NullHandler()], force=True))

    def run_update(self, html, today):
        fake_date = mock.Mock(wraps=date, today=lambda: today, min=date.min)
        with mock.patch.object(u, "fetch", return_value=html), mock.patch.object(u, "date", fake_date):
            return u.main(["--folder", str(self.folder)])

    def rows(self, semester="fall2026"):
        with open(self.folder / "data" / f"crimelog_{semester}.csv", encoding="utf-8", newline="") as f:
            return list(csv.DictReader(f))

    def query(self, sql):
        store = u.Store(self.folder)
        try:
            return [tuple(r) for r in store.db.execute(sql)]
        finally:
            store.db.close()

    def test_parses_charges_and_entities(self):
        rows = u.parse_log(page(("1", "Theft<br/>Burglary (Clery)", "10/01/2026", "Closed")).decode())
        self.assertEqual([r["Nature_Split"] for r in rows], ["Theft", "Burglary"])
        self.assertEqual(rows[0]["Nature"], "Theft Burglary (Clery)")
        self.assertEqual(rows[0]["Location"], "Facilities & Engineering")
        self.assertIsNone(rows[0]["TimeOccurredEnd"])

    def test_keeps_old_cases_and_records_changes(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Open/Active"), ("1", "Fire", "10/01/2026", "Closed")),
                        date(2026, 10, 5))
        self.run_update(page(("3", "Fraud", "10/09/2026", "Open/Active"), ("2", "Theft", "10/02/2026", "Closed")),
                        date(2026, 10, 12))
        self.assertEqual([(r["CaseNumber"], r["Disposition"]) for r in self.rows()],
                         [("3", "Open/Active"), ("2", "Closed"), ("1", "Closed")])
        self.assertEqual(self.query("SELECT CaseNumber, field, old_value, new_value, seen_on FROM changes"),
                         [("2", "Disposition", "Open/Active", "Closed", "2026-10-12")])

    def test_old_archive_copy_does_not_undo_newer_disposition(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 20))
        store = u.Store(self.folder)
        u.add_copy(store, page(("2", "Theft", "10/02/2026", "Open/Active")), "wayback:20261005000000", date(2026, 10, 5))
        store.export_csvs()
        store.db.close()
        self.assertEqual(self.rows()[0]["Disposition"], "Closed")
        self.assertEqual(self.query("SELECT first_seen, last_seen FROM charges"), [("2026-10-05", "2026-10-20")])

    def test_reclassified_charge_is_kept_and_flagged(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 5))
        self.run_update(page(("2", "Burglary", "10/02/2026", "Closed")), date(2026, 10, 12))
        self.assertEqual(len(self.rows()), 2)
        self.assertEqual(self.query("SELECT Nature_Split, delisted_on FROM charges ORDER BY 1"),
                         [("Burglary", None), ("Theft", "2026-10-12")])

    def test_bad_page_changes_nothing(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 5))
        before = {p.name: p.read_bytes() for p in (self.folder / "data").glob("*.csv")}
        for bad in (b"<html>Down for maintenance</html>", page(("3", "Theft", "10/06/2026", "x")).replace(b"location", b"place")):
            self.assertEqual(self.run_update(bad, date(2026, 10, 12)), 1)
        self.assertEqual({p.name: p.read_bytes() for p in (self.folder / "data").glob("*.csv")}, before)

    def test_hand_added_rows_are_kept(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 5))
        path = self.folder / "data" / "crimelog_fall2026.csv"
        path.write_bytes(path.read_bytes() + b"Fire,1,Keck Hall,10/01/2026 2 p.m.,,,Closed,Active,Fire\n")
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 12))
        self.assertEqual([r["CaseNumber"] for r in self.rows()], ["2", "1"])
        self.assertEqual(self.query("SELECT source FROM charges WHERE CaseNumber = '1'"), [("csv:crimelog_fall2026.csv",)])

    def test_lost_csv_is_restored(self):
        html = page(("2", "Theft", "10/02/2026", "Closed"), ("1", "Fire", "05/01/2026", "Closed"))
        self.run_update(html, date(2026, 10, 5))
        (self.folder / "data" / "crimelog_spring2026.csv").unlink()
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 12))
        self.assertEqual(len(self.rows("spring2026")), 1)

    def test_interrupted_export_is_not_mistaken_for_an_edit(self):
        self.run_update(page(("2", "Theft", "10/02/2026", "Open/Active")), date(2026, 10, 5))
        path = self.folder / "data" / "crimelog_fall2026.csv"
        stale = path.read_bytes()
        self.run_update(page(("2", "Theft", "10/02/2026", "Closed")), date(2026, 10, 12))
        path.write_bytes(stale)  # as if the run had stopped after saving the database
        self.run_update(page(("3", "Theft", "10/20/2026", "Closed")), date(2026, 10, 21))
        self.assertEqual(self.rows()[1]["Disposition"], "Closed")
        self.assertEqual(len(self.query("SELECT * FROM changes")), 1)

    def test_snapshot_choice(self):
        days = ["20260101", "20260130", "20260209", "20260301", "20260701"]
        picks = u.choose_snapshots([d + "000000" for d in days])
        self.assertEqual([p[:8] for p in picks], ["20260101", "20260209", "20260301", "20260701"])


if __name__ == "__main__":
    unittest.main()
