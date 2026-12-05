#!/usr/bin/env python3
"""Tests for scripts/finance-import.py.

Run: cd ~/.emacs.d && python3 tests/finance-import-test.py -v

Each test builds a throwaway finance directory (tests/finance-fixtures/
finance.journal plus empty device journals) and imports the invented sample
CSVs in tests/finance-fixtures/ with the real rules files from
Brain/Trackers/finance/rules/ (FINANCE_RULES_DIR overrides).  The real
Brain journals are never read or written.
"""

import csv
import importlib.util
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
SCRIPT = HERE.parent / "scripts" / "finance-import.py"
FIXTURES = HERE / "finance-fixtures"
RULES = Path(os.environ.get("FINANCE_RULES_DIR",
                            Path.home() / "Stillness/Brain/Trackers/finance/rules"))
HLEDGER = shutil.which("hledger") or "/opt/homebrew/bin/hledger"

sys.dont_write_bytecode = True       # no scripts/__pycache__ in the config repo
spec = importlib.util.spec_from_file_location("finance_import", SCRIPT)
fi = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fi)

UUID_RE = re.compile(r"^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$")

CARD_HEADER = "Transaction Date,Post Date,Description,Category,Type,Amount,Memo\n"
CHECKING_HEADER = "Details,Posting Date,Description,Amount,Type,Balance,Check or Slip #\n"


def phone_entry(date, payee, amount, paid_from="liabilities:card:chase",
                account="expenses:groceries", entry_id="p1", kind="bill"):
    return (f"{date} {payee}  ; id:{entry_id}, source:phone, kind:{kind}\n"
            f"    {account}    ${amount}\n"
            f"    {paid_from}    $-{amount}\n\n")


def short(description):
    """A checking description without Chase's trailing "PPD ID: …" / "WEB ID: …"."""
    return re.sub(r" (PPD|WEB) ID: \d+$", "", description)


class ImportTest(unittest.TestCase):

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="finance-test-"))
        self.dir = self.tmp / "finance"
        self.dir.mkdir()
        shutil.copy(FIXTURES / "finance.journal", self.dir / "finance.journal")
        for d in ("mac", "air", "phone"):
            (self.dir / f"{d}.journal").write_text(f"; {d} journal (test)\n")
        (self.dir / "matched").mkdir()

    def tearDown(self):
        shutil.rmtree(self.tmp)

    # -- helpers

    def csv(self, name, text):
        p = self.tmp / name
        p.write_text(text)
        return p

    def run_import(self, *files, device="mac", dry_run=False, rules=RULES, ok=True):
        args = [sys.executable, str(SCRIPT), "--dir", str(self.dir), "--device", device,
                "--rules-dir", str(rules), "--hledger", HLEDGER]
        if dry_run:
            args.append("--dry-run")
        args += [str(f) for f in files]
        p = subprocess.run(args, capture_output=True, text=True)
        out = json.loads(p.stdout)
        if ok:
            self.assertEqual(p.returncode, 0, out)
            self.assertTrue(out["ok"])
        else:
            self.assertEqual(p.returncode, 1, out)
            self.assertIn("error", out)
        return out

    def entries(self):
        p = subprocess.run([HLEDGER, "-f", str(self.dir / "finance.journal"), "print", "-O", "json"],
                           capture_output=True, text=True, check=True)
        return json.loads(p.stdout)

    def imported(self):
        return [t for t in self.entries() if dict(t["ttags"]).get("source") == "import"]

    def posting(self, txn, account):
        for q in txn["tpostings"]:
            if q["paccount"] == account:
                return fi.amount_of(q["pamount"])
        return None

    def other_account(self, txn, bank_account):
        return [q["paccount"] for q in txn["tpostings"] if q["paccount"] != bank_account][0]

    def matched_rows(self, device="mac"):
        f = self.dir / "matched" / f"{device}.csv"
        if not f.exists():
            return []
        with open(f, newline="") as fh:
            return list(csv.DictReader(fh))

    def snapshot(self):
        return {p.relative_to(self.dir): p.read_bytes()
                for p in self.dir.rglob("*") if p.is_file()}

    def check(self):
        p = subprocess.run([HLEDGER, "-f", str(self.dir / "finance.journal"), "check", "accounts"],
                           capture_output=True, text=True)
        self.assertEqual(p.returncode, 0, p.stderr)

    # -- bank detection and sign conventions

    def test_detects_each_bank_by_header(self):
        self.assertEqual(fi.detect_bank(FIXTURES / "chase-card.csv"), "chase-card")
        self.assertEqual(fi.detect_bank(FIXTURES / "discover.csv"), "discover")
        self.assertEqual(fi.detect_bank(FIXTURES / "chase-checking.csv"), "chase-checking")

    def test_header_with_bom_and_spacing_is_detected(self):
        p = self.csv("bom.csv", "﻿Trans. Date, Post Date,Description,Amount,Category\n")
        self.assertEqual(fi.detect_bank(p), "discover")

    def test_chase_card_signs(self):
        self.run_import(FIXTURES / "chase-card.csv")
        by = {t["tdescription"]: t for t in self.imported()}
        # purchase: negative in the CSV, card owes more, expense positive
        self.assertEqual(self.posting(by["COSTCO WHSE #0123"], "liabilities:card:chase"), fi.Decimal("-118.67"))
        self.assertEqual(self.posting(by["COSTCO WHSE #0123"], "expenses:groceries"), fi.Decimal("118.67"))
        # return: positive in the CSV, card owes less
        self.assertEqual(self.posting(by["AMAZON MKTPL*AB12CD"], "liabilities:card:chase"), fi.Decimal("15.00"))
        # payment: positive, from checking
        self.assertEqual(self.posting(by["Payment Thank You-Mobile"], "liabilities:card:chase"), fi.Decimal("500.00"))
        self.assertEqual(self.posting(by["Payment Thank You-Mobile"], "assets:bank:chase-checking"), fi.Decimal("-500.00"))

    def test_discover_signs(self):
        self.run_import(FIXTURES / "discover.csv")
        by = {t["tdescription"]: t for t in self.imported()}
        # purchase: positive in the CSV, card owes more (negative)
        self.assertEqual(self.posting(by["PUBLIX SUPER MARKETS #1"], "liabilities:card:discover"), fi.Decimal("-54.20"))
        self.assertEqual(self.posting(by["PUBLIX SUPER MARKETS #1"], "expenses:groceries"), fi.Decimal("54.20"))
        # payment: negative in the CSV, card owes less
        self.assertEqual(self.posting(by["INTERNET PAYMENT - THANK YOU"], "liabilities:card:discover"), fi.Decimal("300.00"))

    def test_chase_checking_signs(self):
        self.run_import(FIXTURES / "chase-checking.csv")
        by = {short(t["tdescription"]): t for t in self.imported()}
        self.assertEqual(self.posting(by["HUNTSVILLE UTILITIES WEB PMT"], "assets:bank:chase-checking"), fi.Decimal("-96.40"))
        self.assertEqual(self.posting(by["UNIV OF ALABAMA PAYROLL"], "assets:bank:chase-checking"), fi.Decimal("2000.00"))
        self.assertEqual(self.posting(by["UNIV OF ALABAMA PAYROLL"], "income:salary"), fi.Decimal("-2000.00"))

    # -- categories

    def categories(self, fixture, bank_account):
        self.run_import(FIXTURES / fixture)
        return {t["tdescription"]: self.other_account(t, bank_account) for t in self.imported()}

    def test_chase_card_categories(self):
        got = self.categories("chase-card.csv", "liabilities:card:chase")
        self.assertEqual(got, {
            "COSTCO WHSE #0123": "expenses:groceries",        # keyword beats Chase's "Shopping"
            "SPOTIFY USA": "expenses:subscriptions:spotify",
            "SHELL OIL 57444": "expenses:transport",
            "OPENAI *CHATGPT SUBSCR": "expenses:subscriptions:chatgpt",
            "TARGET 00012345": "expenses:things-for-me",     # Chase "Shopping"
            "CHIPOTLE 1234": "expenses:eating-out",
            "AMAZON MKTPL*AB12CD": "expenses:things-for-me",
            "SOMETHING ODD,WITH/CHARS": "expenses:misc",      # no rule: default
            "Payment Thank You-Mobile": "assets:bank:chase-checking",
        })

    def test_discover_categories(self):
        got = self.categories("discover.csv", "liabilities:card:discover")
        self.assertEqual(got, {
            "PUBLIX SUPER MARKETS #1": "expenses:groceries",
            "GEICO AUTO": "expenses:car-insurance",
            "MINT MOBILE": "expenses:phone",
            "INTERNET PAYMENT - THANK YOU": "assets:bank:chase-checking",
            "CASHBACK BONUS REDEMPTION": "income:other",
            "PLANET FITNESS": "expenses:gym",
            "RANDOM SHOP": "expenses:things-for-me",
        })

    def test_chase_checking_categories(self):
        got = self.categories("chase-checking.csv", "assets:bank:chase-checking")
        got = {short(k): v for k, v in got.items()}
        self.assertEqual(got, {
            "CHASE CREDIT CRD AUTOPAY": "liabilities:card:chase",
            "DISCOVER E-PAYMENT 1234": "liabilities:card:discover",
            "UNIV OF ALABAMA PAYROLL": "income:salary",
            "Zelle payment to LANDLORD RENT NOV": "expenses:rent",
            "HUNTSVILLE UTILITIES WEB PMT": "expenses:electricity",
            "Zelle payment from KSHITIZ": "assets:splitwise",
            "ATM WITHDRAWAL 001234 11/08": "assets:cash",
            "REMOTE ONLINE DEPOSIT": "income:other",
        })

    def test_transfer_kinds(self):
        self.run_import(FIXTURES / "chase-checking.csv")
        kinds = {short(t["tdescription"]): dict(t["ttags"])["kind"] for t in self.imported()}
        self.assertEqual(kinds["CHASE CREDIT CRD AUTOPAY"], "transfer")
        self.assertEqual(kinds["DISCOVER E-PAYMENT 1234"], "transfer")
        self.assertEqual(kinds["ATM WITHDRAWAL 001234 11/08"], "transfer")
        self.assertEqual(kinds["HUNTSVILLE UTILITIES WEB PMT"], "import")
        self.assertEqual(kinds["UNIV OF ALABAMA PAYROLL"], "import")

    # -- entry format

    def test_entry_format_follows_contract(self):
        out = self.run_import(FIXTURES / "discover.csv")
        text = (self.dir / "mac.journal").read_text()
        self.assertTrue(text.startswith("; mac journal (test)\n\n"))
        first = text.split("\n\n")[1]
        lines = first.splitlines()
        m = re.match(r"^2026-11-03 PUBLIX SUPER MARKETS #1  ; id:(\S+), source:import, kind:import, "
                     r"bank:discover, bankref:([0-9a-f]{16})$", lines[0])
        self.assertTrue(m, lines[0])
        self.assertRegex(m.group(1), UUID_RE)
        self.assertRegex(lines[1], r"^    expenses:groceries +\$54\.20$")
        self.assertRegex(lines[2], r"^    liabilities:card:discover +\$-54\.20$")
        for t in self.imported():
            tags = dict(t["ttags"])
            self.assertRegex(tags["id"], UUID_RE)
            self.assertEqual(tags["source"], "import")
            self.assertEqual(tags["bank"], "discover")
        self.assertEqual(out["totals"]["added"], 7)
        self.assertEqual(len({dict(t["ttags"])["id"] for t in self.imported()}), 7)
        self.check()

    def test_unsafe_description_characters_are_cleaned(self):
        self.run_import(FIXTURES / "chase-card.csv")
        text = (self.dir / "mac.journal").read_text()
        self.assertIn("2026-11-01 SOMETHING ODD,WITH/CHARS  ; id:", text)

    def test_writes_only_this_devices_journal(self):
        before = self.snapshot()
        self.run_import(FIXTURES / "discover.csv", device="air")
        after = self.snapshot()
        changed = {k for k in after if before.get(k) != after[k]}
        self.assertEqual(changed, {Path("air.journal")})

    # -- matching

    def test_phone_bill_is_matched_not_added(self):
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-15", "Costco", "118.67", entry_id="bill-costco"))
        out = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual(out["totals"]["matched"], 1)
        self.assertEqual(out["totals"]["added"], 8)
        self.assertNotIn("COSTCO WHSE #0123", [t["tdescription"] for t in self.imported()])
        m = self.matched_rows()
        self.assertEqual(len(m), 1)
        self.assertEqual(m[0]["entry_id"], "bill-costco")
        self.assertEqual(m[0]["bank"], "chase-card")
        self.assertEqual(m[0]["date"], "2026-11-16")
        self.assertEqual(m[0]["amount"], "-118.67")
        self.assertEqual(list(m[0].keys()), fi.MATCHED_FIELDS)
        self.assertEqual(out["matched"][0]["entry_payee"], "Costco")
        self.check()

    def test_same_amount_matched_one_to_one_by_nearest_date(self):
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-10", "Shop A", "20.00", entry_id="A")
            + phone_entry("2026-11-13", "Shop B", "20.00", entry_id="B"))
        # Row on 11-12 is 2 days from A, 1 from B; row on 11-13 is 0 from B.
        # Nearest first: (13,B) then (12,A).  Going row by row would give
        # 12->B and 13->A instead.
        f = self.csv("card.csv", CARD_HEADER
                     + "11/13/2026,11/13/2026,SHOP B,Shopping,Sale,-20.00,\n"
                     + "11/12/2026,11/12/2026,SHOP A,Shopping,Sale,-20.00,\n")
        out = self.run_import(f)
        self.assertEqual(out["totals"]["matched"], 2)
        self.assertEqual(out["totals"]["added"], 0)
        pairs = {m["date"]: m["entry_id"] for m in self.matched_rows()}
        self.assertEqual(pairs, {"2026-11-12": "A", "2026-11-13": "B"})

    def test_two_rows_one_entry_matches_only_once(self):
        (self.dir / "phone.journal").write_text(phone_entry("2026-11-10", "Shop", "20.00", entry_id="A"))
        f = self.csv("card.csv", CARD_HEADER
                     + "11/11/2026,11/11/2026,SHOP,Shopping,Sale,-20.00,\n"
                     + "11/12/2026,11/12/2026,SHOP,Shopping,Sale,-20.00,\n")
        out = self.run_import(f)
        self.assertEqual(out["totals"]["matched"], 1)
        self.assertEqual(out["totals"]["added"], 1)
        self.assertEqual(self.matched_rows()[0]["date"], "2026-11-11")
        self.assertEqual(out["added"][0]["date"], "2026-11-12")

    def test_four_days_matches_five_days_is_added(self):
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-01", "Near", "7.00", entry_id="near")
            + phone_entry("2026-11-01", "Far", "8.00", entry_id="far"))
        f = self.csv("card.csv", CARD_HEADER
                     + "11/05/2026,11/05/2026,NEAR,Shopping,Sale,-7.00,\n"
                     + "11/06/2026,11/06/2026,FAR,Shopping,Sale,-8.00,\n")
        out = self.run_import(f)
        self.assertEqual([m["entry_id"] for m in out["matched"]], ["near"])
        self.assertEqual([a["payee"] for a in out["added"]], ["FAR"])

    def test_entry_before_row_within_window_matches(self):
        (self.dir / "phone.journal").write_text(phone_entry("2026-11-09", "Late post", "9.00", entry_id="x"))
        f = self.csv("card.csv", CARD_HEADER + "11/06/2026,11/09/2026,LATE,Shopping,Sale,-9.00,\n")
        out = self.run_import(f)
        self.assertEqual(out["totals"]["matched"], 1)

    def test_different_account_or_amount_does_not_match(self):
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-15", "On discover", "118.67", paid_from="liabilities:card:discover", entry_id="d")
            + phone_entry("2026-11-15", "Other amount", "118.68", entry_id="o"))
        out = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual(out["totals"]["matched"], 0)

    def test_entry_matched_by_other_device_is_not_matched_again(self):
        (self.dir / "phone.journal").write_text(phone_entry("2026-11-15", "Costco", "118.67", entry_id="bill"))
        (self.dir / "matched" / "air.csv").write_text(
            "bankref,bank,date,amount,entry_id,matched_at\n"
            "0123456789abcdef,chase-card,2026-11-16,-118.67,bill,2026-11-17T09:00:00-06:00\n")
        f = self.csv("card.csv", CARD_HEADER + "11/16/2026,11/17/2026,COSTCO AGAIN,Shopping,Sale,-118.67,\n")
        out = self.run_import(f)
        self.assertEqual(out["totals"]["matched"], 0)
        self.assertEqual(out["totals"]["added"], 1)

    def test_split_bill_matches_on_total_paid(self):
        (self.dir / "phone.journal").write_text(
            "2026-11-15 Costco  ; id:split, source:phone, kind:bill\n"
            "    ; note: eggs, on me\n"
            "    expenses:groceries                 $40.12\n"
            "    assets:splitwise                   $78.55\n"
            "    liabilities:card:chase           $-118.67\n")
        out = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual([m["entry_id"] for m in out["matched"]], ["split"])

    # -- transfers

    def test_card_payment_in_checking_then_card_is_one_transfer(self):
        out1 = self.run_import(FIXTURES / "chase-checking.csv")
        self.assertEqual(out1["totals"]["transfers"], 3)
        out2 = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual(out2["totals"]["matched"], 1)
        self.assertEqual(out2["totals"]["transfers"], 0)   # matched, not added again
        self.assertEqual(out2["matched"][0]["payee"], "Payment Thank You-Mobile")
        self.assertEqual(out2["matched"][0]["entry_kind"], "transfer")
        pays = [t for t in self.entries() if self.posting(t, "liabilities:card:chase") == fi.Decimal("500.00")]
        self.assertEqual(len(pays), 1)
        self.assertEqual(dict(pays[0]["ttags"])["bank"], "chase-checking")
        self.check()

    def test_card_payment_card_first_then_checking(self):
        self.run_import(FIXTURES / "chase-card.csv")
        out = self.run_import(FIXTURES / "chase-checking.csv")
        self.assertIn("CHASE CREDIT CRD AUTOPAY", out["matched"][0]["payee"])
        pays = [t for t in self.entries() if self.posting(t, "assets:bank:chase-checking") == fi.Decimal("-500.00")]
        self.assertEqual(len(pays), 1)

    def test_both_sides_in_one_run_and_discover(self):
        out = self.run_import(FIXTURES / "chase-checking.csv", FIXTURES / "chase-card.csv",
                              FIXTURES / "discover.csv")
        matched = {m["payee"] for m in out["matched"]}
        self.assertEqual(matched, {"Payment Thank You-Mobile", "INTERNET PAYMENT - THANK YOU"})
        transfers = [t for t in self.entries() if dict(t["ttags"]).get("kind") == "transfer"]
        self.assertEqual(len(transfers), 3)   # chase payment, discover payment, ATM
        self.assertEqual(out["totals"]["transfers"], 3)
        self.assertEqual(out["totals"]["matched"], 2)
        self.check()

    def test_transfer_matches_hand_entered_payment(self):
        (self.dir / "mac.journal").write_text(
            "2026-11-20 Pay Chase card  ; id:hand, source:mac, kind:manual\n"
            "    liabilities:card:chase          $500.00\n"
            "    assets:bank:chase-checking     $-500.00\n")
        self.run_import(FIXTURES / "chase-checking.csv")
        self.run_import(FIXTURES / "chase-card.csv")
        ids = sorted((m["bank"], m["entry_id"]) for m in self.matched_rows())
        self.assertEqual(ids, [("chase-card", "hand"), ("chase-checking", "hand")])

    # -- re-import and skipping

    def test_reimport_adds_nothing(self):
        self.run_import(FIXTURES / "chase-card.csv")
        before = self.snapshot()
        out = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual(out["totals"], {"rows": 9, "added": 0, "matched": 0, "skipped": 9, "transfers": 0})
        self.assertEqual(self.snapshot(), before)

    def test_reimport_after_match_adds_nothing(self):
        (self.dir / "phone.journal").write_text(phone_entry("2026-11-15", "Costco", "118.67", entry_id="bill"))
        self.run_import(FIXTURES / "chase-card.csv")
        out = self.run_import(FIXTURES / "chase-card.csv")
        self.assertEqual(out["totals"]["skipped"], 9)
        self.assertEqual(len(self.matched_rows()), 1)

    def test_same_file_twice_in_one_run(self):
        out = self.run_import(FIXTURES / "discover.csv", FIXTURES / "discover.csv")
        self.assertEqual(out["files"][0]["added"], 7)
        self.assertEqual(out["files"][1]["skipped"], 7)

    def test_row_matched_by_other_devices_file_is_skipped(self):
        rows = fi.convert_csv(HLEDGER, str(FIXTURES / "discover.csv"), "discover", RULES)
        gym = next(r for r in rows if r["description"] == "PLANET FITNESS")
        (self.dir / "matched" / "air.csv").write_text(
            "bankref,bank,date,amount,entry_id,matched_at\n"
            f"{gym['bankref']},discover,2026-11-14,-25.00,some-entry,2026-11-15T10:00:00-06:00\n")
        out = self.run_import(FIXTURES / "discover.csv")
        self.assertEqual(out["totals"]["skipped"], 1)
        self.assertEqual(out["skipped"][0]["payee"], "PLANET FITNESS")
        self.assertNotIn("PLANET FITNESS", [t["tdescription"] for t in self.imported()])

    def test_row_imported_by_other_device_is_skipped(self):
        self.run_import(FIXTURES / "discover.csv", device="air")
        out = self.run_import(FIXTURES / "discover.csv", device="mac")
        self.assertEqual(out["totals"]["skipped"], 7)
        self.assertEqual((self.dir / "mac.journal").read_text(), "; mac journal (test)\n")

    def test_identical_rows_in_one_file_are_both_kept(self):
        f = self.csv("card.csv", CARD_HEADER
                     + "11/11/2026,11/11/2026,VENDING,Shopping,Sale,-1.50,\n"
                     + "11/11/2026,11/11/2026,VENDING,Shopping,Sale,-1.50,\n")
        out = self.run_import(f)
        self.assertEqual(out["totals"]["added"], 2)
        self.assertEqual(len({a["bankref"] for a in out["added"]}), 2)
        self.assertEqual(self.run_import(f)["totals"]["skipped"], 2)

    def test_bankref_is_contract_hash(self):
        import hashlib
        want = hashlib.sha256(b"discover|2026-11-14|-25.00|PLANET FITNESS|0").hexdigest()[:16]
        self.assertEqual(fi.bankref("discover", "2026-11-14", fi.Decimal("-25.00"), "PLANET FITNESS", 0), want)

    # -- failures leave everything unchanged

    def test_malformed_csv_is_a_clear_error_and_nothing_written(self):
        before = self.snapshot()
        out = self.run_import(FIXTURES / "malformed-chase-card.csv", ok=False)
        self.assertIn("malformed-chase-card.csv", out["error"])
        self.assertIn("not-a-date", out["error"])
        self.assertEqual(self.snapshot(), before)

    def test_bad_file_among_good_ones_writes_nothing(self):
        before = self.snapshot()
        out = self.run_import(FIXTURES / "discover.csv", FIXTURES / "unknown-bank.csv", ok=False)
        self.assertIn("unknown CSV header", out["error"])
        self.assertEqual(self.snapshot(), before)

    def test_empty_and_missing_files(self):
        out = self.run_import(self.csv("empty.csv", ""), ok=False)
        self.assertIn("empty file", out["error"])
        out = self.run_import(self.tmp / "nope.csv", ok=False)
        self.assertIn("cannot read", out["error"])

    def test_failed_check_undoes_journal_and_matched(self):
        rules = self.tmp / "rules"
        shutil.copytree(RULES, rules)
        with open(rules / "discover.csv.rules", "a") as f:
            f.write("\nif %description RANDOM SHOP\n  account2 expenses:not-declared\n")
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-03", "Publix", "54.20", paid_from="liabilities:card:discover", entry_id="pub"))
        before = self.snapshot()
        out = self.run_import(FIXTURES / "discover.csv", rules=rules, ok=False)
        self.assertIn("check failed", out["error"])
        self.assertIn("expenses:not-declared", out["error"])
        self.assertEqual(self.snapshot(), before)
        self.assertFalse((self.dir / "matched" / "mac.csv").exists())

    def test_broken_ledger_is_refused_before_reading_csv(self):
        (self.dir / "phone.journal").write_text("2026-11-01 broken\n    expenses:misc  $1\n    assets:cash  $2\n")
        before = self.snapshot()
        out = self.run_import(FIXTURES / "discover.csv", ok=False)
        self.assertIn("ledger does not load", out["error"])
        self.assertEqual(self.snapshot(), before)

    def test_dry_run_writes_nothing(self):
        (self.dir / "phone.journal").write_text(phone_entry("2026-11-15", "Costco", "118.67", entry_id="bill"))
        before = self.snapshot()
        out = self.run_import(FIXTURES / "chase-card.csv", FIXTURES / "chase-checking.csv", dry_run=True)
        self.assertTrue(out["dry_run"])
        self.assertEqual(out["totals"]["matched"], 2)   # Costco bill, and the card payment to the new transfer
        self.assertEqual(self.snapshot(), before)

    def test_appended_matched_file_keeps_one_header(self):
        (self.dir / "phone.journal").write_text(
            phone_entry("2026-11-15", "Costco", "118.67", entry_id="bill")
            + phone_entry("2026-11-03", "Publix", "54.20", paid_from="liabilities:card:discover", entry_id="pub"))
        self.run_import(FIXTURES / "chase-card.csv")
        self.run_import(FIXTURES / "discover.csv")
        text = (self.dir / "matched" / "mac.csv").read_text()
        self.assertEqual(text.count("bankref,bank,date"), 1)
        self.assertEqual({m["entry_id"] for m in self.matched_rows()}, {"bill", "pub"})


class DeviceTest(unittest.TestCase):

    def test_unknown_host_without_device_is_an_error(self):
        orig = fi.socket.gethostname
        try:
            fi.socket.gethostname = lambda: "someone-elses-laptop"
            with self.assertRaises(fi.ImportError_):
                fi.device_from_host()
            fi.socket.gethostname = lambda: "essc-rimal26-m.local"
            self.assertEqual(fi.device_from_host(), "mac")
            fi.socket.gethostname = lambda: "still_ness-air"
            self.assertEqual(fi.device_from_host(), "air")
        finally:
            fi.socket.gethostname = orig

    def test_phone_is_not_a_device_choice(self):
        p = subprocess.run([sys.executable, str(SCRIPT), "--dir", "/nonexistent", "--device", "phone", "x.csv"],
                           capture_output=True, text=True)
        self.assertEqual(p.returncode, 2)


if __name__ == "__main__":
    unittest.main()
