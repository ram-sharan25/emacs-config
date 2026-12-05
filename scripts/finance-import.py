#!/usr/bin/env python3
"""Import bank CSVs into this device's hledger journal, matching what is already there.

Usage:
  finance-import.py --dir FINANCE_DIR [--device mac|air] [--dry-run] CSV [CSV ...]

FINANCE_DIR is Brain/Trackers/finance/.  Rules live in FINANCE_DIR/rules/
(--rules-dir to override).  The result is one JSON object on stdout: the
summary on success (exit 0), {"error": "..."} on failure (exit 1).  On failure
nothing is written.

The rules this follows are the contract's "Import and matching" section
(~/Stillness/Agent_Stuffs/Plans/hledger-finance/artifacts/contract.org):

- The bank is detected from the CSV header; rows are converted with
  hledger -f csv:FILE --rules-file rules/<bank>.csv.rules print -O json.
- Each row has one posting to the bank's account A with amount x.  It matches
  an entry in any journal with a posting to A of the same amount, dated within
  4 days and not already matched on A; nearest date wins, one-to-one.
- A matched row goes to matched/<device>.csv; nothing is written to a journal.
- An unmatched row is appended to <device>.journal (source:import,
  kind:import or kind:transfer, bank:, bankref:).
- bankref = first 16 hex of SHA-256 of bank|date|amount|description|occurrence,
  where occurrence counts earlier rows in the same file with the same date,
  amount and description.  A row whose bankref is already in a journal or a
  matched/ file is skipped.

Summary counts per file: rows, added, matched, skipped, and transfers (the
entries added as kind:transfer; a row matched to an existing transfer is
counted as matched, with entry_kind "transfer").

"Already matched on A" means: the entry's id is in a matched/ file for a bank
whose account is A, or the entry is itself an import from that bank, or it was
matched earlier in this run.  So a transfer added from the checking CSV can
still be matched once by the card CSV, which is how a card payment ends up
recorded once.
"""

import argparse
import csv
import datetime as dt
import hashlib
import json
import os
import socket
import subprocess
import sys
import uuid
from decimal import Decimal
from pathlib import Path

MATCH_DAYS = 4

BANK_ACCOUNTS = {
    "chase-card": "liabilities:card:chase",
    "discover": "liabilities:card:discover",
    "chase-checking": "assets:bank:chase-checking",
}

# The header each bank's CSV starts with (compared without spaces or case).
BANK_HEADERS = {
    "chase-card": "Transaction Date,Post Date,Description,Category,Type,Amount,Memo",
    "discover": "Trans. Date,Post Date,Description,Amount,Category",
    "chase-checking": "Details,Posting Date,Description,Amount,Type,Balance,Check or Slip #",
}

DEVICES = {"essc-rimal26-m": "mac", "still_ness-air": "air"}

MATCHED_FIELDS = ["bankref", "bank", "date", "amount", "entry_id", "matched_at"]


class ImportError_(Exception):
    """A failure to report to the user; nothing has been written."""


# ---------------------------------------------------------------- helpers

def norm_header(line):
    return "".join(line.split()).lower().rstrip(",")


def detect_bank(path):
    try:
        with open(path, encoding="utf-8-sig", newline="") as f:
            first = f.readline()
    except OSError as e:
        raise ImportError_(f"{path}: cannot read ({e.strerror})")
    except UnicodeDecodeError:
        raise ImportError_(f"{path}: not a text CSV file")
    if not first.strip():
        raise ImportError_(f"{path}: empty file")
    header = norm_header(first)
    for bank, expected in BANK_HEADERS.items():
        if header == norm_header(expected):
            return bank
    raise ImportError_(
        f"{os.path.basename(path)}: unknown CSV header {first.strip()!r}; "
        "expected a Chase card, Discover or Chase checking download")


def amount_of(pamount):
    """The dollar quantity of a posting amount list, as a Decimal."""
    total = Decimal(0)
    for a in pamount:
        if a.get("acommodity") != "$":
            raise ImportError_(f"non-dollar amount {a.get('acommodity')!r}")
        q = a["aquantity"]
        total += Decimal(q["decimalMantissa"]).scaleb(-q["decimalPlaces"])
    return total


def money(x):
    return f"${x.quantize(Decimal('0.01'))}"


def fmt_amount(x):
    return f"{x.quantize(Decimal('0.01'))}"


def parse_date(s):
    return dt.date.fromisoformat(s)


def tags_of(txn):
    return {k: v for k, v in txn.get("ttags", [])}


def clean_payee(desc):
    """A description safe for a journal header: ; starts a comment, | splits payee."""
    s = " ".join(desc.replace(";", ",").replace("|", "/").split())
    return s or "Unknown"


def bankref(bank, date, amount, description, occurrence):
    key = f"{bank}|{date}|{fmt_amount(amount)}|{description}|{occurrence}"
    return hashlib.sha256(key.encode("utf-8")).hexdigest()[:16]


def run_hledger(hledger, args):
    try:
        p = subprocess.run([hledger, *args], capture_output=True, text=True)
    except OSError as e:
        raise ImportError_(f"cannot run {hledger}: {e.strerror}")
    return p


# ---------------------------------------------------------------- reading

def convert_csv(hledger, path, bank, rules_dir):
    rules = Path(rules_dir) / f"{bank}.csv.rules"
    if not rules.is_file():
        raise ImportError_(f"rules file missing: {rules}")
    p = run_hledger(hledger, ["-f", f"csv:{path}", "--rules-file", str(rules),
                              "print", "-O", "json"])
    if p.returncode != 0:
        msg = p.stderr.strip() or p.stdout.strip()
        raise ImportError_(f"{os.path.basename(path)}: hledger could not read it:\n{msg}")
    txns = json.loads(p.stdout or "[]")
    account = BANK_ACCOUNTS[bank]
    rows = []
    seen = {}
    for t in txns:
        on_a = [q for q in t["tpostings"] if q["paccount"] == account]
        others = [q for q in t["tpostings"] if q["paccount"] != account]
        if len(on_a) != 1 or len(others) != 1:
            raise ImportError_(
                f"{os.path.basename(path)}: row {t['tdescription']!r} on {t['tdate']} "
                f"does not convert to one {account} posting and one other")
        x = amount_of(on_a[0]["pamount"])
        key = (t["tdate"], fmt_amount(x), t["tdescription"])
        occ = seen.get(key, 0)
        seen[key] = occ + 1
        rows.append({
            "bank": bank,
            "account": account,
            "date": t["tdate"],
            "amount": x,
            "description": t["tdescription"],
            "other": others[0]["paccount"],
            "kind": "transfer" if tags_of(t).get("kind") == "transfer" else "import",
            "bankref": bankref(bank, t["tdate"], x, t["tdescription"], occ),
        })
    return rows


def load_entries(hledger, journal):
    p = run_hledger(hledger, ["-f", str(journal), "print", "-O", "json"])
    if p.returncode != 0:
        raise ImportError_(f"the ledger does not load, fix it first:\n{p.stderr.strip()}")
    entries = []
    for i, t in enumerate(json.loads(p.stdout or "[]")):
        tags = tags_of(t)
        postings = {}
        for q in t["tpostings"]:
            postings[q["paccount"]] = postings.get(q["paccount"], Decimal(0)) + amount_of(q["pamount"])
        src = t.get("tsourcepos") or [{}]
        entries.append({
            "id": tags.get("id"),
            "kind": tags.get("kind"),
            "bank": tags.get("bank"),
            "bankref": tags.get("bankref"),
            "date": t["tdate"],
            "payee": t["tdescription"],
            "file": os.path.basename(src[0].get("sourceName", "")),
            "postings": postings,
            "order": i,
        })
    return entries


def load_matched(matched_dir):
    rows = []
    if matched_dir.is_dir():
        for f in sorted(matched_dir.glob("*.csv")):
            with open(f, encoding="utf-8", newline="") as fh:
                rows.extend(csv.DictReader(fh))
    return rows


# ---------------------------------------------------------------- matching

def entry_text(row, entry_id):
    payee = clean_payee(row["description"])
    head = (f"{row['date']} {payee}  ; id:{entry_id}, source:import, kind:{row['kind']}, "
            f"bank:{row['bank']}, bankref:{row['bankref']}")
    x = row["amount"]
    lines = [head, posting_line(row["other"], -x), posting_line(row["account"], x)]
    return "\n".join(lines) + "\n"


def posting_line(account, x):
    return "    " + account.ljust(max(36, len(account) + 2)) + money(x).rjust(12)


def match_rows(rows, entries, taken):
    """Pair ROWS with ENTRIES one-to-one, nearest date first.
    TAKEN is a set of (entry_id, account) already used; it is updated.
    Returns {row index: entry}."""
    pairs = []
    for ri, r in enumerate(rows):
        rd = parse_date(r["date"])
        for e in entries:
            if not e["id"] or e["kind"] == "opening" or (e["id"], r["account"]) in taken:
                continue
            if e["postings"].get(r["account"]) != r["amount"]:
                continue
            gap = abs((parse_date(e["date"]) - rd).days)
            if gap <= MATCH_DAYS:
                pairs.append((gap, ri, e["date"], e["order"], e))
    pairs.sort(key=lambda p: p[:4])
    result = {}
    for gap, ri, _, _, e in pairs:
        if ri in result or (e["id"], rows[ri]["account"]) in taken:
            continue
        result[ri] = e
        taken.add((e["id"], rows[ri]["account"]))
    return result


def plan_import(files, finance_dir, rules_dir, device, hledger):
    journal = finance_dir / "finance.journal"
    entries = load_entries(hledger, journal)
    matched_rows = load_matched(finance_dir / "matched")

    known_refs = {m["bankref"] for m in matched_rows}
    known_refs |= {e["bankref"] for e in entries if e["bankref"]}
    taken = set()
    for m in matched_rows:
        if m.get("bank") in BANK_ACCOUNTS:
            taken.add((m["entry_id"], BANK_ACCOUNTS[m["bank"]]))
    for e in entries:
        if e["kind"] in ("import", "transfer") and e["bank"] in BANK_ACCOUNTS:
            taken.add((e["id"], BANK_ACCOUNTS[e["bank"]]))

    warnings = []
    no_id = [e for e in entries if not e["id"]]
    if no_id:
        warnings.append(f"{len(no_id)} entries have no id: tag and are never matched "
                        f"(first: {no_id[0]['date']} {no_id[0]['payee']} in {no_id[0]['file']})")

    # Convert every file before deciding anything, so a bad file fails the
    # whole import with nothing written.
    converted = []
    for path in files:
        bank = detect_bank(path)
        converted.append((path, bank, convert_csv(hledger, path, bank, rules_dir)))

    now = dt.datetime.now().astimezone().isoformat(timespec="seconds")
    summary = {"files": [], "added": [], "matched": [], "skipped": [], "warnings": warnings}
    texts, new_matched = [], []
    for path, bank, rows in converted:
        name = os.path.basename(path)
        stats = {"file": name, "path": str(path), "bank": bank, "rows": len(rows),
                 "added": 0, "matched": 0, "skipped": 0, "transfers": 0}
        fresh = []
        for r in rows:
            if r["bankref"] in known_refs:
                stats["skipped"] += 1
                summary["skipped"].append(row_info(name, r, reason="already imported or matched"))
            else:
                fresh.append(r)
        pairs = match_rows(fresh, entries, taken)
        for ri, r in enumerate(fresh):
            known_refs.add(r["bankref"])
            if ri in pairs:
                e = pairs[ri]
                stats["matched"] += 1
                new_matched.append({"bankref": r["bankref"], "bank": bank, "date": r["date"],
                                    "amount": fmt_amount(r["amount"]), "entry_id": e["id"],
                                    "matched_at": now})
                summary["matched"].append(row_info(
                    name, r, entry_id=e["id"], entry_date=e["date"],
                    entry_payee=e["payee"], entry_file=e["file"], entry_kind=e["kind"]))
            else:
                entry_id = str(uuid.uuid4())
                texts.append(entry_text(r, entry_id))
                stats["added"] += 1
                if r["kind"] == "transfer":
                    stats["transfers"] += 1
                summary["added"].append(row_info(name, r, id=entry_id, account=r["other"]))
                entries.append({"id": entry_id, "kind": r["kind"], "bank": bank,
                                "bankref": r["bankref"], "date": r["date"],
                                "payee": clean_payee(r["description"]),
                                "file": f"{device}.journal",
                                "postings": {r["account"]: r["amount"], r["other"]: -r["amount"]},
                                "order": len(entries)})
                taken.add((entry_id, r["account"]))
        summary["files"].append(stats)

    summary["totals"] = {k: sum(f[k] for f in summary["files"])
                         for k in ("rows", "added", "matched", "skipped", "transfers")}
    return summary, texts, new_matched


def row_info(name, r, **extra):
    info = {"file": name, "bank": r["bank"], "date": r["date"],
            "amount": fmt_amount(r["amount"]), "payee": clean_payee(r["description"]),
            "kind": r["kind"], "bankref": r["bankref"]}
    info.update(extra)
    return info


# ---------------------------------------------------------------- writing

def write_import(finance_dir, device, texts, new_matched, hledger):
    journal = finance_dir / f"{device}.journal"
    matched_file = finance_dir / "matched" / f"{device}.csv"
    old_journal = journal.read_bytes()
    old_matched = matched_file.read_bytes() if matched_file.exists() else None
    try:
        if texts:
            sep = b"" if old_journal.endswith(b"\n") or not old_journal else b"\n"
            with open(journal, "ab") as f:
                f.write(sep + "".join("\n" + t for t in texts).encode("utf-8"))
        if new_matched:
            matched_file.parent.mkdir(exist_ok=True)
            fresh = old_matched is None or not old_matched.strip()
            with open(matched_file, "w" if fresh else "a", encoding="utf-8", newline="") as f:
                if not fresh and not old_matched.endswith(b"\n"):
                    f.write("\n")
                w = csv.DictWriter(f, fieldnames=MATCHED_FIELDS, lineterminator="\n")
                if fresh:
                    w.writeheader()
                w.writerows(new_matched)
        p = run_hledger(hledger, ["-f", str(finance_dir / "finance.journal"), "check", "accounts"])
        if p.returncode != 0:
            raise ImportError_(f"hledger check failed, import undone:\n{p.stderr.strip()}")
    except BaseException:
        journal.write_bytes(old_journal)
        if old_matched is None:
            if matched_file.exists():
                matched_file.unlink()
        else:
            matched_file.write_bytes(old_matched)
        raise


def device_from_host():
    host = socket.gethostname().split(".")[0]
    if host not in DEVICES:
        raise ImportError_(f"unknown host {host!r}; pass --device mac or air")
    return DEVICES[host]


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--dir", required=True, help="Brain/Trackers/finance directory")
    ap.add_argument("--device", choices=["mac", "air"], help="this device (default: from hostname)")
    ap.add_argument("--rules-dir", help="rules directory (default: DIR/rules)")
    ap.add_argument("--hledger", default=os.environ.get("HLEDGER", "hledger"))
    ap.add_argument("--dry-run", action="store_true", help="report what would happen, write nothing")
    ap.add_argument("csv", nargs="+")
    args = ap.parse_args(argv)

    try:
        finance_dir = Path(args.dir).expanduser()
        device = args.device or device_from_host()
        if not (finance_dir / "finance.journal").is_file():
            raise ImportError_(f"no finance.journal in {finance_dir}")
        if not (finance_dir / f"{device}.journal").is_file():
            raise ImportError_(f"no {device}.journal in {finance_dir}")
        rules_dir = Path(args.rules_dir).expanduser() if args.rules_dir else finance_dir / "rules"
        files = [str(Path(f).expanduser()) for f in args.csv]
        summary, texts, new_matched = plan_import(files, finance_dir, rules_dir, device, args.hledger)
        if not args.dry_run:
            write_import(finance_dir, device, texts, new_matched, args.hledger)
        summary.update({"ok": True, "dry_run": args.dry_run, "device": device,
                        "journal": str(finance_dir / f"{device}.journal")})
        print(json.dumps(summary, indent=1))
        return 0
    except ImportError_ as e:
        print(json.dumps({"error": str(e)}))
        return 1


if __name__ == "__main__":
    sys.exit(main())
