"""Recount field completeness in the archived A4 CSV without contacting Goodreads."""
import csv
import sys
from pathlib import Path


def audit(path):
    with path.open(encoding="cp949", newline="") as src:
        reader = csv.DictReader(src)
        columns = [name for name in reader.fieldnames if name]
        if "Title" not in columns or "Summary" not in columns:
            raise ValueError("Expected the single-search file with Title and Summary.")
        rows = [tuple((row[c] or "").strip() for c in columns) for row in reader]

    total = len(rows)
    title = columns.index("Title")
    unique_titles = len({r[title] for r in rows})
    print(f"Rows: {total}, distinct titles: {unique_titles}, "
          f"duplicate rows: {total - len(set(rows))}", file=sys.stderr)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["column", "present", "missing", "total"])
    for name, values in zip(columns, zip(*rows)):
        present = sum(value not in {"", "NA"} for value in values)
        writer.writerow([name, present, total - present, total])


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("usage: python3 audit.py path/to/books.csv")
    audit(Path(sys.argv[1]))
