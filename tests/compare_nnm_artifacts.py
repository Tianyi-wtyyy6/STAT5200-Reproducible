#!/usr/bin/env python3
"""Repeat the published NNM table, figure and report comparisons on a fresh run."""

import argparse
import csv
import filecmp
import sys
from pathlib import Path

import pymupdf
from PIL import Image


REFERENCE = Path(__file__).resolve().parents[1] / "research/nnm-extension/runs/prop99_final"


def case_records(path):
    timing = {"started_utc", "finished_utc", "elapsed_seconds"}
    with path.open(newline="") as handle:
        return [{key: value for key, value in row.items() if key not in timing}
                for row in csv.DictReader(handle)]


def pdf_matches(first, second):
    with pymupdf.open(first) as left, pymupdf.open(second) as right:
        if left.page_count != right.page_count:
            return False
        for a, b in zip(left, right):
            if a.rect != b.rect or a.get_text() != b.get_text():
                return False
            if a.get_pixmap().samples != b.get_pixmap().samples:
                return False
    return True


def matches(rule, first, second):
    if not second.is_file():
        return False
    if rule == "byte equality":
        return filecmp.cmp(first, second, shallow=False)
    if rule == "case records excluding execution times":
        return case_records(first) == case_records(second)
    if rule == "pixel equality":
        with Image.open(first) as a, Image.open(second) as b:
            return a.size == b.size and a.convert("RGBA").tobytes() == b.convert("RGBA").tobytes()
    if rule == "rendered pages and extracted text":
        return pdf_matches(first, second)
    raise ValueError(f"Unknown comparison in the reference inventory: {rule}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fresh_run", type=Path)
    fresh = parser.parse_args().fresh_run.resolve()
    if fresh == REFERENCE or not (fresh / "run_manifest.json").is_file():
        parser.error("supply a separately generated NNM run directory")
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["path", "comparison", "status"])
    all_passed = True
    with (REFERENCE / "fresh_artifact_comparison.csv").open(newline="") as handle:
        for row in csv.DictReader(handle):
            name, rule = row["path"], row["comparison"]
            passed = matches(rule, REFERENCE / name, fresh / name)
            writer.writerow([name, rule, "pass" if passed else "fail"])
            all_passed &= passed
    return 0 if all_passed else 1


if __name__ == "__main__":
    sys.exit(main())
