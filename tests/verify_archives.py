#!/usr/bin/env python3
"""Check the published SCM/DiD inputs and the unpacked NNM release using SHA-256."""

import hashlib
from pathlib import Path, PurePosixPath
from zipfile import ZipFile


ROOT = Path(__file__).resolve().parents[1]
ORIGINAL = ROOT / "research/original"
EXTENSION = ROOT / "research/nnm-extension"
ARCHIVE = ROOT / "archives/nnm-2026-12-10/STAT5200_NNM_extension.zip"


def checksum(stream):
    digest = hashlib.sha256()
    for chunk in iter(lambda: stream.read(1024 * 1024), b""):
        digest.update(chunk)
    return digest.hexdigest()


def check_file(path, expected):
    with path.open("rb") as stream:
        actual = checksum(stream)
    if actual != expected:
        raise ValueError(f"SHA-256 mismatch in {path.relative_to(ROOT)}")


def main():
    manifest = (ORIGINAL / "SHA256SUMS").read_text().splitlines()
    for line in manifest:
        sha, filename = line.split("  ", 1)
        check_file(ORIGINAL / filename, sha)
    print(f"Verified {len(manifest)} original SCM/DiD files against SHA256SUMS.")

    archive_sha, archive_name = ARCHIVE.with_suffix(".zip.sha256").read_text().strip().split("  ", 1)
    if archive_name != ARCHIVE.name:
        raise ValueError("The checksum names a different archive")
    check_file(ARCHIVE, archive_sha)
    seen = set()
    shared_inputs = 0
    with ZipFile(ARCHIVE) as bundle:
        for member in bundle.infolist():
            if member.is_dir():
                continue
            relative = PurePosixPath(member.filename).relative_to("STAT5200_NNM_extension")
            if relative in seen or ".." in relative.parts:
                raise ValueError(f"Invalid archive entry {member.filename}")
            seen.add(relative)
            with bundle.open(member) as stream:
                sha = checksum(stream)
            check_file(EXTENSION / relative, sha)
            if relative.parts[0] == "frozen_inputs":
                check_file(ORIGINAL / relative.relative_to("frozen_inputs"), sha)
                shared_inputs += 1
    print(f"Verified ZIP {archive_sha} and all {len(seen)} unpacked experiment files.")
    print(f"Verified that all {shared_inputs} frozen inputs match their SCM/DiD originals.")


if __name__ == "__main__":
    main()
