"""Package extension code, formal results and the byte-verified frozen inputs needed by its R entry point."""
import argparse
import csv
import json
from pathlib import Path
from zipfile import ZipFile, ZIP_DEFLATED

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--out", type=Path, required=True)
parser.add_argument("--archive", type=Path, required=True)
parser.add_argument("--source-root", type=Path)
args = parser.parse_args()
root = Path(__file__).resolve().parents[1]
out = args.out.resolve()
source = args.source_root or Path(json.loads((out/"run_manifest.json").read_text())["source_root"])
prefix = Path("STAT5200_NNM_extension")
with (out/"input_hashes.csv").open() as fp:
    input_names = [r["path"] for r in csv.DictReader(fp)]
input_names += ["SHA256SUMS","provenance/reference_run_id.txt","SOURCE_LINKS.txt"]
args.archive.parent.mkdir(parents=True, exist_ok=True)
with ZipFile(args.archive,"w",compression=ZIP_DEFLATED,compresslevel=6) as z:
    for name in ("run_nnm_extensions.R","README.md"):
        z.write(root/name,(prefix/name).as_posix())
    for folder in ("R","src","config","templates","scripts","logs"):
        for p in sorted((root/folder).glob("*")):
            if p.is_file():
                z.write(p,(prefix/p.relative_to(root)).as_posix())
    for p in sorted(out.rglob("*")):
        if p.is_file():
            z.write(p,(prefix/"runs"/"prop99_final"/p.relative_to(out)).as_posix())
    for name in input_names:
        z.write(source/name,(prefix/"frozen_inputs"/name).as_posix())
with ZipFile(args.archive) as z:
    assert z.testzip() is None
print(f"{args.archive.resolve()} — {args.archive.stat().st_size:,} bytes")
