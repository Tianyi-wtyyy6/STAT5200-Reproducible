"""Compile the generated fragments in a disposable copy of the original STAT 5200 preamble."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--out", type=Path, required=True)
parser.add_argument("--original-report-root", type=Path, required=True)
parser.add_argument("--pdflatex", default="pdflatex")
args = parser.parse_args()
out, original = args.out.resolve(), args.original_report_root.resolve()
report = out/"report"
with tempfile.TemporaryDirectory(prefix="prop99_tex_inclusion_") as tmp:
    work = Path(tmp)
    (work/"generated").mkdir()
    shutil.copy2(original/"preamble.tex",work/"preamble.tex")
    shutil.copy2(original/"generated/macros.tex",work/"generated/macros.tex")
    shutil.copytree(report,work/"nnm")
    (work/"integration.tex").write_text(r"""\input{preamble.tex}
\newcommand{\NNMpath}{nnm}
\title{STAT 5200 matrix completion supplement}
\author{Tianyi Wang}
\date{}
\begin{document}
\maketitle
\input{nnm/extension.tex}
\end{document}
""")
    for _ in range(2):
        result = subprocess.run([args.pdflatex,"-interaction=nonstopmode","-halt-on-error","integration.tex"],
                                cwd=work,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True)
        (report/"inclusion_test.log").write_text(result.stdout)
        result.check_returncode()
    log = (work/"integration.log").read_text(errors="replace")
    assert not re.search(r"undefined references|Reference .* undefined|multiply defined|Overfull \\[hv]box",log)
    pages = int(re.search(r"Output written on integration.pdf \((\d+) pages?",log).group(1))
    info = dict(run_id=json.loads((out/"run_manifest.json").read_text())["run_id"],
                original_preamble_sha256=hashlib.sha256((original/"preamble.tex").read_bytes()).hexdigest(),
                original_preamble=str(original/"preamble.tex"), inclusion="nnm/extension.tex",
                compiled_pages=pages, compilation_passes=2, unresolved_references=0,overfull_boxes=0)
    (report/"inclusion_test.json").write_text(json.dumps(info,indent=2)+"\n")
    print(json.dumps(info,indent=2))
