"""Recompute reported quantities from cell-level files with the Python standard library."""
import argparse
import csv
import hashlib
import json
import math
import re
import statistics
from collections import defaultdict
from pathlib import Path


def read(path):
    with path.open(encoding="utf-8", newline="") as store:
        return list(csv.DictReader(store))


def group(rows, keys):
    output = defaultdict(list)
    for row in rows:
        output[tuple(row[k] for k in keys)].append(row)
    return output


def same(a, b, tol=1e-8):
    return math.isclose(float(a), float(b), abs_tol=tol, rel_tol=tol)


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest() if hasattr(hashlib,"file_digest") else hashlib.sha256(stream.read()).hexdigest()


def verify(folder, source):
    manifest = json.loads((folder / "run_manifest.json").read_text())
    cfg = manifest["config"]
    record = {"run_id": manifest["run_id"], "checks": {}}
    checks = record["checks"]

    def require(key, conditions):
        ok = all(conditions)
        checks[key] = "pass" if ok else "fail"
        if not ok:
            raise ValueError(key)

    def table(name):
        rows = read(folder / (name + ".csv"))
        if rows and "run_id" in rows[0]:
            assert all(row["run_id"] == manifest["run_id"] for row in rows), name
        return rows

    hashes = read(folder / "input_hashes.csv")
    require("frozen input bytes", (sha(source / x["path"]) == x["sha256"] == x["frozen_sha256"] for x in hashes))
    states = [r["state"] for r in table("state_id_mapping")]
    registry = {x["case_id"]: x for x in table("case_registry")}
    require("47 case checkpoints", [len(registry) == 47, all(r["status"] == "success" and
            (folder / r["checkpoint"]).exists() for r in table("case_status"))])
    masks = group(table("fold_masks"), ["case_id", "fold"])
    for (case_id, fold), rows in masks.items():
        r = registry[case_id]
        by_role = group(rows, ["role"])
        train = set(map(int, by_role[("target_train",)][0]["years"].split("|")))
        test = set(map(int, by_role[("target_holdout",)][0]["years"].split("|")))
        outer_train = set(map(int, r["train_years"].split("|")))
        outer_test = set(map(int, r["test_years"].split("|")))
        assert train.isdisjoint(test) and train <= outer_train
        assert test == outer_test if fold == "outer" else test <= outer_train
        aux = by_role[("auxiliary_train",)]
        if r["task"] == "treated":
            assert len(train) == (8 if fold == "outer" else 6)
            assert sum(int(x["n"]) for x in aux) == 1197
            assert all(x["source"] == "Y0_pool" and
                       (x["state"] != "California" or max(map(int, x["years"].split("|"))) < 1989) for x in aux)
        else:
            assert min(test) > max(train)
            assert set(x["state"] for x in aux) == set(r["aux_states"].split("|"))
            assert r["target"] not in r["aux_states"].split("|")
            if r["task"] == "donor_validation":
                assert "California" not in r["aux_states"].split("|")
            assert all(list(map(int, x["years"].split("|"))) == list(range(int(r["first"]), max(test)+1)) for x in aux)
    require("outer and inner masks", [len(masks) == 47 * 3, len(states) == 39])

    grd = table("cv_grid")
    cell = group(table("cv_cell_predictions"), ["case_id", "fold", "id"])
    for row in grd:
        c = cell[(row["case_id"], row["fold"], row["id"])]
        err = [(float(i["observed"]) - float(i["prediction"]))**2 for i in c]
        assert len(err) == int(row["n_planned"]) == int(row["n_scored"])
        assert same(sum(err), row["sse"])
        assert sorted(int(i["year"]) for i in c) == list(map(int, row["validation_years"].split("|")))
    require("candidate-by-fold raw SSE", [len(grd) == 47 * 2 * 100])
    pools = group(grd, ["case_id", "id"])
    choices = table("selected_configurations")
    for row in choices:
        allowed, case_id = row["method"], row["case_id"]
        candidates = []
        for (case, candidate), folds in pools.items():
            if case != case_id:
                continue
            f = folds[0]
            if allowed == "Size_TL" and f["branch"] != "SAMPLE_SIZE":
                continue
            if allowed == "Target_NNM" and f["branch"] != "NO_TRANSFER":
                continue
            n = sum(int(z["n_planned"]) for z in folds)
            mse = sum(float(z["sse"]) for z in folds) / n
            eta = sum(float(z["eta"])*int(z["n_planned"]) for z in folds)/n
            rm = float(f["r2"]) if f["r2"] != "NA" else 0
            candidates.append((mse, eta, -float(f["r1"]), -rm, f["branch"], candidate))
        low = min(x[0] for x in candidates)
        tied = [x for x in candidates if x[0] <= low + cfg["tie_relative_mse"] * max(1, low)]
        selected = min(tied, key=lambda x: x[1:])
        assert selected[-1] == row["id"] and same(selected[0], row["mse"])
    require("independently reselected whole configurations", [len(choices) == 47*3])

    diagnostic = table("fit_diagnostics")
    attempts = group(diagnostic, ["case_id","fold","precision","id","stage"])
    retries = 0
    for rows in attempts.values():
        last = max(rows, key=lambda x: int(x["attempt"]))
        assert last["status"] in {"success", "disabled"}
        if last["stage"] == "2":
            assert int(last["n_aux_used"]) == 0 and float(last["stage_eta"]) == 0
        if last["status"] == "success":
            assert last["converged"] == "TRUE" and last["finite"] == "TRUE"
            assert math.isfinite(float(last["objective"]))
            if last["mode"] == "admm":
                assert float(last["primal"]) <= float(last["eps_primal"]) + 1e-12
                assert float(last["dual"]) <= float(last["eps_dual"]) + 1e-12
        retries += sum(x["status"] == "retry" for x in rows)
    record["solver_retries_recovered"] = retries
    require("optimizer statuses and residual thresholds", [len(attempts) > 0])

    ann = group(table("policy_annual_estimates"), ["method"])
    for row in table("policy_effect_summary"):
        x = ann[(row["method"],)]
        post = [v for v in x if int(v["year"]) >= 1989]
        assert len(post) == 12 and len(x) == 31
        assert all(same(float(i["observed"]) - float(i["counterfactual"]), i["gap"]) for i in x)
        assert same(statistics.mean(float(i["gap"]) for i in post), row["mean_gap"])
        assert same(next(i["gap"] for i in post if i["year"] == "2000"), row["gap_2000"])
    require("policy gaps, original scales and baseline identities", [len(ann)==6,
            all(x["status"] == "matched" for x in table("baseline_match_audit")),
            len(table("baseline_match_audit")) == 83])

    pred = table("policy_validation_predictions")
    for row in table("policy_validation_metrics"):
        v = [x for x in pred if x["task"] == row["task"] and x["method"] == row["method"] and x["common"] == "TRUE"]
        errors = [float(x["observed"]) - float(x["prediction"]) for x in v]
        by_case = group(v, ["case_id"])
        rmse_cases = [math.sqrt(statistics.mean(float(z["error"])**2 for z in xx)) for xx in by_case.values()]
        n = len(errors)
        assert n == int(row["planned_cells"]) == int(row["n"])
        assert same(math.sqrt(sum(e*e for e in errors)/n), row["pooled_rmse"])
        assert same(statistics.mean(map(abs, errors)), row["mae"]) and same(sum(errors)/n, row["mean_error"])
        assert same(statistics.mean(rmse_cases), row["mean_case_rmse"]) and same(statistics.median(rmse_cases), row["median_case_rmse"])
    keys = group(pred, ["case_id", "target", "year"])
    require("untreated holdouts and all method intersections", [len(keys)==464, all(len(v)==len({x["method"] for x in v})==5 for v in keys.values())])
    tr = table("treated_observed_holdout_predictions")
    for r in table("treated_observed_holdout_metrics"):
        v = [x for x in tr if x["method"]==r["method"] and (r["scope"]=="pooled" or r["case_id"] == x["case_id"])]
        errors = [float(x["observed"])-float(x["prediction"]) for x in v]
        assert same(math.sqrt(statistics.mean(e*e for e in errors)),r["rmse"]) and same(statistics.mean(map(abs,errors)),r["mae"])
    require("separate treated-cell reconstruction and zero support", [len(tr)==36, all(x["target"]=="California" and
            1989<=int(x["year"])<=2000 and same(x["stage1"],x["prediction"]) for x in tr),
            all(float(x["prediction"])==0 for x in tr if x["method"]=="Target_NNM")])
    rel = folder / "report"
    tex = "\n".join(x.read_text() for x in rel.rglob("*.tex"))
    require("report references and table-number provenance", [not re.search(r"@@\w+@@",tex),
            set(re.findall(r"\\ref\{([^}]+)\}",tex)) <= set(re.findall(r"\\label\{([^}]+)\}",tex)),
            all((folder/x["source"]).is_file() for x in read(rel/"report_values.csv")),
            all((rel/"figures"/(name+ext)).stat().st_size>1000 for name in ("paths","gaps","paired") for ext in (".pdf",".png"))])
    record.update(planned_cases=47, matched_baseline_specs=83, cv_fold_candidates=len(grd),
                  untreated_validation_state_years=len(keys), treated_validation_cells=len(tr)//3)
    return record


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--source-root", type=Path)
    parser.add_argument("--seal", action="store_true", help="Write SHA-256 hashes of the completed run.")
    parser.add_argument("--check-bytes", action="store_true", help="Verify the existing run byte manifest.")
    args = parser.parse_args()
    out = args.out.resolve()
    m = json.loads((out/"run_manifest.json").read_text())
    source = args.source_root or Path(m["source_root"])
    if not source.is_dir() and args.source_root is None:
        source = Path(__file__).resolve().parents[1]/"frozen_inputs"
    result = verify(out,source)
    bytefile = out/"output_hashes.csv"
    if args.check_bytes:
        for row in read(bytefile):
            assert sha(out/row["path"])==row["sha256"],row["path"]
    if args.seal:
        (out/"delivery_verification.json").write_text(json.dumps(result,indent=2)+"\n")
        files = sorted(p for p in out.rglob("*") if p.is_file() and p != bytefile)
        with bytefile.open("w",newline="") as fp:
            w = csv.writer(fp);w.writerow(["path","sha256","bytes"])
            for path in files:
                w.writerow([path.relative_to(out).as_posix(),sha(path),path.stat().st_size])
    print(json.dumps(result,indent=2))
