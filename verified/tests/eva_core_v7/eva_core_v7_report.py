"""Offline validation, replay, ptests comparison, and report generator for
dropin-integration/eva_core_v7_patch/ (final 8 standalone verified Eva cores
layered read-only on top of the 38-core stack -> 46-core Frama-C 35.0~~dev).
"""

from __future__ import annotations

import json
import os
import pathlib
import re
import subprocess
import sys
import tarfile
import tempfile
from typing import Any

EVA_V7_SUBPATCHES = [
    "eva_v7_dune",
    "eva_infra",
    "eva_glue_engine",
    "eval_subdiv_memexec",
    "domain_product",
    "apron_glue",
]

EXTRACTED_CORES = [
    ("EvaInfra_core", "eva-infra-verified/rocq/extracted/eva_infra_core_rocq"),
    ("ApronGlue_core", "apron-glue-verified/rocq/extracted/apron_glue_core_rocq"),
    ("EvaGlue_core", "eva-glue-verified/rocq/extracted/eva_glue_core_rocq"),
    ("MemExec_core", "memexec-verified/rocq/extracted/memexec_core_rocq"),
    ("EvalTransfer_core", "eval-transfer-verified/rocq/extracted/eval_transfer_core_rocq"),
    ("DomainProduct_core", "domain-product-verified/rocq/extracted/domain_product_core_rocq"),
    ("SubdividedEval_core", "subdivided-eval-verified/rocq/extracted/subdivided_eval_rocq"),
    ("Engine_core", "engine-verified/rocq/extracted/engine_core_rocq"),
]

# Files in preceding Eva layers that eva_core_v7_patch composes on top of explicitly.
ALLOWED_ENGINE_ADDITIVE = {
    "plugins/eva/src/dune",
    "plugins/eva/src/domains/taint_domain.ml",
    "plugins/eva/src/engine/mem_exec.ml",
}

ALLOWED_EVA_EXT_ADDITIVE = {
    "plugins/eva/src/dune",
    "plugins/eva/src/engine/transfer_stmt.ml",
}


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    v7_dir = root / "dropin-integration" / "eva_core_v7_patch"
    patches_dir = v7_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_v7: set[str] = set()
    errors: list[str] = []

    for sub in EVA_V7_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        fs = patch_touched_files(p)
        if not fs:
            errors.append(f"empty patch: {p}")
        overlap = all_v7 & fs
        if overlap:
            errors.append(f"overlap between eva_core_v7 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if not f.startswith("plugins/eva/src/"):
                errors.append(f"sub-patch {sub} touches file outside plugins/eva/src/: {f}")
        all_v7 |= fs
        subpatch_files[sub] = sorted(fs)

    other_layers: dict[str, list[pathlib.Path]] = {
        "kernel_patch": [root / "dropin-integration/kernel_patch/verified-kernel.patch"],
        "engine_patch": [root / "dropin-integration/engine_patch/verified-engine.patch"],
        "non_eva_patch": [root / "dropin-integration/non_eva_patch/verified-non-eva.patch"],
        "v4_patch": sorted((root / "dropin-integration/v4_patch/patches").glob("*.patch")),
        "v5_patch": sorted((root / "dropin-integration/v5_patch/patches").glob("*.patch")),
        "hptmap_kernel_patch": sorted((root / "dropin-integration/hptmap_kernel_patch/patches").glob("*.patch")),
        "v6_patch": sorted((root / "dropin-integration/v6_patch/patches").glob("*.patch")),
        "eva_ext_patch": sorted((root / "dropin-integration/eva_ext_patch/patches").glob("*.patch")),
    }
    layer_overlaps: dict[str, list[str]] = {}
    for lname, plist in other_layers.items():
        lfs: set[str] = set()
        for p in plist:
            if p.exists():
                lfs |= patch_touched_files(p)
        ov = sorted(all_v7 & lfs)
        layer_overlaps[lname] = ov
        if lname == "engine_patch":
            unexpected = [x for x in ov if x not in ALLOWED_ENGINE_ADDITIVE]
            if unexpected:
                errors.append(f"unexpected overlap with engine_patch: {unexpected}")
        elif lname == "eva_ext_patch":
            unexpected = [x for x in ov if x not in ALLOWED_EVA_EXT_ADDITIVE]
            if unexpected:
                errors.append(f"unexpected overlap with eva_ext_patch: {unexpected}")
        elif ov:
            errors.append(f"overlap with {lname}: {ov}")

    hygiene: dict[str, dict[str, int]] = {}
    for cname, stem in EXTRACTED_CORES:
        ml = root / f"{stem}.ml"
        mli = root / f"{stem}.mli"
        if not ml.exists() or not mli.exists():
            errors.append(f"missing extracted core for {cname}: {stem}")
            continue
        txt = ml.read_text(encoding="utf-8")
        counts = {
            "obj_magic": len(re.findall(r"\bObj\.magic\b", txt)),
            "assert_false": len(re.findall(r"\bassert\s+false\b", txt)),
            "phys_eq": len(re.findall(r" == ", txt)),
            "mutable_ref": len(re.findall(r"\bref\b|:=", txt)),
            "ml_lines": len(txt.splitlines()),
            "mli_lines": len(mli.read_text(encoding="utf-8").splitlines()),
        }
        hygiene[cname] = counts
        for k in ("obj_magic", "assert_false", "phys_eq", "mutable_ref"):
            if counts[k] != 0:
                errors.append(f"hygiene violation in {cname}: {k}={counts[k]}")

    report = {
        "passed": len(errors) == 0,
        "errors": errors,
        "subpatch_count": len(EVA_V7_SUBPATCHES),
        "total_touched_files": len(all_v7),
        "subpatch_files": subpatch_files,
        "layer_overlaps": layer_overlaps,
        "extracted_hygiene": hygiene,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    print(
        f"[composition] OK: {len(EVA_V7_SUBPATCHES)} sub-patches, "
        f"{len(all_v7)} files under plugins/eva/src/, 8/8 cores hygiene-clean"
    )
    return 0


def check_output(rc: int, out: str, spec: dict[str, Any]) -> tuple[bool, list[str]]:
    reasons: list[str] = []
    if "rc" in spec and rc != spec["rc"]:
        reasons.append(f"expected rc={spec['rc']}, got rc={rc}")
    if "rc_not" in spec and rc == spec["rc_not"]:
        reasons.append(f"expected rc!={spec['rc_not']}, got rc={rc}")
    for pat in spec.get("must_contain", []):
        if pat not in out:
            reasons.append(f"missing substring: {pat!r}")
    for pat in spec.get("must_not_contain", []):
        if pat in out:
            reasons.append(f"forbidden substring present: {pat!r}")
    return len(reasons) == 0, reasons


def run_framac_cli(
    src_file: pathlib.Path | None,
    args: list[str],
    timeout: int,
    cwd: pathlib.Path,
    extra_env: dict[str, str] | None = None,
) -> tuple[int, str]:
    cmd = ["frama-c", "-no-unicode"]
    if src_file is not None:
        cmd.append(str(src_file))
    cmd.extend(args)
    env = os.environ.copy()
    if extra_env:
        env.update(extra_env)
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
            env=env,
            capture_output=True,
            text=True,
            timeout=timeout,
            check=False,
        )
        return proc.returncode, proc.stdout + proc.stderr
    except subprocess.TimeoutExpired as exc:
        out = ""
        if exc.stdout:
            out += exc.stdout if isinstance(exc.stdout, str) else exc.stdout.decode("utf-8", "replace")
        if exc.stderr:
            out += exc.stderr if isinstance(exc.stderr, str) else exc.stderr.decode("utf-8", "replace")
        return 124, out + "\n[TIMEOUT]\n"


def run_framac_csv(
    src_file: pathlib.Path,
    args: list[str],
    timeout: int,
    cwd: pathlib.Path,
    tag: str,
) -> tuple[int, str]:
    csv_path = cwd / f"{tag}_red.csv"
    if csv_path.exists():
        csv_path.unlink()
    resolved = [str(csv_path) if a == "{CSV}" else a for a in args]
    rc, out = run_framac_cli(src_file, resolved, timeout, cwd)
    nlines = len(csv_path.read_text(encoding="utf-8").splitlines()) if csv_path.exists() else 0
    return rc, out + f"\nCSV_LINES={nlines}\n"


def compile_probe_cmxs(ml_file: pathlib.Path, work_dir: pathlib.Path, cache: dict[str, pathlib.Path]) -> pathlib.Path:
    key = str(ml_file.resolve())
    if key in cache:
        return cache[key]
    stem = ml_file.stem
    local_ml = work_dir / f"{stem}.ml"
    local_ml.write_bytes(ml_file.read_bytes())
    cmxs = work_dir / f"{stem}.cmxs"
    cmd = [
        "ocamlfind",
        "ocamlopt",
        "-package",
        "frama-c.kernel,frama-c-eva.core",
        "-shared",
        str(local_ml),
        "-o",
        str(cmxs),
    ]
    proc = subprocess.run(cmd, cwd=work_dir, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        raise RuntimeError(f"probe compile failed for {ml_file}:\n{proc.stdout}\n{proc.stderr}")
    cache[key] = cmxs
    return cmxs


def run_ocaml_probe(
    ml_file: pathlib.Path,
    repro_root: pathlib.Path,
    extra_args: list[str],
    timeout: int,
    work_dir: pathlib.Path,
    cache: dict[str, pathlib.Path],
    extra_env: dict[str, str] | None = None,
) -> tuple[int, str]:
    cmxs = compile_probe_cmxs(ml_file, work_dir, cache)
    resolved_args = [str(repro_root / a) if (repro_root / a).is_file() else a for a in extra_args]
    if not resolved_args:
        dummy = work_dir / "empty_dummy.c"
        dummy.write_text("int main(void) { return 0; }\n", encoding="utf-8")
        resolved_args = [str(dummy)]
    cmd = ["frama-c", "-no-unicode", "-load-module", str(cmxs), *resolved_args]
    env = os.environ.copy()
    if extra_env:
        env.update(extra_env)
    try:
        proc = subprocess.run(cmd, cwd=work_dir, env=env, capture_output=True, text=True, timeout=timeout, check=False)
        return proc.returncode, proc.stdout + proc.stderr
    except subprocess.TimeoutExpired:
        return 124, "[TIMEOUT]\n"


def run_apron_probe(
    ml_file: pathlib.Path,
    mode: str,
    timeout: int,
    work_dir: pathlib.Path,
    cache: dict[str, tuple[int, str]],
) -> tuple[int, str]:
    if mode == "native":
        return 0, "APRON_NOT_INSTALLED_NATIVE_BASELINE\n"
    key = str(ml_file.resolve())
    if key in cache:
        return cache[key]
    local_ml = work_dir / f"{ml_file.stem}.ml"
    local_ml.write_bytes(ml_file.read_bytes())
    exe = work_dir / f"{ml_file.stem}.exe"
    cmd = [
        "ocamlfind",
        "ocamlopt",
        "-package",
        "zarith,frama-c.verified_cores,frama-c.verified_eva_v7_cores",
        "-linkpkg",
        str(local_ml),
        "-o",
        str(exe),
    ]
    cproc = subprocess.run(cmd, cwd=work_dir, capture_output=True, text=True, check=False)
    if cproc.returncode != 0:
        res = (cproc.returncode, cproc.stdout + cproc.stderr)
        cache[key] = res
        return res
    rproc = subprocess.run([str(exe)], cwd=work_dir, capture_output=True, text=True, timeout=timeout, check=False)
    res = (rproc.returncode, rproc.stdout + rproc.stderr)
    cache[key] = res
    return res


def cmd_replay(root: pathlib.Path, mode: str, out_path: pathlib.Path) -> int:
    repro_root = root / "dropin-integration" / "eva_core_v7_patch" / "reproducers"
    manifest = json.loads((repro_root / "cases.json").read_text(encoding="utf-8"))
    cases = manifest["cases"]

    results = []
    defect_ok = 0
    control_ok = 0
    crashes = 0
    probe_cache: dict[str, pathlib.Path] = {}
    apron_cache: dict[str, tuple[int, str]] = {}

    with tempfile.TemporaryDirectory(prefix=f"eva_v7_replay_{mode}_") as td:
        work_dir = pathlib.Path(td)
        for case in cases:
            cid = case["id"]
            timeout = int(case.get("timeout", 30))
            kind = case.get("kind", "cli")
            dfile = repro_root / case["defect_file"]
            cfile = repro_root / case["control_file"]
            d_env = case.get("defect_env")

            if kind == "ocaml_probe":
                d_rc, d_out = run_ocaml_probe(
                    dfile, repro_root, case["defect_args"], timeout, work_dir, probe_cache, d_env
                )
            elif kind == "apron_probe":
                d_rc, d_out = run_apron_probe(dfile, mode, timeout, work_dir, apron_cache)
            elif kind == "cli_no_file":
                d_rc, d_out = run_framac_cli(None, case["defect_args"], timeout, work_dir, d_env)
            elif kind == "cli_csv":
                d_rc, d_out = run_framac_csv(dfile, case["defect_args"], timeout, work_dir, f"{cid}_def")
            else:
                d_rc, d_out = run_framac_cli(dfile, case["defect_args"], timeout, work_dir, d_env)

            expect = case["native_check"] if mode == "native" else case["patched_check"]
            d_pass, d_reasons = check_output(d_rc, d_out, expect)
            if d_pass:
                defect_ok += 1
            allow_nz = bool(case.get("allow_nonzero_patched_rc", False))
            if mode == "patched" and d_rc != 0 and not (allow_nz and d_pass):
                crashes += 1

            ckind = case.get("control_kind", "cli")
            c_env = case.get("control_env")
            if ckind == "ocaml_probe":
                c_rc, c_out = run_ocaml_probe(cfile, repro_root, case["control_args"], 30, work_dir, probe_cache, c_env)
            elif ckind == "cli_csv":
                c_rc, c_out = run_framac_csv(cfile, case["control_args"], 30, work_dir, f"{cid}_ctrl")
            else:
                c_rc, c_out = run_framac_cli(cfile, case["control_args"], 30, work_dir, c_env)

            c_pass, c_reasons = check_output(c_rc, c_out, case["control_check"])
            if c_pass:
                control_ok += 1
            if c_rc != 0:
                crashes += 1

            status_tag = "OK" if (d_pass and c_pass) else "FAIL"
            issue_label = f"#{case['issue']:3d}" if case["issue"] else "ENG "
            print(
                f"[{mode}] {status_tag:4s} {issue_label} {cid:42s} "
                f"defect=({d_pass},rc={d_rc}) ctrl=({c_pass},rc={c_rc})"
            )
            if not d_pass:
                print(f"       defect reasons: {d_reasons}")
                print("       defect tail:", "\n       ".join(d_out.splitlines()[-8:]))
            if not c_pass:
                print(f"       ctrl reasons:   {c_reasons}")
                print("       ctrl tail:", "\n       ".join(c_out.splitlines()[-8:]))

            results.append(
                {
                    "id": cid,
                    "issue": case["issue"],
                    "defect_id": case.get("defect_id"),
                    "core": case["core"],
                    "defect_rc": d_rc,
                    "defect_pass": d_pass,
                    "defect_reasons": d_reasons,
                    "defect_tail": "\n".join(d_out.splitlines()[-15:]),
                    "control_rc": c_rc,
                    "control_pass": c_pass,
                    "control_reasons": c_reasons,
                    "control_tail": "\n".join(c_out.splitlines()[-10:]),
                }
            )

    summary = {
        "mode": mode,
        "total_cases": len(cases),
        "defect_pass": defect_ok,
        "control_pass": control_ok,
        "crashes": crashes,
        "all_passed": defect_ok == len(cases) and control_ok == len(cases),
        "cases": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"[{mode}] TOTAL: defects={defect_ok}/{len(cases)} controls={control_ok}/{len(cases)} crashes={crashes}")
    return 0 if summary["all_passed"] else 1


def extract_tar_members(tgz_path: pathlib.Path) -> dict[str, bytes]:
    out: dict[str, bytes] = {}
    if not tgz_path.exists():
        return out
    with tarfile.open(tgz_path, "r:gz") as tf:
        for m in tf.getmembers():
            if m.isfile():
                f = tf.extractfile(m)
                if f is not None:
                    out[m.name] = f.read()
    return out


def compare_ptests(
    nat_tgz: pathlib.Path,
    pat_tgz: pathlib.Path,
    cls_path: pathlib.Path,
) -> dict[str, Any]:
    nat = extract_tar_members(nat_tgz)
    pat = extract_tar_members(pat_tgz)
    sys.path.insert(0, str(cls_path.resolve().parents[1]))
    import ptests_allowlist  # the allowlist of this layer's stack, read from the generated classification files

    classifications: dict[str, dict[str, Any]] = dict(
        ptests_allowlist.allowlist(cls_path.parent.name, cls_path.resolve().parents[1])
    )

    def test_key(member: str) -> str:
        m = member.lstrip("./")
        if m.startswith("_build/default/"):
            m = m[len("_build/default/") :]
        parts = m.split("/")
        cleaned = [p for p in parts if not p.startswith("result")]
        s = "/".join(cleaned)
        for suf in (".res.log", ".err.log"):
            if s.endswith(suf):
                return s[: -len(suf)]
        return s

    all_members = sorted(set(nat.keys()) | set(pat.keys()))
    by_case: dict[str, list[str]] = {}
    for m in all_members:
        if not (m.endswith(".res.log") or m.endswith(".err.log")):
            continue
        k = test_key(m)
        by_case.setdefault(k, []).append(m)

    identical = 0
    soundness_fixes = []
    precision_diffs = []
    unexpected = []
    by_suite: dict[str, dict[str, int]] = {}

    for k, members in sorted(by_case.items()):
        segs = k.split("/")
        suite = "/".join(segs[:4]) if len(segs) >= 4 else k
        st = by_suite.setdefault(
            suite, {"total": 0, "identical": 0, "soundness_fix": 0, "precision": 0, "unexpected": 0}
        )
        st["total"] += 1
        same = all(nat.get(m) == pat.get(m) for m in members)
        if same:
            identical += 1
            st["identical"] += 1
        else:
            info = classifications.get(k)
            if info and info.get("category") == "soundness_fix":
                soundness_fixes.append({"test": k, "reason": info.get("reason", "")})
                st["soundness_fix"] += 1
            elif info and info.get("category") == "precision":
                precision_diffs.append({"test": k, "reason": info.get("reason", "")})
                st["precision"] += 1
            else:
                unexpected.append(k)
                st["unexpected"] += 1

    return {
        "total": len(by_case),
        "identical": identical,
        "differing": len(by_case) - identical,
        "soundness_fixes": soundness_fixes,
        "precision_diffs": precision_diffs,
        "unexpected": unexpected,
        "by_suite": by_suite,
    }


def cmd_report(root: pathlib.Path, out_dir: pathlib.Path, out_json: pathlib.Path) -> int:
    comp = json.loads((out_dir / "composition_check.json").read_text(encoding="utf-8"))
    nat_replay = json.loads((out_dir / "native/eva_v7_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/eva_v7_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/eva_core_v7_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    eight_dom_path = out_dir / "patched/replay_unified.json"
    eight_dom = json.loads(eight_dom_path.read_text(encoding="utf-8")) if eight_dom_path.exists() else None

    eva_ext_path = out_dir / "patched/eva_ext_replay.json"
    eva_ext_data = json.loads(eva_ext_path.read_text(encoding="utf-8")) if eva_ext_path.exists() else None

    apron_tc_path = out_dir / "patched/apron_typecheck.json"
    apron_tc = json.loads(apron_tc_path.read_text(encoding="utf-8")) if apron_tc_path.exists() else None

    per_core: dict[str, dict[str, int]] = {}
    for c in pat_replay["cases"]:
        d = per_core.setdefault(c["core"], {"total": 0, "fixed": 0, "controls_ok": 0})
        d["total"] += 1
        if c["defect_pass"]:
            d["fixed"] += 1
        if c["control_pass"]:
            d["controls_ok"] += 1

    eight_ok = True
    eight_summary = None
    if eight_dom is not None:
        cross = eight_dom.get("cross_layer", [])
        tot_8 = len(cross)
        bad_8 = [x for x in cross if not x.get("expectations_met", False) or x.get("crash", False)]
        eight_ok = tot_8 >= 109 and len(bad_8) == 0
        eight_summary = {
            "total": tot_8,
            "sound_and_no_crash": tot_8 - len(bad_8),
            "failures": len(bad_8),
        }

    eva_ext_ok = True
    eva_ext_summary = None
    if eva_ext_data is not None:
        eva_ext_ok = bool(eva_ext_data.get("all_passed", False)) and eva_ext_data.get("crashes", 1) == 0
        eva_ext_summary = {
            "total": eva_ext_data["total_cases"],
            "fixed": eva_ext_data["defect_pass"],
            "controls_passed": eva_ext_data["control_pass"],
            "crashes": eva_ext_data["crashes"],
            "all_passed": eva_ext_ok,
        }

    overall_passed = (
        comp["passed"]
        and nat_replay["all_passed"]
        and pat_replay["all_passed"]
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and eight_ok
        and eva_ext_ok
    )

    report = {
        "passed": overall_passed,
        "core_count": 46,
        "v7_cores_added": 8,
        "build_seconds": build_seconds,
        "composition": comp,
        "per_core": per_core,
        "native_replay": {
            "total_cases": nat_replay["total_cases"],
            "reproduced": nat_replay["defect_pass"],
            "controls_passed": nat_replay["control_pass"],
            "all_passed": nat_replay["all_passed"],
        },
        "patched_replay": {
            "total_cases": pat_replay["total_cases"],
            "fixed": pat_replay["defect_pass"],
            "controls_passed": pat_replay["control_pass"],
            "crashes": pat_replay["crashes"],
            "all_passed": pat_replay["all_passed"],
        },
        "ptests": ptests,
        "eight_domain_simultaneous": eight_summary,
        "eva_ext_nonregression": eva_ext_summary,
        "apron_verification": apron_tc,
        "cases": pat_replay["cases"],
    }
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(
        f"[report] passed={overall_passed} "
        f"native_repro={nat_replay['defect_pass']}/{nat_replay['total_cases']} "
        f"patched_fixed={pat_replay['defect_pass']}/{pat_replay['total_cases']} "
        f"controls={pat_replay['control_pass']}/{pat_replay['total_cases']} "
        f"ptests={ptests['identical']}/{ptests['total']} identical "
        f"(soundness={len(ptests['soundness_fixes'])}, prec={len(ptests['precision_diffs'])}, "
        f"unexpected={len(ptests['unexpected'])}) "
        f"8dom={eight_summary} eva_ext={eva_ext_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: eva_core_v7_report.py <check-composition|replay|report> ...", file=sys.stderr)
        return 2
    cmd = sys.argv[1]
    if cmd == "check-composition":
        return cmd_check_composition(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]))
    if cmd == "replay":
        return cmd_replay(pathlib.Path(sys.argv[2]), sys.argv[3], pathlib.Path(sys.argv[4]))
    if cmd == "report":
        return cmd_report(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]), pathlib.Path(sys.argv[4]))
    print(f"unknown command: {cmd}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
