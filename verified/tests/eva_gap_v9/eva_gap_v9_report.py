"""Offline validation, composition & hygiene audit, replay, ptests comparison,
and report generator for dropin-integration/eva_gap_v9_patch/ (Layer v9b:
Stage 50 EvaGap_core -> 10 live defects #430--#439 + 24 Section 3B structural
glue upgrades layered read-only on top of the 11-layer 46-core stack ->
47-core Frama-C 35.0~~dev).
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

EVA_V9_SUBPATCHES = [
    "lib_reexport",
    "rational_numerors",
    "abstract_interp",
    "eva_domains_engine",
    "mthread_v9",
    "glue_builtins_part",
    "glue_traces_logic",
]

ALLOWED_PATH_PREFIXES = (
    "src/lib/arithmetic/",
    "src/kernel/services/abstract_interp/",
    "plugins/eva/share/eva/",
    "plugins/eva/src/",
)
ALLOWED_EXACT_PATHS = {"src/lib/dune"}

FORBIDDEN_PATH_PREFIXES = (
    "plugins/wp/",
    "plugins/region/",
    "src/lib/qed/",
)

EXTRACTED_CORE = ("EvaGap_core", "eva-gap-verified/rocq/extracted/eva_gap_core_rocq")

STAGE50_LIVE_SYMBOLS = [
    "api_base_alignof_abs",
    "api_final_empty_struct",
    "api_convert_abs_targets",
    "api_int_set_complement_under",
    "api_int_set_scale",
    "api_pthread_mutex_trylock",
    "api_pthread_join_ret",
    "api_recursion_check_spec",
    "api_inout_assign",
    "api_inout_overwrite",
    "api_sm_remove",
    "api_domain_mode_pretty",
    "api_rational_of_string",
    "api_numerors_rational_of_string_guard",
]

SECTION_3B_GLUE_SYMBOLS = [
    (49, ["api_glue_fix_49"]),
    (55, ["api_glue_fix_55"]),
    (68, ["api_glue_fix_68"]),
    (69, ["api_glue_fix_69"]),
    (70, ["api_glue_fix_70"]),
    (71, ["api_glue_fix_71"]),
    (72, ["api_glue_fix_72"]),
    (73, ["api_glue_fix_73"]),
    (74, ["api_glue_fix_74", "api_glue_fix_74_join"]),
    (75, ["api_glue_fix_75"]),
    (77, ["api_glue_fix_77"]),
    (78, ["api_glue_fix_78"]),
    (79, ["api_glue_fix_79"]),
    (83, ["api_glue_fix_83"]),
    (87, ["api_glue_fix_87", "api_glue_fix_87_norm_bool"]),
    (88, ["api_glue_fix_88"]),
    (90, ["api_glue_fix_90"]),
    (94, ["api_glue_fix_94"]),
    (95, ["api_glue_fix_95"]),
    (96, ["api_glue_fix_96"]),
    (100, ["api_glue_fix_100"]),
    (101, ["api_glue_fix_101"]),
    (103, ["api_glue_fix_103"]),
    (124, ["api_glue_fix_124"]),
]


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def patch_added_lines(patch_path: pathlib.Path) -> list[str]:
    added: list[str] = []
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            added.append(line[1:])
    return added


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    v9_dir = root / "dropin-integration" / "eva_gap_v9_patch"
    patches_dir = v9_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_v9: set[str] = set()
    all_added_lines: list[str] = []
    errors: list[str] = []

    for sub in EVA_V9_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        raw = p.read_bytes()
        if b"\r" in raw:
            errors.append(f"CRLF detected in {p}")
        fs = patch_touched_files(p)
        if not fs:
            errors.append(f"empty patch: {p}")
        overlap = all_v9 & fs
        if overlap:
            errors.append(f"overlap between eva_gap_v9 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if any(f.startswith(pref) for pref in FORBIDDEN_PATH_PREFIXES):
                errors.append(f"sub-patch {sub} touches forbidden WP/region/qed path: {f}")
            if f not in ALLOWED_EXACT_PATHS and not any(f.startswith(pref) for pref in ALLOWED_PATH_PREFIXES):
                errors.append(f"sub-patch {sub} touches path outside allowed EvaGap scope: {f}")
        all_v9 |= fs
        subpatch_files[sub] = sorted(fs)
        all_added_lines.extend(patch_added_lines(p))

    added_blob = "\n".join(all_added_lines)

    # Verify zero forbidden probe/ignore patterns in added patch lines
    ignore_rocq = [ln for ln in all_added_lines if "ignore" in ln and ("Eva_gap_core_rocq" in ln or "EG.api_" in ln)]
    if ignore_rocq:
        errors.append(f"forbidden ignore call on Rocq output: {ignore_rocq[:3]}")

    # Verify all 10 Stage 50 live API symbols are wired
    missing_stage50 = [sym for sym in STAGE50_LIVE_SYMBOLS if sym not in added_blob]
    if missing_stage50:
        errors.append(f"missing Stage 50 live Rocq symbols in patches: {missing_stage50}")

    # Verify all 24 Section 3B structural glue upgrade symbols are wired
    upgraded_issues: list[int] = []
    missing_glue: list[str] = []
    for issue_num, syms in SECTION_3B_GLUE_SYMBOLS:
        if all(sym in added_blob for sym in syms):
            upgraded_issues.append(issue_num)
        else:
            for sym in syms:
                if sym not in added_blob:
                    missing_glue.append(f"#{issue_num}:{sym}")
    if missing_glue:
        errors.append(f"missing Section 3B glue upgrade symbols in patches: {missing_glue}")

    # Verify extracted core hygiene (read-only from eva-gap-verified)
    cname, stem = EXTRACTED_CORE
    ml = root / f"{stem}.ml"
    mli = root / f"{stem}.mli"
    hygiene: dict[str, dict[str, int]] = {}
    if not ml.exists() or not mli.exists():
        errors.append(f"missing extracted core for {cname}: {stem}")
    else:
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

    # Verify zero vendored extracted files inside eva_gap_v9_patch
    vendored = list(v9_dir.rglob("*_core_rocq.ml*"))
    if vendored:
        errors.append(f"vendored extracted files forbidden in dropin-integration: {vendored}")

    report = {
        "passed": len(errors) == 0,
        "errors": errors,
        "subpatch_count": len(EVA_V9_SUBPATCHES),
        "total_touched_files": len(all_v9),
        "subpatch_files": subpatch_files,
        "stage50_symbols_verified": len(STAGE50_LIVE_SYMBOLS) - len(missing_stage50),
        "stage50_symbols_total": len(STAGE50_LIVE_SYMBOLS),
        "section_3b_upgraded_count": len(upgraded_issues),
        "section_3b_total": len(SECTION_3B_GLUE_SYMBOLS),
        "section_3b_remaining_structural_glue": len(SECTION_3B_GLUE_SYMBOLS) - len(upgraded_issues),
        "section_3b_upgraded_issues": upgraded_issues,
        "extracted_hygiene": hygiene,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    print(
        f"[composition] OK: {len(EVA_V9_SUBPATCHES)} sub-patches, "
        f"{len(all_v9)} files, {len(STAGE50_LIVE_SYMBOLS)}/{len(STAGE50_LIVE_SYMBOLS)} Stage 50 symbols, "
        f"{len(upgraded_issues)}/{len(SECTION_3B_GLUE_SYMBOLS)} Section 3B glue upgrades, "
        f"EvaGap_core hygiene-clean"
    )
    return 0


def _norm(text: str) -> str:
    return " ".join(text.split())


def check_output(rc: int, out: str, spec: dict[str, Any]) -> tuple[bool, list[str]]:
    reasons: list[str] = []
    if "rc" in spec and rc != spec["rc"]:
        reasons.append(f"expected rc={spec['rc']}, got rc={rc}")
    if "rc_not" in spec and rc == spec["rc_not"]:
        reasons.append(f"expected rc!={spec['rc_not']}, got rc={rc}")
    norm_out = _norm(out)
    for pat in spec.get("must_contain", []):
        if _norm(pat) not in norm_out:
            reasons.append(f"missing substring: {pat!r}")
    for pat in spec.get("must_not_contain", []):
        if _norm(pat) in norm_out:
            reasons.append(f"forbidden substring present: {pat!r}")
    return len(reasons) == 0, reasons


def run_framac_cli(
    src_file: pathlib.Path | None,
    args: list[str],
    timeout: int,
    cwd: pathlib.Path,
    extra_env: dict[str, str] | None = None,
) -> tuple[int, str]:
    cmd = ["frama-c", "-no-unicode", *args]
    if src_file is not None:
        cmd.append(str(src_file))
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


def compile_probe_cmxs(
    ml_file: pathlib.Path,
    work_dir: pathlib.Path,
    cache: dict[str, pathlib.Path],
) -> pathlib.Path:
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


def run_entry(
    entry: dict[str, Any],
    repro_root: pathlib.Path,
    work_dir: pathlib.Path,
    probe_cache: dict[str, pathlib.Path],
    timeout: int,
) -> tuple[int, str]:
    kind = entry.get("kind", "cli")
    target_file = repro_root / entry["file"]
    args = list(entry.get("args", []))
    env = entry.get("env")
    if kind == "ocaml_probe":
        cmxs = compile_probe_cmxs(target_file, work_dir, probe_cache)
        cmd = ["frama-c", "-no-unicode", *args, "-load-module", str(cmxs)]
        run_env = os.environ.copy()
        if env:
            run_env.update(env)
        try:
            proc = subprocess.run(
                cmd,
                cwd=work_dir,
                env=run_env,
                capture_output=True,
                text=True,
                timeout=timeout,
                check=False,
            )
            return proc.returncode, proc.stdout + proc.stderr
        except subprocess.TimeoutExpired:
            return 124, "[TIMEOUT]\n"
    return run_framac_cli(target_file, args, timeout, work_dir, env)


def cmd_replay(root: pathlib.Path, mode: str, out_path: pathlib.Path) -> int:
    repro_root = root / "dropin-integration" / "eva_gap_v9_patch" / "reproducers"
    manifest = json.loads((repro_root / "cases.json").read_text(encoding="utf-8"))
    cases = manifest["cases"]

    results = []
    defect_ok = 0
    control_ok = 0
    crashes = 0
    probe_cache: dict[str, pathlib.Path] = {}

    with tempfile.TemporaryDirectory(prefix=f"eva_gap_v9_replay_{mode}_") as td:
        work_dir = pathlib.Path(td)
        for case in cases:
            cid = case["id"]
            timeout = int(case.get("timeout", 60))

            d_runs = []
            d_all_pass = True
            for d_entry in case["defects"]:
                rc, out = run_entry(d_entry, repro_root, work_dir, probe_cache, timeout)
                expect = d_entry["native_check"] if mode == "native" else d_entry["patched_check"]
                ok, reasons = check_output(rc, out, expect)
                if not ok:
                    d_all_pass = False
                if mode == "patched" and rc != 0:
                    crashes += 1
                d_runs.append(
                    {
                        "file": d_entry["file"],
                        "rc": rc,
                        "pass": ok,
                        "reasons": reasons,
                        "tail": "\n".join(out.splitlines()[-12:]),
                    }
                )
            if d_all_pass:
                defect_ok += 1

            c_runs = []
            c_all_pass = True
            for c_entry in case["controls"]:
                rc, out = run_entry(c_entry, repro_root, work_dir, probe_cache, timeout)
                ok, reasons = check_output(rc, out, c_entry["check"])
                if not ok:
                    c_all_pass = False
                if rc != 0:
                    crashes += 1
                c_runs.append(
                    {
                        "file": c_entry["file"],
                        "rc": rc,
                        "pass": ok,
                        "reasons": reasons,
                        "tail": "\n".join(out.splitlines()[-10:]),
                    }
                )
            if c_all_pass:
                control_ok += 1

            status_tag = "OK" if (d_all_pass and c_all_pass) else "FAIL"
            print(
                f"[{mode}] {status_tag:4s} #{case['issue']:3d} ({case['defect_id']:5s}) {cid:42s} "
                f"defect={d_all_pass} ({len(d_runs)} runs) ctrl={c_all_pass} ({len(c_runs)} runs)"
            )
            if not d_all_pass:
                for r in d_runs:
                    if not r["pass"]:
                        print(f"       defect {r['file']} FAIL: {r['reasons']}")
                        print("       tail:", "\n       ".join(r["tail"].splitlines()[-8:]))
            if not c_all_pass:
                for r in c_runs:
                    if not r["pass"]:
                        print(f"       ctrl   {r['file']} FAIL: {r['reasons']}")
                        print("       tail:", "\n       ".join(r["tail"].splitlines()[-8:]))

            results.append(
                {
                    "id": cid,
                    "defect_id": case["defect_id"],
                    "issue": case["issue"],
                    "core": case["core"],
                    "rocq_symbols": case["rocq_symbols"],
                    "defect_pass": d_all_pass,
                    "control_pass": c_all_pass,
                    "defect_runs": d_runs,
                    "control_runs": c_runs,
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
        if segs[0] == "plugins" and len(segs) >= 4:
            suite = "/".join(segs[:4])
        elif len(segs) >= 2:
            suite = "/".join(segs[:2])
        else:
            suite = k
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
    nat_replay = json.loads((out_dir / "native/eva_gap_v9_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/eva_gap_v9_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/eva_gap_v9_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    glue_probe_log = out_dir / "patched/glue_upgrade_probe.log"
    glue_probe_ok = glue_probe_log.exists() and "GLUE_UPGRADE_24_OF_24=OK" in glue_probe_log.read_text(encoding="utf-8")

    eight_dom_path = out_dir / "patched/replay_unified.json"
    eight_dom = json.loads(eight_dom_path.read_text(encoding="utf-8")) if eight_dom_path.exists() else None

    eva_ext_path = out_dir / "patched/eva_ext_replay.json"
    eva_ext_data = json.loads(eva_ext_path.read_text(encoding="utf-8")) if eva_ext_path.exists() else None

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
        and glue_probe_ok
        and len(ptests["unexpected"]) == 0
        and eight_ok
        and eva_ext_ok
    )

    report = {
        "passed": overall_passed,
        "layer": "eva_gap_v9_patch",
        "stage": 50,
        "core": "EvaGap_core",
        "core_count": 47,
        "v9b_cores_added": 1,
        "build_seconds": build_seconds,
        "composition": comp,
        "section_3b_glue_upgrade": {
            "static_upgraded": comp["section_3b_upgraded_count"],
            "total": comp["section_3b_total"],
            "remaining_structural_glue": comp["section_3b_remaining_structural_glue"],
            "dynamic_probe_passed": glue_probe_ok,
        },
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
        "cases": pat_replay["cases"],
    }
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(
        f"[report] passed={overall_passed} "
        f"native_repro={nat_replay['defect_pass']}/{nat_replay['total_cases']} "
        f"patched_fixed={pat_replay['defect_pass']}/{pat_replay['total_cases']} "
        f"controls={pat_replay['control_pass']}/{pat_replay['total_cases']} "
        f"section_3b={comp['section_3b_upgraded_count']}/{comp['section_3b_total']} "
        f"dyn_probe={glue_probe_ok} "
        f"ptests={ptests['identical']}/{ptests['total']} identical "
        f"(soundness={len(ptests['soundness_fixes'])}, prec={len(ptests['precision_diffs'])}, "
        f"unexpected={len(ptests['unexpected'])}) "
        f"8dom={eight_summary} eva_ext={eva_ext_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: eva_gap_v9_report.py <check-composition|replay|report> ...", file=sys.stderr)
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
