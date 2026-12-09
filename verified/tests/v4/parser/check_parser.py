#!/usr/bin/env python3
"""Offline verifier for Parser_core (#331-#341) drop-in v4 reproducers and controls.

Usage:
    python3 check_parser.py <repro_dir> <out.json>

Emits JSON {"cases": [...]} where each case has:
  id, subsystem ("parser"), issue (int), role ("defect"|"control"),
  exit, crash, timeout, observed, sound (bool).
"""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any


def _run(cmd: list[str], cwd: Path, timeout: int = 45) -> tuple[int, str, bool]:
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
            capture_output=True,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=timeout,
        )
        return proc.returncode, proc.stdout + proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        out_s = exc.stdout if isinstance(exc.stdout, str) else ""
        err_s = exc.stderr if isinstance(exc.stderr, str) else ""
        return 124, out_s + err_s, True


def _has_crash(code: int, out: str) -> bool:
    low = out.lower()
    return (
        code == 125
        or "unexpected error" in low
        or "unknown error (" in low
        or "assertion failed" in low
        or "invalid_argument" in low
        or "z.overflow" in low
    )


def _case(
    cid: str,
    issue: int,
    role: str,
    code: int,
    out: str,
    timeout: bool,
    observed: str,
    sound: bool,
) -> dict[str, Any]:
    return {
        "id": cid,
        "subsystem": "parser",
        "issue": issue,
        "role": role,
        "exit": code,
        "crash": _has_crash(code, out),
        "timeout": timeout,
        "observed": observed,
        "sound": bool(sound),
    }


def run_all(repro_dir: Path) -> list[dict[str, Any]]:
    cases: list[dict[str, Any]] = []

    with tempfile.TemporaryDirectory(prefix="parser_repro_") as tmp_s:
        work = Path(tmp_s) / "live"
        shutil.copytree(repro_dir, work)

        # ------------------------------------------------------------------
        # #331: clexer /*@*/ code deletion, #line backslash, ghostelse crash
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-eva", "bug_clexer_comment_eat.c", "-then", "-report"],
            work,
        )
        sound = (
            (not to)
            and (not _has_crash(code, out))
            and ("got status invalid" in out)
            and ("[  Alarm  ]" in out)
        )
        cases.append(
            _case(
                "parser-331-empty-annot-eat",
                331,
                "defect",
                code,
                out,
                to,
                "alarm_emitted" if sound else "code_and_assert_deleted",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "bug_clexer_comment_eat_linedir.i", "-then", "-report"],
            work,
        )
        sound = (
            (not to)
            and (not _has_crash(code, out))
            and ("[  Alarm  ] Assertion 'swallowed_x'" in out)
            and ("[  Valid  ] Assertion 'swallowed_x'" not in out)
        )
        cases.append(
            _case(
                "parser-331-linedir-backslash",
                331,
                "defect",
                code,
                out,
                to,
                "swallowed_x_invalid" if sound else "swallowed_x_proved_valid",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_clexer_comment_eat_ghostelse.c", "-print"],
            work,
        )
        crash = _has_crash(code, out)
        sound = (not to) and (not crash) and ("Invalid_argument" not in out)
        cases.append(
            _case(
                "parser-331-ghostelse-crash",
                331,
                "defect",
                code,
                out,
                to,
                "no_crash" if sound else "index_out_of_bounds_crash",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "ctl_clexer_comment_eat.c", "-then", "-report"],
            work,
        )
        sound = (not to) and (not _has_crash(code, out)) and ("got status invalid" in out) and ("[  Alarm  ]" in out)
        cases.append(
            _case(
                "parser-331-ctl-empty-annot",
                331,
                "control",
                code,
                out,
                to,
                "alarm_emitted" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "ctl_clexer_comment_eat_linedir.i", "-then", "-report"],
            work,
        )
        sound = (not to) and (not _has_crash(code, out)) and ("[  Alarm  ] Assertion 'swallowed_x'" in out)
        cases.append(
            _case(
                "parser-331-ctl-linedir",
                331,
                "control",
                code,
                out,
                to,
                "alarm_emitted" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_clexer_comment_eat_ghostelse.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("assert lbl: \\true;" in out)
        )
        cases.append(
            _case(
                "parser-331-ctl-ghostelse",
                331,
                "control",
                code,
                out,
                to,
                "lbl_parsed" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #332: clexer UTF-8 wide literals & \X / 64-bit hex wraparound
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-eva", "bug_clexer_wide_hex_escape_utf8.c", "-then", "-report"],
            work,
        )
        sound = (
            (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'wrong_len'" not in out)
            and ("[  Valid  ] Assertion 'wrong_c0'" not in out)
            and ("[  Valid  ] Assertion 'wrong_wc'" not in out)
            and ("[  Alarm  ] Assertion 'wrong_len'" in out)
        )
        cases.append(
            _case(
                "parser-332-utf8-wide",
                332,
                "defect",
                code,
                out,
                to,
                "utf8_codepoint_decoded" if sound else "utf8_split_into_bytes",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "bug_clexer_wide_hex_escape_hex.c", "-then", "-report"],
            work,
        )
        sound = (
            (code != 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'upper_x_is_A'" not in out)
            and ("[  Valid  ] Assertion 'wrap_str_is_A'" not in out)
            and ("[  Valid  ] Assertion 'wrap_chr_is_0'" not in out)
        )
        cases.append(
            _case(
                "parser-332-hex-upper-wrap",
                332,
                "defect",
                code,
                out,
                to,
                "invalid_hex_rejected" if sound else "upper_x_or_wrap_accepted",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "ctl_clexer_wide_hex_escape_utf8.c", "-then", "-report"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'ascii_len'" in out)
            and ("[  Valid  ] Assertion 'ascii_c0'" in out)
            and ("[  Valid  ] Assertion 'ascii_wc'" in out)
        )
        cases.append(
            _case(
                "parser-332-ctl-ascii-wide",
                332,
                "control",
                code,
                out,
                to,
                "ascii_wide_valid" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_clexer_wide_hex_escape_overflow.c", "-print"],
            work,
        )
        sound = (code != 0) and (not to) and (not _has_crash(code, out)) and ("too big" in out)
        cases.append(
            _case(
                "parser-332-ctl-hex-overflow",
                332,
                "control",
                code,
                out,
                to,
                "overflow_rejected" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #333: ISO C99 6.7.5.3p11 int (T) parameter typedef disambiguation
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_cparser_param_typedef.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'wrong_match'" not in out)
        )
        cases.append(
            _case(
                "parser-333-param-typedef-generic",
                333,
                "defect",
                code,
                out,
                to,
                "fnptr_branch_selected" if sound else "wrong_match_proved_valid",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_cparser_param_typedef_c99.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("does not match previous declaration" not in out)
        )
        cases.append(
            _case(
                "parser-333-param-typedef-c99",
                333,
                "defect",
                code,
                out,
                to,
                "proto_matched" if sound else "proto_mismatch_error",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_cparser_param_typedef.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'right_match'" in out)
        )
        cases.append(
            _case(
                "parser-333-ctl-param-typedef",
                333,
                "control",
                code,
                out,
                to,
                "right_match_valid" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #334: silent SPEC drop on typedef/ONLYTYPEDEF & ghost block split
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_cparser_spec_drop_misattach_typedef.c", "-print"],
            work,
        )
        sound = (
            (code != 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("annot-error" in out)
        )
        cases.append(
            _case(
                "parser-334-spec-typedef-drop",
                334,
                "defect",
                code,
                out,
                to,
                "dropped_spec_rejected" if sound else "spec_silently_dropped",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_cparser_spec_drop_misattach_ghost.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("/*@ ghost g = 2; */" not in out)
            and ("g = 1;" in out)
            and ("g = 2;" in out)
        )
        cases.append(
            _case(
                "parser-334-spec-ghost-block",
                334,
                "defect",
                code,
                out,
                to,
                "ghost_seq_inside_contract" if sound else "ghost_g2_outside_contract",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_cparser_spec_drop_misattach_var.c", "-print"],
            work,
        )
        sound = (
            (code != 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("is not a function" in out)
        )
        cases.append(
            _case(
                "parser-334-ctl-spec-var",
                334,
                "control",
                code,
                out,
                to,
                "var_spec_rejected" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_cparser_spec_drop_misattach_ghost.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("/*@ ghost g = 2; */" not in out)
            and ("      g = 1;\n      g = 2;\n    } */" in out)
        )
        cases.append(
            _case(
                "parser-334-ctl-spec-ghost",
                334,
                "control",
                code,
                out,
                to,
                "ghost_block_preserved" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #335: Lexerhack block/for scope desync & Parse_env #line scanner
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_lexerhack_context_desync_block.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("int y = T - x;" in out)
        )
        cases.append(
            _case(
                "parser-335-lexerhack-block",
                335,
                "defect",
                code,
                out,
                to,
                "outer_ident_restored" if sound else "typedef_leaked_out_of_block",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_lexerhack_context_desync_for.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("T x = 42;" in out)
        )
        cases.append(
            _case(
                "parser-335-lexerhack-for",
                335,
                "defect",
                code,
                out,
                to,
                "for_scope_restored" if sound else "for_init_leaked",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eager-load-sources", "bug_lexerhack_context_desync_parseenv.i", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("Cannot find referenced file missing_noflag.h" in out)
            and ("Cannot find referenced file missing_twoflags.h" in out)
        )
        cases.append(
            _case(
                "parser-335-parseenv-linedir",
                335,
                "defect",
                code,
                out,
                to,
                "both_linedirs_scanned" if sound else "linedirs_skipped",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_lexerhack_context_desync_block.c", "-print"],
            work,
        )
        sound = (code == 0) and (not to) and (not _has_crash(code, out)) and ("int y = T - x;" in out)
        cases.append(
            _case(
                "parser-335-ctl-block",
                335,
                "control",
                code,
                out,
                to,
                "block_ok" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_lexerhack_context_desync_for.c", "-print"],
            work,
        )
        sound = (code == 0) and (not to) and (not _has_crash(code, out)) and ("T x = 42;" in out)
        cases.append(
            _case(
                "parser-335-ctl-for",
                335,
                "control",
                code,
                out,
                to,
                "for_ok" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eager-load-sources", "ctl_lexerhack_context_desync_parseenv.i", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("Cannot find referenced file missing_oneflag.h" in out)
        )
        cases.append(
            _case(
                "parser-335-ctl-parseenv",
                335,
                "control",
                code,
                out,
                to,
                "oneflag_scanned" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #336: default -pp-annot //@ comment-to-code injection
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-eva", "bug_logic_preprocess_oneline_inject.c", "-then", "-report"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Alarm  ] Assertion 'injected'" in out)
            and ("[  Valid  ] Assertion 'injected'" not in out)
        )
        cases.append(
            _case(
                "parser-336-oneline-inject",
                336,
                "defect",
                code,
                out,
                to,
                "no_code_injection" if sound else "comment_injected_x_eq_1",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-eva", "ctl_logic_preprocess_oneline_inject.i", "-then", "-report"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Alarm  ] Assertion 'injected'" in out)
        )
        cases.append(
            _case(
                "parser-336-ctl-oneline",
                336,
                "control",
                code,
                out,
                to,
                "alarm_emitted" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #337: __FC_UTF8_<n> sentinel collision, -P line drop, UTF-8 crash
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "frama-c",
                "-eva",
                "bug_logic_preprocess_sentinels_linedrop_sentinel.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Alarm  ] Assertion 'sentinel_hit'" in out)
            and ("[  Valid  ] Assertion 'sentinel_hit'" not in out)
        )
        cases.append(
            _case(
                "parser-337-utf8-sentinel-collision",
                337,
                "defect",
                code,
                out,
                to,
                "sentinel_preserved" if sound else "sentinel_rewritten_to_A",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-cpp-command",
                "gcc -E -C -P -o %2 %1",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_preprocess_sentinels_linedrop_p.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Post-condition" in out)
        )
        cases.append(
            _case(
                "parser-337-cpp-P-linedrop",
                337,
                "defect",
                code,
                out,
                to,
                "ensures_preserved" if sound else "ensures_line_dropped",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-eva",
                "bug_logic_preprocess_sentinels_linedrop_crash.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion" in out)
        )
        cases.append(
            _case(
                "parser-337-utf8-digit-crash",
                337,
                "defect",
                code,
                out,
                to,
                "utf8_minus_1_valid" if sound else "char_chr_crash",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-eva",
                "ctl_logic_preprocess_sentinels_linedrop_sentinel.i",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Alarm  ] Assertion 'sentinel_hit'" in out)
        )
        cases.append(
            _case(
                "parser-337-ctl-sentinel",
                337,
                "control",
                code,
                out,
                to,
                "alarm_emitted" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_preprocess_sentinels_linedrop_p.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Post-condition" in out)
        )
        cases.append(
            _case(
                "parser-337-ctl-no-P",
                337,
                "control",
                code,
                out,
                to,
                "ensures_unproved" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-eva",
                "ctl_logic_preprocess_sentinels_linedrop_crash.i",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion" in out)
        )
        cases.append(
            _case(
                "parser-337-ctl-utf8-i",
                337,
                "control",
                code,
                out,
                to,
                "utf8_valid" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #338: logic_lexer \x byte split & octal/UCN crashes
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_lexer_hex_oct_ucn_hex.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Post-condition" not in out)
            and ("[  Valid  ] Assertion 'hex_041'" not in out)
            and ("[  Valid  ] Assertion 'wide_1234'" not in out)
        )
        cases.append(
            _case(
                "parser-338-acsl-hex-split",
                338,
                "defect",
                code,
                out,
                to,
                "hex_values_exact" if sound else "hex_byte_split_proved_false",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_lexer_hex_oct_ucn_oct.c", "-print"],
            work,
        )
        sound = (
            (code != 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("Invalid_argument" not in out)
            and ("annot-error" in out)
        )
        cases.append(
            _case(
                "parser-338-acsl-oct-crash",
                338,
                "defect",
                code,
                out,
                to,
                "oct_overflow_clean_error" if sound else "char_chr_crash",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_lexer_hex_oct_ucn_ucn.c", "-print"],
            work,
        )
        sound = (
            (code != 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("Unknown error" not in out)
            and ("annot-error" in out)
        )
        cases.append(
            _case(
                "parser-338-acsl-ucn-crash",
                338,
                "defect",
                code,
                out,
                to,
                "ucn_surrogate_clean_error" if sound else "uchar_of_int_crash",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_logic_lexer_hex_oct_ucn_hex.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Post-condition" in out)
        )
        cases.append(
            _case(
                "parser-338-ctl-hex",
                338,
                "control",
                code,
                out,
                to,
                "postcond_unproved" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_logic_lexer_hex_oct_ucn_oct.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'oct_377'" in out)
        )
        cases.append(
            _case(
                "parser-338-ctl-oct",
                338,
                "control",
                code,
                out,
                to,
                "oct_377_valid" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_logic_lexer_hex_oct_ucn_ucn.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("\\forall integer x; x == x;" in out)
        )
        cases.append(
            _case(
                "parser-338-ctl-ucn",
                338,
                "control",
                code,
                out,
                to,
                "ucn_forall_ok" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #339: check requires token merge & state_stack leak
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_lexer_check_merge_stack_merge.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Check" in out)
            and ("[  Valid  ] Check" not in out)
        )
        cases.append(
            _case(
                "parser-339-check-requires-merge",
                339,
                "defect",
                code,
                out,
                to,
                "requires_var_preserved" if sound else "check_requires_merged_proved_valid",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_lexer_check_merge_stack_leak.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("assert lbl: 1 == 1;" in out)
        )
        cases.append(
            _case(
                "parser-339-state-stack-leak",
                339,
                "defect",
                code,
                out,
                to,
                "lbl_parsed_no_leak" if sound else "unexpected_colon_leak",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_logic_lexer_check_merge_stack_merge.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Check" in out)
        )
        cases.append(
            _case(
                "parser-339-ctl-check-merge",
                339,
                "control",
                code,
                out,
                to,
                "check_unproved" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_logic_lexer_check_merge_stack_leak.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("assert lbl: 1 == 1;" in out)
        )
        cases.append(
            _case(
                "parser-339-ctl-stack-leak",
                339,
                "control",
                code,
                out,
                to,
                "lbl_ok" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #340: loop assigns drop & unloaded plugin extension contract drop
        # ------------------------------------------------------------------
        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_parser_loop_ext_drop_loop.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("loop assigns \\nothing;" in out)
        )
        cases.append(
            _case(
                "parser-340-loop-assigns-drop",
                340,
                "defect",
                code,
                out,
                to,
                "loop_assigns_preserved" if sound else "loop_assigns_dropped",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_parser_loop_ext_drop_ext.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Post-condition" in out)
        )
        cases.append(
            _case(
                "parser-340-unloaded-ext-drop",
                340,
                "defect",
                code,
                out,
                to,
                "ensures_false_preserved" if sound else "contract_dropped",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_logic_parser_loop_ext_drop_loop.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("loop assigns \\nothing;" in out)
        )
        cases.append(
            _case(
                "parser-340-ctl-loop",
                340,
                "control",
                code,
                out,
                to,
                "loop_assigns_ok" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_logic_parser_loop_ext_drop_ext.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[    -    ] Post-condition" in out)
        )
        cases.append(
            _case(
                "parser-340-ctl-ext",
                340,
                "control",
                code,
                out,
                to,
                "postcond_unproved" if sound else "control_failed",
                sound,
            )
        )

        # ------------------------------------------------------------------
        # #341: unary + erasure (sizeof(+c)), label escape, inductive scope
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "bug_logic_parser_unary_plus_sizeof.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'acsl_says_1'" not in out)
        )
        cases.append(
            _case(
                "parser-341-unary-plus-sizeof",
                341,
                "defect",
                code,
                out,
                to,
                "unary_plus_not_erased" if sound else "sizeof_plus_c_proved_1",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_parser_unary_plus_label.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("\\3" not in out)
            and ("it\\'s" in out or "it's" in out)
        )
        cases.append(
            _case(
                "parser-341-label-escape",
                341,
                "defect",
                code,
                out,
                to,
                "quote_escaped_cleanly" if sound else "quote_corrupted_to_backslash3",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "bug_logic_parser_unary_plus_inductive.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("inductive foo<a>" in out)
        )
        cases.append(
            _case(
                "parser-341-inductive-scope",
                341,
                "defect",
                code,
                out,
                to,
                "inductive_parsed" if sound else "tvar_exited_early",
                sound,
            )
        )

        code, out, to = _run(
            [
                "frama-c",
                "-wp",
                "-wp-prover",
                "alt-ergo",
                "-wp-cache",
                "none",
                "ctl_logic_parser_unary_plus_sizeof.c",
                "-then",
                "-report",
            ],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("[  Valid  ] Assertion 'both_1'" in out)
        )
        cases.append(
            _case(
                "parser-341-ctl-sizeof",
                341,
                "control",
                code,
                out,
                to,
                "both_1_valid" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_logic_parser_unary_plus_label.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("assert its: x == x;" in out)
            and ("\\3" not in out)
        )
        cases.append(
            _case(
                "parser-341-ctl-label",
                341,
                "control",
                code,
                out,
                to,
                "label_ok" if sound else "control_failed",
                sound,
            )
        )

        code, out, to = _run(
            ["frama-c", "-no-unicode", "ctl_logic_parser_unary_plus_inductive.c", "-print"],
            work,
        )
        sound = (
            (code == 0)
            and (not to)
            and (not _has_crash(code, out))
            and ("inductive foo<a>" in out)
        )
        cases.append(
            _case(
                "parser-341-ctl-inductive",
                341,
                "control",
                code,
                out,
                to,
                "inductive_ok" if sound else "control_failed",
                sound,
            )
        )

    return cases


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        print(f"Usage: {argv[0]} <repro_dir> <out.json>", file=sys.stderr)
        return 2
    repro_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()
    cases = run_all(repro_dir)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps({"cases": cases}, indent=2) + "\n", encoding="utf-8")

    defects = [c for c in cases if c["role"] == "defect"]
    controls = [c for c in cases if c["role"] == "control"]
    d_sound = sum(1 for c in defects if c["sound"])
    c_sound = sum(1 for c in controls if c["sound"])
    crashes = sum(1 for c in cases if c["crash"])
    print(
        f"[check_parser] defects_sound={d_sound}/{len(defects)} "
        f"controls_sound={c_sound}/{len(controls)} crashes={crashes}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
