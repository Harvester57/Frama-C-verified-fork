#!/usr/bin/env python3
"""Deterministic one-way sync from Frama-C-Verification into Frama-C-verified-fork.

Copies Rocq-extracted OCaml cores, audited shims, Eva domain adapters (with the
engine taint overlay applied), and self-contained regression suites from a local
checkout of Frama-C-Verification, writes Dune build files for the built-in
verified Eva domains plugin, normalizes text files to LF, and regenerates
verified/VERIFIED_MANIFEST.json.

Every sync also rebuilds each patched upstream file from upstream_base_commit
and the drop-in layer patches, in the order apply_upstream_patches applies
them, records the SHA-256 of each rebuilt file in the manifest (checked by
audit_manifest.py), and fails when a fork file differs from its rebuild or
when a layer patch does not apply to the upstream base.

Usage:
    python3 verified/scripts/sync_from_verification.py \
        --verification-repo ../Frama-C-Verification [--apply-patches]
    python3 verified/scripts/sync_from_verification.py \
        --verification-repo ../Frama-C-Verification --check-patched-files \
        [--verification-ref REF]
"""

from __future__ import annotations

import argparse
import hashlib
import io
import json
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path
from typing import Any

FORK_ROOT = Path(__file__).resolve().parents[2]

KERNEL_CORES = [
    ("ival-verified", "ival_core_rocq", "Ival_core"),
    ("fval-verified", "fval_core_rocq", "Fval_core"),
    ("builtins-float-verified", "builtins_float_core_rocq", "BuiltinsFloat_core"),
    ("cvalue-verified", "cvalue_core_rocq", "Cvalue_core"),
    ("offsetmap-verified", "offsetmap_core_rocq", "Offsetmap_core"),
    ("model-verified", "model_core_rocq", "Model_core"),
]

ENGINE_CORES = [
    ("taint-verified", "taint_core_rocq", "Taint_core"),
]

NON_EVA_CORES = [
    ("rte-verified", "rte_core_rocq", "Rte_core"),
    ("acsl-typing-verified", "acsl_typing_core_rocq", "AcslTyping_core"),
    ("cil-verified", "cil_core_rocq", "Cil_core"),
    ("cil-transform-verified", "cil_transform_core_rocq", "CilTransform_core"),
    ("wp-qed-verified", "wp_qed_core_rocq", "WpQed_core"),
    ("wp-vc-verified", "wp_vc_core_rocq", "WpVc_core"),
    ("wp-region-why3-verified", "wp_region_why3_core_rocq", "WpRegionWhy3_core"),
]

V4_CORES = [
    ("parser-verified", "parser_core_rocq", "Parser_core"),
    ("kernel-spec-verified", "kernel_spec_core_rocq", "KernelSpec_core"),
    ("wp-backend-verified", "wp_backend_core_rocq", "WpBackend_core"),
    ("from-pdg-slicing-verified", "from_pdg_slicing_core_rocq", "FromPdgSlicing_core"),
]

V4_SUBPATCHES = ("lib_reexport", "parser", "kernelspec", "wpbackend", "fps")

V5_CORES = [
    ("eacsl-verified", "eacsl_core_rocq", "Eacsl_core"),
    ("eacsl-ext-verified", "eacsl_ext_core_rocq", "EacslExt_core"),
    (
        "specialized-plugins-verified",
        "specialized_plugins_core_rocq",
        "SpecializedPlugins_core",
    ),
]

V5_SUBPATCHES = (
    "lib_reexport",
    "eacsl_ocaml",
    "eacsl_runtime",
    "specialized_aorai_inst_imp",
    "specialized_analysis",
)

HPTMAP_KERNEL_CORES = [
    ("hptmap-verified", "hptmap_core_rocq", "Hptmap_core"),
]

V6_CORES = [
    (
        "kernel-stdlib-aux-verified",
        "kernel_stdlib_aux_core_rocq",
        "KernelStdlibAux_core",
    ),
]

V6_SUBPATCHES = (
    "lib_reexport",
    "variadic",
    "analysis",
    "printing",
    "libc",
)

EVA_EXT_CORES = [
    ("builtins-mem-verified", "builtins_mem_core_rocq", "BuiltinsMem_core"),
    ("init-scoping-verified", "init_scoping_core_rocq", "InitScoping_core"),
    ("partitioning-verified", "partitioning_core_rocq", "Partitioning_core"),
    ("logic-eval-verified", "logic_eval_core_rocq", "LogicEval_core"),
    ("logic-eval-ext-verified", "logic_eval_ext_core_rocq", "LogicEvalExt_core"),
    ("numerors-verified", "numerors_core_rocq", "Numerors_core"),
    ("traces-verified", "traces_core_rocq", "Traces_core"),
    ("mthread-verified", "mthread_core_rocq", "Mthread_core"),
]

EVA_EXT_SUBPATCHES = (
    "eva_dune",
    "builtins_init",
    "logic_eval",
    "partitioning",
    "numerors",
    "traces",
    "mthread",
)

EVA_CORE_V7_CORES = [
    ("eva-infra-verified", "eva_infra_core_rocq", "EvaInfra_core"),
    ("apron-glue-verified", "apron_glue_core_rocq", "ApronGlue_core"),
    ("eva-glue-verified", "eva_glue_core_rocq", "EvaGlue_core"),
    ("memexec-verified", "memexec_core_rocq", "MemExec_core"),
    ("eval-transfer-verified", "eval_transfer_core_rocq", "EvalTransfer_core"),
    ("domain-product-verified", "domain_product_core_rocq", "DomainProduct_core"),
    ("subdivided-eval-verified", "subdivided_eval_rocq", "SubdividedEval_core"),
    ("engine-verified", "engine_core_rocq", "Engine_core"),
]

EVA_CORE_V7_SUBPATCHES = (
    "eva_v7_dune",
    "eva_infra",
    "eva_glue_engine",
    "eval_subdiv_memexec",
    "domain_product",
    "apron_glue",
)

WP_FULL_V8_SUBPATCHES = (
    "wp_qed_full",
    "wp_vc_full",
    "wp_region_memval",
    "alias_full",
)

CIL_ACSL_FULL_V8_SUBPATCHES = (
    "cil_core_full",
    "cil_transform_full",
    "acsl_typing_full",
)

WP_GAP_V9_CORES = [
    ("wp-gap-verified", "wp_gap_core_rocq", "WpGap_core"),
]

WP_GAP_V9_SUBPATCHES = (
    "wp_gap_dune",
    "wp_gap_memory",
    "wp_gap_logic",
    "wp_gap_import_driver",
)

EVA_GAP_V9_CORES = [
    ("eva-gap-verified", "eva_gap_core_rocq", "EvaGap_core"),
]

EVA_GAP_V9_SUBPATCHES = (
    "lib_reexport",
    "rational_numerors",
    "abstract_interp",
    "eva_domains_engine",
    "mthread_v9",
    "glue_builtins_part",
    "glue_traces_logic",
)

EVA_TAIL_V10_CORES = [
    ("inout-sign-verified", "inout_sign_core_rocq", "InoutSign_core"),
    ("bitwise-offsm-verified", "bitwise_offsm_rocq", "BitwiseOffsm_core"),
]

EVA_TAIL_V10_SUBPATCHES = (
    "eva_v10_dune",
    "builtins_split_watch",
    "inout_domain_v10",
    "cvalue_fwd_bwd",
    "offsm_native_v10",
)

GLUE_V10_SUBPATCHES = (
    "rte_glue_v10",
    "wp_tac_glue_v10",
    "cil_acsl_glue_v10",
    "kernel_180_fix",
    "parser_v4_glue_v10",
    "kernelspec_fps_v4_glue_v10",
    "ksa_v6_glue_v10",
    "taint_engine_glue_v10",
)

KERNEL_V11_SUBPATCHES = (
    "int_interval_v11",
    "int_val_ival_v11",
    "fval_v11",
    "cvalue_offsetmap_v11",
    "model_lmap_v11",
)

WP_RTE_KS_V12_SUBPATCHES = (
    "kernelspec_v12",
    "rte_v12",
    "wp_backend_vc_v12",
    "wp_region_alias_v12",
    "wp_gap_v12",
)

S1_ABSTRACT_INTERP_V13_SUBPATCHES = (
    "fval_v13",
    "ival_cvalue_v13",
    "offsetmap_v13",
    "model_lmap_v13",
    "hptmap_v13",
)

S2_EVA_DOMAINS_V14_SUBPATCHES = (
    "offsm_inout_v14",
    "taint_hooks_v14",
)

S3_KERNEL_NON_EVA_V15_SUBPATCHES = (
    "parser_v15",
    "slicing_specialized_v15",
)

S4_EVA_EXT_GAP_V16_SUBPATCHES = (
    "eva_gap_engine_v16",
    "eva_gap_domains_v16",
    "eva_ext_logic_init_v16",
    "eva_ext_v7_v16",
)

TCB_CLASS_B_V17_SUBPATCHES = (
    "kernel_hptmap_v17",
    "wp_qed_v17",
    "eva_gap_v17",
)

PIPELINE_COMPAT_V18_SUBPATCHES = (
    "cil_acsl_v18",
    "wp_soundness_v18",
    "eacsl_runtime_v18",
    "libc_soundness_v18",
)

CLASS_A_WAVE1_V19_SUBPATCHES = (
    "v19_eva_b",
    "v19_parser_kernel_b",
    "v19_wp_eacsl_plugins_b",
)

CLASS_A_WAVE2_V20_SUBPATCHES = (
    "v20_eacsl",
    "v20_eva_engine",
    "v20_wp",
)

CLASS_A_WAVE3_V21_SUBPATCHES = (
    "v21_s1_abstract_interp",
    "v21_s2_domains",
    "v21_eva_logic_engine",
    "v21_wp_eacsl_kernel",
)

CLASS_A_WAVE4_V22_SUBPATCHES = (
    "v22_class_b_zero",
    "v22_s1_s2_closure",
    "v22_class_c_lift",
)

W2_PTR_STAGED_V23_SUBPATCHES = (
    "ptr_model_v23",
    "non_derived_v23",
    "cil_align_memo_v23",
)

FC_CERTC_FILES = [
    ("cil-clight-bridge/rocq/zarith_shim.ml", "zarith_shim.ml", "audited_shim"),
    (
        "cil-clight-bridge/rocq/extracted/cil_clight_bridge_core_rocq.ml",
        "cil_clight_bridge_core_rocq.ml",
        "extracted_core",
    ),
    (
        "cil-clight-bridge/rocq/extracted/cil_clight_bridge_core_rocq.mli",
        "cil_clight_bridge_core_rocq.mli",
        "extracted_core",
    ),
    ("cil-clight-bridge/rocq/rocq_report.json", "rocq_report.json", "fc_certc_tool"),
    (
        "cil-clight-bridge/fc_certc/export_cil_sexp.ml",
        "export_cil_sexp.ml",
        "fc_certc_tool",
    ),
    ("cil-clight-bridge/fc_certc/parse_clight.ml", "parse_clight.ml", "fc_certc_tool"),
    (
        "cil-clight-bridge/fc_certc/cil_clight_validator.ml",
        "cil_clight_validator.ml",
        "fc_certc_tool",
    ),
    ("cil-clight-bridge/fc_certc/fc_certc.py", "fc_certc.py", "fc_certc_tool"),
    ("cil-clight-bridge/fc_certc/fc-certc", "fc-certc", "fc_certc_tool"),
    ("cil-clight-bridge/fc_certc/build_tools.sh", "build_tools.sh", "fc_certc_tool"),
]

EVA_DOMAIN_CORES = [
    ("inout-sign-verified", "inout_sign_core_rocq", "InoutSign_core"),
    ("equality-verified", "equality_core_rocq", "Equality_core"),
    ("symbolic-locs-verified", "symbolic_locs_core_rocq", "SymbolicLocs_core"),
    ("octagons-verified", "octagons_core_rocq", "Octagons_core"),
    ("gauges-verified", "gauges_core_rocq", "Gauges_core"),
    ("gauges-term-verified", "gauges_term_core_rocq", "GaugesTerm_core"),
    ("bitwise-offsm-verified", "bitwise_offsm_rocq", "BitwiseOffsm_core"),
    ("multidim-glue-verified", "multidim_glue_rocq", "MultidimGlue_core"),
]

EVA_ADAPTERS = [
    ("verified_sign", "verified-sign"),
    ("verified_equality", "verified-equality"),
    ("verified_taint", "verified-taint"),
    ("verified_symbolic_locs", "verified-symbolic-locs"),
    ("verified_octagon", "verified-octagon"),
    ("verified_gauges", "verified-gauges"),
    ("verified_bitwise", "verified-bitwise"),
    ("verified_multidim", "verified-multidim"),
]

ENGINE_PTESTS_CLASSIFICATION = {
    "plugins/eva/tests/secure_flow/malloc3.0": {
        "category": "soundness_fix",
        "reason": "Taint_core #48 engine hook fix: tainted control scope merges states soundly across allocation paths.",
    },
    "plugins/eva/tests/secure_flow/loop3.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/secure_flow/loop4.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/secure_flow/loop5.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/value/taint.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
}

V5_CROSS_LAYER_PTESTS_CLASSIFICATION = {
    "tests/spec/statement_behavior.0": {
        "category": "soundness_fix",
        "reason": "SpecializedPlugins_core #363 (Inout api_inout_asm): inline asm inputs and outputs are now soundly recorded in operational inputs and sure outputs.",
    },
}

V6_CROSS_LAYER_PTESTS_CLASSIFICATION = {
    "plugins/eva/tests/value/equality.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #387 (share/libc/math.h): sqrtf contract now uses exact IEEE-754 \\round_float postcondition.",
    },
    "plugins/eva/tests/value/gauges.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real comparison for sound ACSL round-tripping.",
    },
    "plugins/eva/tests/value/multi_taint.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #412 (variadic scanf): \\initialized(&taint_var) is now guarded by \\result > 0, soundly flagging unchecked scanf read.",
    },
    "plugins/eva/tests/value/summary.3": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "plugins/rte/tests/basic/precond.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int RTE assertion bounds.",
    },
    "plugins/slicing/tests/slicing/unravel-variance.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "plugins/slicing/tests/slicing/unravel-variance.1": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "plugins/slicing/tests/slicing/unravel-variance.2": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "plugins/slicing/tests/slicing/unravel-variance.3": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "plugins/slicing/tests/slicing/unravel-variance.4": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer-to-real float_to_int alarm bounds.",
    },
    "tests/spec/behavior_assert.0": {
        "category": "soundness_fix",
        "reason": "LogicEvalExt_core #126 (for_behavior_status): behavior-guarded assert \\false with unknown assumes now soundly reports unknown instead of invalid.",
    },
    "tests/libc/stdio_c.0": {
        "category": "soundness_fix",
        "reason": "LogicEvalExt_core #127 (eval_freeable): weak/possibly-freed heap bases now soundly emit unknown for \\freeable precondition.",
    },
    "tests/misc/booleans.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): TCast coercion precedence now prints (integer)(x != 0) instead of ((integer)x != 0).",
    },
    "plugins/e-acsl/tests/constructs/quantif.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (cil_printer.ml): explicit (real) coercion printed on integer bounds in real quantification.",
    },
    "plugins/e-acsl/tests/temporal/t_dpointer.0": {
        "category": "soundness_fix",
        "reason": "LogicEvalExt_core #127 (eval_freeable): weak/possibly-freed heap base now soundly emits unknown for free precondition 'freeable'.",
    },
    "plugins/e-acsl/tests/bts/bts2192.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/__fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #401).",
    },
    "plugins/e-acsl/tests/bts/bts2252.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/string.h and __fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #401).",
    },
    "plugins/e-acsl/tests/bts/issue-eacsl-40.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/__fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #401).",
    },
    "plugins/e-acsl/tests/builtin/strcat.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h warnings from KernelStdlibAux_core strto* contract fixes (#399).",
    },
    "plugins/e-acsl/tests/builtin/strcmp.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h warnings from KernelStdlibAux_core strto* contract fixes (#399).",
    },
    "plugins/e-acsl/tests/builtin/strcpy.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h warnings from KernelStdlibAux_core strto* contract fixes (#399).",
    },
    "plugins/e-acsl/tests/builtin/strlen.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h warnings from KernelStdlibAux_core strto* contract fixes (#399).",
    },
    "plugins/e-acsl/tests/concurrency/parallel_threads.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/pthread.h and stdlib.h warnings from KernelStdlibAux_core libc contract fixes (#399, #405).",
    },
    "plugins/e-acsl/tests/concurrency/sequential_threads.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/pthread.h warnings from KernelStdlibAux_core libc contract fixes (#405).",
    },
    "plugins/e-acsl/tests/concurrency/threads_debug.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/pthread.h and stdlib.h warnings from KernelStdlibAux_core libc contract fixes (#399, #405).",
    },
    "plugins/e-acsl/tests/concurrency/threads_safe_locations.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/pthread.h warnings from KernelStdlibAux_core libc contract fixes (#405).",
    },
    "plugins/e-acsl/tests/memory/hidden_malloc.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h and __fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #399, #401).",
    },
    "plugins/e-acsl/tests/memory/mainargs.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/__fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #401).",
    },
    "plugins/e-acsl/tests/memory/memalign.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h warnings from KernelStdlibAux_core posix_memalign/strto* contract fixes (#399).",
    },
    "plugins/e-acsl/tests/temporal/t_fun_lib.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h and __fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #399, #401).",
    },
    "plugins/e-acsl/tests/temporal/t_getenv.0": {
        "category": "precision",
        "reason": "Line-number shift in FRAMAC_SHARE/libc/stdlib.h and __fc_string_axiomatic.h warnings from KernelStdlibAux_core libc contract fixes (#398, #399, #401).",
    },
}

V7_CROSS_LAYER_PTESTS_CLASSIFICATION = {
    "plugins/pdg/tests/pdg/top_pdg_input.0": {
        "category": "soundness_fix",
        "reason": "EvaInfra_core #149 (results.ml Response.consolidated): preserves Top under -eva-no-results so Inout/PDG soundly reports ANYTHING(origin:Unknown) instead of unsound partial zones.",
    },
    "tests/misc/help-messages.8": {
        "category": "precision",
        "reason": "EvaGlue_core #218 (parameters.ml EqualityCallFunction.help): fixes stale -eva-equality-call option name to canonical -eva-equality-through-calls in Eva help output.",
    },
}

V8_CROSS_LAYER_PTESTS_CLASSIFICATION: dict[str, dict[str, str]] = {
    "plugins/acsl-importer/tests/basic/unroll_loops.7": {
        "category": "soundness_fix",
        "reason": "CilTransform_core #250 (cil_acsl_full_v8_patch unfold_loops.ml): emits checked loop-invariant assertions on each unrolled loop copy instead of silently dropping them.",
    },
    "plugins/acsl-importer/tests/basic/unroll_loops.8": {
        "category": "soundness_fix",
        "reason": "CilTransform_core #250 (cil_acsl_full_v8_patch unfold_loops.ml): emits checked loop-invariant assertions on each unrolled loop copy instead of silently dropping them.",
    },
    "plugins/acsl-importer/tests/basic/unroll_loops.9": {
        "category": "soundness_fix",
        "reason": "CilTransform_core #250 (cil_acsl_full_v8_patch unfold_loops.ml): emits checked loop-invariant assertions on each unrolled loop copy instead of silently dropping them.",
    },
    "plugins/acsl-importer/tests/basic/unroll_loops.12": {
        "category": "soundness_fix",
        "reason": "CilTransform_core #250 (cil_acsl_full_v8_patch unfold_loops.ml): preserves loop invariant \\false as an explicit assertion on the unrolled iteration instead of silently dropping it.",
    },
    "plugins/constant_propagation/tests/constant_propagation/const_globals.0": {
        "category": "soundness_fix",
        "reason": "Cil_core #203/#204 (cil_acsl_full_v8_patch substitute_const_globals.ml): refuses to constant-fold reads from incomplete-dimension array float const G[] whose bounds are unknown.",
    },
    "plugins/e-acsl/tests/bts/bts2386.0": {
        "category": "soundness_fix",
        "reason": "AcslTyping_core #241 (cil_acsl_full_v8_patch logic_typing.ml): soundly rejects invalid pointer subtraction between incompatible types unsigned char const * and void const *.",
    },
}

V18_PTESTS_CLASSIFICATION: dict[str, dict[str, Any]] = {
    **{
        k: {
            "category": "precision",
            "reason": "v18 (wp_soundness_v18.patch, cvalue_backward.ml): guarded backward_mult and backward_shiftlt refine integer intervals and eliminate unreachable overflow alarms.",
            "attribution": "this layer",
            "impact": "not computed",
            "issues": [],
            "layer": "pipeline_compat_v18_patch",
        }
        for k in (
            "plugins/eva/tests/value/modulo.0",
            "plugins/eva/tests/value/overflow.0",
            "plugins/eva/tests/value/shift_big.0",
            "plugins/pdg/tests/pdg/dpds_intra.0",
            "plugins/pdg/tests/pdg/dpds_intra.1",
            "plugins/pdg/tests/pdg/dpds_intra.2",
            "plugins/pdg/tests/pdg/dpds_intra.3",
            "plugins/pdg/tests/pdg/dpds_intra.4",
            "plugins/pdg/tests/pdg/dpds_intra.6",
            "plugins/pdg/tests/pdg/dpds_intra.7",
            "plugins/pdg/tests/pdg/dpds_intra.8",
            "plugins/sparecode/tests/sparecode/bts324_bis.0",
            "plugins/sparecode/tests/sparecode/bts324_bis.1",
            "plugins/sparecode/tests/sparecode/bts324_bis.2",
            "plugins/sparecode/tests/sparecode/bts334.0",
            "plugins/sparecode/tests/sparecode/bts334.1",
        )
    },
    **{
        k: {
            "category": "precision",
            "reason": "v18 (cil_acsl_v18.patch, cil_printer.ml, patch #20 20-kernel-alignas-member-printed-after-declarator.patch): prints _Alignas as a declaration specifier with the base type instead of inside the declarator.",
            "attribution": "this layer",
            "impact": "not computed",
            "issues": [],
            "layer": "pipeline_compat_v18_patch",
        }
        for k in (
            "plugins/rte/tests/basic/unaligned_pointer.0",
            "tests/syntax/alignas_typing_constrains.2",
            "tests/syntax/alignas_typing_constrains.3",
            "tests/syntax/alignas_typing_constrains.29",
            "tests/syntax/alignas_typing_constrains.30",
        )
    },
    "plugins/wp/tests/wp_plugin/subset_fopen.0": {
        "category": "precision",
        "reason": "v18 (libc_soundness_v18.patch, share/libc/stdio.h, patches #72/#96/#101): WP global counter shift G___fc_fopen_22 -> G___fc_fopen_25 from stdio.h ghost pipe state and contract updates.",
        "attribution": "this layer",
        "impact": "not computed",
        "issues": [],
        "layer": "pipeline_compat_v18_patch",
    },
    **{
        k: {
            "category": "precision",
            "reason": "v18 (libc_soundness_v18.patch, share/libc/stdio.h, patch #72): Alias analyzes newly added ghost global __fc_pipe_status in stdio.h.",
            "attribution": "this layer",
            "impact": "not computed",
            "issues": [],
            "layer": "pipeline_compat_v18_patch",
        }
        for k in (
            "plugins/alias/tests/fixed_bugs/arrays.0",
            "plugins/alias/tests/fixed_bugs/ex_jfla.0",
            "plugins/alias/tests/fixed_bugs/ex_jfla_2.0",
            "plugins/alias/tests/fixed_bugs/ex_jfla_3.0",
            "plugins/alias/tests/fixed_bugs/records.0",
        )
    },
    **{
        k: {
            "category": "precision",
            "reason": "v18 (libc_soundness_v18.patch): updated share/libc header includes and newly added sys/epoll.h and sys/inotify.h (fc_libc.5 reports them absent from unmodified tests/libc/fc_libc.c).",
            "attribution": "this layer",
            "impact": "not computed",
            "issues": [],
            "layer": "pipeline_compat_v18_patch",
        }
        for k in (
            "tests/libc/fc_libc.0",
            "tests/libc/fc_libc.2",
            "tests/libc/fc_libc.5",
        )
    },
    **{
        k: {
            "category": "precision",
            "reason": "v18 (libc_soundness_v18.patch, share/libc/signal.h): sigaction assigns refinement eliminates garbled mix on *oldact.",
            "attribution": "this layer",
            "impact": "not computed",
            "issues": [],
            "layer": "pipeline_compat_v18_patch",
        }
        for k in (
            "tests/libc/signal_c_h.0",
            "tests/libc/signal_c_h.1",
        )
    },
    "tests/libc/sys_select.0": {
        "category": "precision",
        "reason": "v18 (libc_soundness_v18.patch, share/libc/sys/types.h + __fc_inet.h): reorders __fc_fds_state and refines .sin_zero[0..7] evaluation.",
        "attribution": "this layer",
        "impact": "not computed",
        "issues": [],
        "layer": "pipeline_compat_v18_patch",
    },
}

UPSTREAM_E0C3E9DE_PTESTS_CLASSIFICATION: dict[str, dict[str, Any]] = {
    "plugins/wp/tests/wp_acsl/pointer_comparable.1": {
        "category": "soundness_fix",
        "reason": "WpGap_core #424 (wp_gap_v9_patch LogicSemantics.ml): upstream -wp-model bytes variant of pointer_comparable.0; enforces \\null-aware ACSL 2.13 pointer comparability via Wp_gap_core_rocq.api_ptr_comparable.",
        "attribution": "this layer",
        "impact": "soundness",
        "issues": [424],
        "layer": "wp_gap_v9_patch",
    },
    "tests/spec/const_fold_term.0": {
        "category": "soundness_fix",
        "reason": "KernelStdlibAux_core #404 (v6_patch cil_printer.ml): upstream c984d3e992 updated const_fold_term.0 with TCast coercions over relational/logical terms; verified cil_printer prints sound parenthesization (Z)(0 != 0 || 21 != 0) instead of upstream ((Z)0 != 0 || 21 != 0).",
        "attribution": "this layer",
        "impact": "soundness",
        "issues": [404],
        "layer": "v6_patch",
    },
}

# Readers of dropin-integration/<layer>/ptests_classification.json. Each file is read in the
# format it is written in: a file with a top-level "classifications" key is generated by
# tools/ledger/attribution.py of Frama-C-Verification from its ablation records; any other file
# is a legacy hand-written list, in one of three shapes:
#   - a flat map {"<suite>/<case>": {"category": "soundness_fix" | "precision", "reason": ...}};
#   - the WP split form {"soundness_fixes": {...}, "precision_diffs": {...}};
#   - kernel_v11's {"classified_diffs": [{"log": "_build/default/<suite>/result/<case>.res.log", ...}]}.
LEGACY_FLAT_CLASSIFICATION_LAYERS = (
    "kernel_patch",
    "non_eva_patch",
    "unified_patch",
    "v4_patch",
    "v5_patch",
    "hptmap_kernel_patch",
    "v6_patch",
    "eva_ext_patch",
    "eva_core_v7_patch",
    "cil_acsl_full_v8_patch",
    "eva_gap_v9_patch",
    "eva_tail_v10_patch",
    "glue_v10_patch",
)
LEGACY_SPLIT_CLASSIFICATION_LAYERS = ("wp_full_v8_patch", "wp_gap_v9_patch")
LEGACY_LOG_CLASSIFICATION_LAYER = "kernel_v11_patch"

# The fork's own hand-written entries, merged last over legacy input only. Generated input
# carries its own attribution for every one of these cases, which these tables must not override.
FORK_PTESTS_CLASSIFICATION_TABLES = (
    ENGINE_PTESTS_CLASSIFICATION,
    V5_CROSS_LAYER_PTESTS_CLASSIFICATION,
    V6_CROSS_LAYER_PTESTS_CLASSIFICATION,
    V7_CROSS_LAYER_PTESTS_CLASSIFICATION,
    V8_CROSS_LAYER_PTESTS_CLASSIFICATION,
)


def is_generated_classification(data: Any) -> bool:
    """A generated classification file has a top-level "classifications" key; a legacy one has none."""
    return isinstance(data, dict) and "classifications" in data


def merge_ptests_classifications(
    di: Path,
) -> tuple[dict[str, dict[str, Any]], dict[str, Any]]:
    """Merge the ptests classification files of every layer of `di` (a dropin-integration directory).

    Returns the map written to verified/tests/ptests_classification.json, from case key to entry,
    and a summary of what was read. The category of an entry is the bucket the assessment counts:
      - "soundness_fix" or "precision": an attributed change. A legacy entry keeps its category. A
        generated entry with an attribution other than "none" is "soundness_fix" when its computed
        impact is "soundness" and "precision" otherwise, as dropin-integration/ptests_allowlist.py
        of Frama-C-Verification buckets it.
      - "unattributed": a case whose entry in a generated file has attribution "none" and that no
        file attributes. The assessment reports these cases and does not fail on them.
    A generated entry also keeps "attribution", "impact" (the computed category), "issues" and
    "layer". Generated files are read in the order of their Tier 1 step; at a later step an
    attributed entry replaces an earlier one, and an attributed entry always wins over "none", as in
    ptests_allowlist.allowlist for the full stack. With legacy input only, the result is the map
    earlier syncs wrote, the fork's own tables included.
    """
    loaded: dict[str, Any] = {
        path.parent.name: json.loads(path.read_text(encoding="utf-8"))
        for path in sorted(di.glob("*/ptests_classification.json"))
    }
    generated = {
        name: data for name, data in loaded.items() if is_generated_classification(data)
    }

    def legacy(name: str) -> Any:
        return None if name in generated else loaded.get(name)

    merged: dict[str, dict[str, Any]] = {}
    legacy_read: list[str] = []
    for name in LEGACY_FLAT_CLASSIFICATION_LAYERS:
        data = legacy(name)
        if data is not None:
            merged.update(data)
            legacy_read.append(name)
    for name in LEGACY_SPLIT_CLASSIFICATION_LAYERS:
        data = legacy(name)
        if data is not None:
            for key, reason in data.get("soundness_fixes", {}).items():
                merged[key] = {"category": "soundness_fix", "reason": reason}
            for key, reason in data.get("precision_diffs", {}).items():
                merged[key] = {"category": "precision", "reason": reason}
            legacy_read.append(name)
    data = legacy(LEGACY_LOG_CLASSIFICATION_LAYER)
    if data is not None:
        for entry in data.get("classified_diffs", []):
            log_path = str(entry.get("log", ""))
            m = re.match(r"^_build/default/(.+)/result/([^/]+)\.res\.log$", log_path)
            if not m:
                continue
            key = f"{m.group(1)}/{m.group(2)}"
            raw_cat = str(entry.get("category", ""))
            cat = (
                "soundness_fix"
                if key in merged and merged[key].get("category") == "soundness_fix"
                else "precision"
            )
            if raw_cat == "soundness_fix":
                cat = "soundness_fix"
            merged[key] = {"category": cat, "reason": str(entry.get("summary", ""))}
        legacy_read.append(LEGACY_LOG_CLASSIFICATION_LAYER)
    legacy_ignored = sorted(
        name for name in loaded if name not in generated and name not in legacy_read
    )

    if not generated:
        for table in FORK_PTESTS_CLASSIFICATION_TABLES:
            merged.update(table)
        return dict(sorted(merged.items())), {
            "format": "legacy",
            "legacy_layers": legacy_read,
            "legacy_layers_ignored": legacy_ignored,
            "generated_layers": [],
            "fork_table_keys_skipped": [],
            "fork_table_keys_unlisted": [],
        }

    unattributed: dict[str, dict[str, Any]] = {}
    steps = sorted(
        (data["tier1"]["step"], name)
        for name, data in generated.items()
        if data.get("tier1", {}).get("step") is not None
    )
    for _, name in steps:
        for key, e in sorted(generated[name]["classifications"].items()):
            entry: dict[str, Any] = {
                "category": "unattributed",
                "reason": str(e.get("reason", "")),
                "attribution": str(e["attribution"]),
                "impact": str(e.get("category", "")),
                "issues": list(e.get("issues", [])),
                "layer": name,
            }
            if e["attribution"] == "none":
                unattributed[key] = entry
            else:
                entry["category"] = (
                    "soundness_fix" if e.get("category") == "soundness" else "precision"
                )
                merged[key] = entry
    for key, entry in unattributed.items():
        if key not in merged:
            merged[key] = entry
    for key, v18_entry in V18_PTESTS_CLASSIFICATION.items():
        if key not in merged:
            merged[key] = dict(v18_entry)
    for key, up_entry in UPSTREAM_E0C3E9DE_PTESTS_CLASSIFICATION.items():
        if key not in merged:
            merged[key] = dict(up_entry)
    skipped = sorted(
        {key for table in FORK_PTESTS_CLASSIFICATION_TABLES for key in table}
    )
    return dict(sorted(merged.items())), {
        "format": "generated" if not legacy_read else "mixed",
        "legacy_layers": legacy_read,
        "legacy_layers_ignored": legacy_ignored,
        "generated_layers": [name for _, name in steps],
        "fork_table_keys_skipped": skipped,
        "fork_table_keys_unlisted": [key for key in skipped if key not in merged],
    }


VERIFIED_EVA_DUNE_PROJECT = """\
(lang dune 3.15)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                        ;;
;;  SPDX-License-Identifier LGPL-2.1                                      ;;
;;  Copyright (C) Frama-C-Verification contributors                       ;;
;;                                                                        ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(name frama-c-verified-eva)
(using dune_site 0.1)
"""

VERIFIED_EVA_CORES_DUNE = """\
; Extracted, Rocq-verified Eva domain cores bundled into the built-in
; verified_eva_domains plugin. Reuses Zarith_shim and Float_shim (+ C stubs)
; from frama-c.verified_cores so float_shim_stubs.c is linked once.

(library
 (name frama_c_verified_eva_cores)
 (public_name frama-c-verified-eva.cores)
 (flags :standard -open Frama_c_verified_cores -w -a)
 (libraries frama-c.verified_cores zarith))
"""

VERIFIED_EVA_SRC_DUNE = """\
; Built-in Frama-C plugin registering all 8 Rocq-verified Eva domains
; (verified-sign, verified-equality, verified-taint, verified-symbolic-locs,
; verified-octagon, verified-gauges, verified-bitwise, verified-multidim)
; directly in Frama-C without requiring -load-module.

(env
 (_ (flags :standard -w -9-40-41-42-44-45-70)))

(library
 (name verified_eva_domains)
 (optional)
 (public_name frama-c-verified-eva.core)
 (flags
  -open Frama_c_kernel
  -open Frama_c_verified_eva_cores
  -open Frama_c_verified_engine_cores
  :standard)
 (libraries
  frama-c.kernel
  frama-c-eva.core
  frama-c-callgraph.core
  frama-c-verified-eva.cores
  frama-c.verified_engine_cores
  unix
  zarith))

(plugin
 (optional)
 (name verified_eva_domains)
 (libraries frama-c-verified-eva.core)
 (site (frama-c plugins)))
"""

VERIFIED_EVA_INIT_ML = """\
(* Forces linking and registration of all 8 verified Eva domain adapters
   when the built-in verified_eva_domains plugin is loaded by Frama-C. *)

let () =
  ignore Verified_sign.registered;
  ignore Verified_equality.registered;
  ignore Verified_taint.registered;
  ignore Verified_symbolic_locs.registered;
  ignore Verified_octagon.registered;
  ignore Verified_gauges.registered;
  ignore Verified_bitwise.registered;
  ignore Verified_multidim.registered;
  ignore Verified_heuristics.registered;
  ignore Verified_termination.registered
"""


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def write_lf(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    normalized = content.replace("\r\n", "\n").replace("\r", "\n")
    path.write_bytes(normalized.encode("utf-8"))


def copy_lf(src: Path, dst: Path) -> None:
    dst.parent.mkdir(parents=True, exist_ok=True)
    data = src.read_bytes()
    try:
        text = data.decode("utf-8")
    except UnicodeDecodeError:
        dst.write_bytes(data)
        return
    normalized = text.replace("\r\n", "\n").replace("\r", "\n")
    dst.write_bytes(normalized.encode("utf-8"))


def copy_tree_lf(src: Path, dst: Path) -> None:
    if dst.exists():
        shutil.rmtree(dst)
    dst.mkdir(parents=True, exist_ok=True)
    for item in sorted(src.rglob("*")):
        rel = item.relative_to(src)
        target = dst / rel
        if item.is_dir():
            target.mkdir(parents=True, exist_ok=True)
        else:
            copy_lf(item, target)


def git_rev_parse(repo: Path, ref: str = "HEAD") -> str:
    proc = subprocess.run(
        ["git", "-C", str(repo), "rev-parse", ref],
        capture_output=True,
        text=True,
        check=True,
    )
    return proc.stdout.strip()


def extract_patch_files(patch_path: Path) -> list[str]:
    text = patch_path.read_text(encoding="utf-8")
    files = set(re.findall(r"^diff --git a/(\S+) b/\S+$", text, flags=re.MULTILINE))
    if not files:
        files = {
            m
            for m in re.findall(r"^\+\+\+ b/(\S+)$", text, flags=re.MULTILINE)
            if m != "/dev/null"
        }
    return sorted(files)


def apply_taint_overlay(taint_ml: Path, overlay_patch: Path) -> None:
    """Apply the 9-line verified-taint-overlay.patch cleanly to verified_taint.ml."""
    patch_text = overlay_patch.read_text(encoding="utf-8").replace("\r\n", "\n")
    tmp_patch = taint_ml.parent / ".tmp_taint_overlay.patch"
    tmp_patch.write_bytes(patch_text.encode("utf-8"))
    try:
        subprocess.run(
            [
                "git",
                "apply",
                "--directory",
                str(taint_ml.parent.relative_to(FORK_ROOT)).replace("\\", "/"),
                str(tmp_patch),
            ],
            cwd=FORK_ROOT,
            check=True,
            capture_output=True,
            text=True,
        )
    except subprocess.CalledProcessError as exc:
        raise RuntimeError(
            f"Failed to apply verified-taint-overlay.patch: {exc.stdout}\n{exc.stderr}"
        ) from exc
    finally:
        if tmp_patch.exists():
            tmp_patch.unlink()
    # Re-normalize to LF after git apply on Windows.
    copy_lf(taint_ml, taint_ml)


LIB_DUNE = "src/lib/dune"


def patch_label(patch_path: Path) -> str:
    """The patch's path below dropin-integration/, as reports name it."""
    parts = patch_path.parts
    if "dropin-integration" in parts:
        start = len(parts) - parts[::-1].index("dropin-integration")
        return "/".join(parts[start:])
    return patch_path.name


def apply_patch_list(
    patches: list[Path],
    root: Path = FORK_ROOT,
    failures: dict[str, str] | None = None,
) -> None:
    """Apply each layer patch, in order, to the tree at root.

    With failures=None (a sync), a patch that does not apply stops the run.
    With a dict (a rebuild), each patch is applied one file at a time: a file
    the patch does not apply to is recorded in failures with the reason, and
    later patches skip it, so that every such file is reported on its own.
    """
    for p in patches:
        text = p.read_text(encoding="utf-8").replace("\r\n", "\n")
        tmp = root / f".tmp_{p.name}"
        tmp.write_bytes(text.encode("utf-8"))
        try:
            if failures is None:
                subprocess.run(
                    ["git", "-C", str(root), "apply", "--check", str(tmp)], check=True
                )
                subprocess.run(["git", "-C", str(root), "apply", str(tmp)], check=True)
                print(f"[sync] applied {p.name}")
                continue
            for rel in extract_patch_files(p):
                if rel in failures:
                    continue
                proc = subprocess.run(
                    ["git", "-C", str(root), "apply", f"--include={rel}", str(tmp)],
                    capture_output=True,
                    text=True,
                    check=False,
                )
                if proc.returncode != 0:
                    reason = next(
                        (ln.strip() for ln in proc.stderr.splitlines() if ln.strip()),
                        "git apply failed",
                    )
                    failures[rel] = f"{patch_label(p)}: {reason}"
        finally:
            if tmp.exists():
                tmp.unlink()


def lib_dune_failure(failures: dict[str, str] | None, reason: str) -> None:
    """A src/lib/dune wiring edit cannot be made: stop a sync, record a rebuild."""
    if failures is None:
        raise RuntimeError(reason)
    failures.setdefault(LIB_DUNE, reason)


def apply_hptmap_kernel_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "hptmap_kernel_patch" / "patches"
    dune_file = root / "src" / "lib" / "dune"
    dune_txt = dune_file.read_text(encoding="utf-8")
    if "frama-c.verified_hptmap_kernel" not in dune_txt:
        needle = "frama-c.fc_internal_z)"
        if needle not in dune_txt:
            lib_dune_failure(
                failures, "unexpected src/lib/dune libraries stanza for hptmap_kernel"
            )
        else:
            write_lf(
                dune_file,
                dune_txt.replace(needle, "frama-c.verified_hptmap_kernel " + needle, 1),
            )
            if failures is None:
                print("[sync] wired frama-c.verified_hptmap_kernel into src/lib/dune")
    apply_patch_list([di / "hptmap_kernel.patch"], root, failures)


def apply_v6_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "v6_patch" / "patches"
    dune_file = root / "src" / "lib" / "dune"
    dune_txt = dune_file.read_text(encoding="utf-8")
    if "frama-c.verified_v6_cores" not in dune_txt:
        matches = list(
            re.finditer(r"\(re_export frama-c\.verified_[^\n)]+\)", dune_txt)
        )
        if not matches:
            lib_dune_failure(
                failures, "cannot locate verified core re_export form in src/lib/dune"
            )
        else:
            pos = matches[-1].end()
            write_lf(
                dune_file,
                dune_txt[:pos]
                + " (re_export frama-c.verified_v6_cores)"
                + dune_txt[pos:],
            )
            if failures is None:
                print(
                    "[sync] wired (re_export frama-c.verified_v6_cores) into src/lib/dune"
                )
    apply_patch_list(
        [di / f"{sub}.patch" for sub in V6_SUBPATCHES if sub != "lib_reexport"],
        root,
        failures,
    )


def apply_eva_ext_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "eva_ext_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in EVA_EXT_SUBPATCHES], root, failures
    )


def apply_eva_core_v7_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "eva_core_v7_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in EVA_CORE_V7_SUBPATCHES], root, failures
    )


def apply_v8_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di_wp = ver_root / "dropin-integration" / "wp_full_v8_patch" / "patches"
    di_cil = ver_root / "dropin-integration" / "cil_acsl_full_v8_patch" / "patches"
    apply_patch_list(
        [di_wp / f"{sub}.patch" for sub in WP_FULL_V8_SUBPATCHES]
        + [di_cil / f"{sub}.patch" for sub in CIL_ACSL_FULL_V8_SUBPATCHES],
        root,
        failures,
    )


def apply_v9_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di_wp = ver_root / "dropin-integration" / "wp_gap_v9_patch" / "patches"
    di_eva = ver_root / "dropin-integration" / "eva_gap_v9_patch" / "patches"
    apply_patch_list(
        [di_wp / f"{sub}.patch" for sub in WP_GAP_V9_SUBPATCHES], root, failures
    )
    dune_file = root / "src" / "lib" / "dune"
    dune_txt = dune_file.read_text(encoding="utf-8")
    if "frama-c.verified_eva_gap_cores" not in dune_txt:
        matches = list(
            re.finditer(r"\(re_export frama-c\.verified_[^\n)]+\)", dune_txt)
        )
        if not matches:
            lib_dune_failure(
                failures, "cannot locate verified core re_export form in src/lib/dune"
            )
        else:
            pos = matches[-1].end()
            write_lf(
                dune_file,
                dune_txt[:pos]
                + " (re_export frama-c.verified_eva_gap_cores)"
                + dune_txt[pos:],
            )
            if failures is None:
                print(
                    "[sync] wired (re_export frama-c.verified_eva_gap_cores) into src/lib/dune"
                )
    apply_patch_list(
        [
            di_eva / f"{sub}.patch"
            for sub in EVA_GAP_V9_SUBPATCHES
            if sub != "lib_reexport"
        ],
        root,
        failures,
    )


def apply_v10_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "eva_tail_v10_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in EVA_TAIL_V10_SUBPATCHES], root, failures
    )


def apply_v10b_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "glue_v10_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in GLUE_V10_SUBPATCHES], root, failures
    )


def apply_v11_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "kernel_v11_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in KERNEL_V11_SUBPATCHES], root, failures
    )


def apply_v12_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "wp_rte_ks_v12_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in WP_RTE_KS_V12_SUBPATCHES], root, failures
    )


def apply_v13_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "s1_abstract_interp_v13_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in S1_ABSTRACT_INTERP_V13_SUBPATCHES],
        root,
        failures,
    )


def apply_v14_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "s2_eva_domains_v14_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in S2_EVA_DOMAINS_V14_SUBPATCHES],
        root,
        failures,
    )


def apply_v15_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "s3_kernel_non_eva_v15_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in S3_KERNEL_NON_EVA_V15_SUBPATCHES],
        root,
        failures,
    )


def apply_v16_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "s4_eva_ext_gap_v16_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in S4_EVA_EXT_GAP_V16_SUBPATCHES],
        root,
        failures,
    )


def apply_v17_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "tcb_class_b_v17_patch" / "patches"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in TCB_CLASS_B_V17_SUBPATCHES],
        root,
        failures,
    )


def apply_v18_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "pipeline_compat_v18_patch"
    apply_patch_list(
        [di / f"{sub}.patch" for sub in PIPELINE_COMPAT_V18_SUBPATCHES],
        root,
        failures,
    )


def apply_v19_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "class_a_wave1_v19_patch"
    apply_patch_list(
        [di / sub / f"{sub}.patch" for sub in CLASS_A_WAVE1_V19_SUBPATCHES],
        root,
        failures,
    )


def apply_v20_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "class_a_wave2_v20_patch"
    apply_patch_list(
        [di / sub / f"{sub}.patch" for sub in CLASS_A_WAVE2_V20_SUBPATCHES],
        root,
        failures,
    )


def apply_v21_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "class_a_wave3_v21_patch"
    apply_patch_list(
        [di / sub / f"{sub}.patch" for sub in CLASS_A_WAVE3_V21_SUBPATCHES],
        root,
        failures,
    )


def apply_v22_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "class_a_wave4_v22_patch"
    apply_patch_list(
        [di / sub / f"{sub}.patch" for sub in CLASS_A_WAVE4_V22_SUBPATCHES],
        root,
        failures,
    )


def apply_v23_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    di = ver_root / "dropin-integration" / "w2_ptr_staged_v23_patch"
    apply_patch_list(
        [di / sub / f"{sub}.patch" for sub in W2_PTR_STAGED_V23_SUBPATCHES],
        root,
        failures,
    )


def apply_upstream_patches(
    ver_root: Path, root: Path = FORK_ROOT, failures: dict[str, str] | None = None
) -> None:
    """Apply every layer patch and src/lib/dune wiring edit, in layer order.

    Layers that patch the same file do so in this order; the rebuild in
    rebuild_patched_files relies on it.
    """
    di = ver_root / "dropin-integration"
    patches = [
        di / "kernel_patch" / "verified-kernel.patch",
        di / "engine_patch" / "verified-engine.patch",
        di / "non_eva_patch" / "verified-non-eva.patch",
        *(di / "v4_patch" / "patches" / f"{sub}.patch" for sub in V4_SUBPATCHES),
        *(di / "v5_patch" / "patches" / f"{sub}.patch" for sub in V5_SUBPATCHES),
    ]
    apply_patch_list(patches, root, failures)
    apply_hptmap_kernel_patches(ver_root, root, failures)
    apply_v6_patches(ver_root, root, failures)
    apply_eva_ext_patches(ver_root, root, failures)
    apply_eva_core_v7_patches(ver_root, root, failures)
    apply_v8_patches(ver_root, root, failures)
    apply_v9_patches(ver_root, root, failures)
    apply_v10_patches(ver_root, root, failures)
    apply_v10b_patches(ver_root, root, failures)
    apply_v11_patches(ver_root, root, failures)
    apply_v12_patches(ver_root, root, failures)
    apply_v13_patches(ver_root, root, failures)
    apply_v14_patches(ver_root, root, failures)
    apply_v15_patches(ver_root, root, failures)
    apply_v16_patches(ver_root, root, failures)
    apply_v17_patches(ver_root, root, failures)
    apply_v18_patches(ver_root, root, failures)
    apply_v19_patches(ver_root, root, failures)
    apply_v20_patches(ver_root, root, failures)
    apply_v21_patches(ver_root, root, failures)
    apply_v22_patches(ver_root, root, failures)
    apply_v23_patches(ver_root, root, failures)


def patched_files_by_layer(di: Path) -> dict[str, list[str]]:
    """The upstream files each layer patches, keyed by layer, in layer order."""
    patched_by_layer: dict[str, list[str]] = {
        "kernel": extract_patch_files(di / "kernel_patch" / "verified-kernel.patch"),
        "engine": extract_patch_files(di / "engine_patch" / "verified-engine.patch"),
        "non_eva": extract_patch_files(di / "non_eva_patch" / "verified-non-eva.patch"),
    }
    for sub in V4_SUBPATCHES:
        patched_by_layer[f"v4_{sub}"] = extract_patch_files(
            di / "v4_patch" / "patches" / f"{sub}.patch"
        )
    for sub in V5_SUBPATCHES:
        patched_by_layer[f"v5_{sub}"] = extract_patch_files(
            di / "v5_patch" / "patches" / f"{sub}.patch"
        )
    patched_by_layer["hptmap_kernel"] = sorted(
        set(
            extract_patch_files(
                di / "hptmap_kernel_patch" / "patches" / "hptmap_kernel.patch"
            )
            + [LIB_DUNE]
        )
    )
    for sub in V6_SUBPATCHES:
        patched_by_layer[f"v6_{sub}"] = extract_patch_files(
            di / "v6_patch" / "patches" / f"{sub}.patch"
        )
    for sub in EVA_EXT_SUBPATCHES:
        patched_by_layer[f"eva_ext_{sub}"] = extract_patch_files(
            di / "eva_ext_patch" / "patches" / f"{sub}.patch"
        )
    for sub in EVA_CORE_V7_SUBPATCHES:
        patched_by_layer[f"eva_v7_{sub}"] = extract_patch_files(
            di / "eva_core_v7_patch" / "patches" / f"{sub}.patch"
        )
    for sub in WP_FULL_V8_SUBPATCHES:
        patched_by_layer[f"v8a_{sub}"] = extract_patch_files(
            di / "wp_full_v8_patch" / "patches" / f"{sub}.patch"
        )
    for sub in CIL_ACSL_FULL_V8_SUBPATCHES:
        patched_by_layer[f"v8b_{sub}"] = extract_patch_files(
            di / "cil_acsl_full_v8_patch" / "patches" / f"{sub}.patch"
        )
    for sub in WP_GAP_V9_SUBPATCHES:
        patched_by_layer[f"v9a_{sub}"] = extract_patch_files(
            di / "wp_gap_v9_patch" / "patches" / f"{sub}.patch"
        )
    for sub in EVA_GAP_V9_SUBPATCHES:
        patched_by_layer[f"v9b_{sub}"] = extract_patch_files(
            di / "eva_gap_v9_patch" / "patches" / f"{sub}.patch"
        )
    for sub in EVA_TAIL_V10_SUBPATCHES:
        patched_by_layer[f"v10_{sub}"] = extract_patch_files(
            di / "eva_tail_v10_patch" / "patches" / f"{sub}.patch"
        )
    for sub in GLUE_V10_SUBPATCHES:
        patched_by_layer[f"v10b_{sub}"] = extract_patch_files(
            di / "glue_v10_patch" / "patches" / f"{sub}.patch"
        )
    for sub in KERNEL_V11_SUBPATCHES:
        patched_by_layer[f"v11_{sub}"] = extract_patch_files(
            di / "kernel_v11_patch" / "patches" / f"{sub}.patch"
        )
    for sub in WP_RTE_KS_V12_SUBPATCHES:
        patched_by_layer[f"v12_{sub}"] = extract_patch_files(
            di / "wp_rte_ks_v12_patch" / "patches" / f"{sub}.patch"
        )
    for sub in S1_ABSTRACT_INTERP_V13_SUBPATCHES:
        patched_by_layer[f"v13_{sub}"] = extract_patch_files(
            di / "s1_abstract_interp_v13_patch" / "patches" / f"{sub}.patch"
        )
    for sub in S2_EVA_DOMAINS_V14_SUBPATCHES:
        patched_by_layer[f"v14_{sub}"] = extract_patch_files(
            di / "s2_eva_domains_v14_patch" / "patches" / f"{sub}.patch"
        )
    for sub in S3_KERNEL_NON_EVA_V15_SUBPATCHES:
        patched_by_layer[f"v15_{sub}"] = extract_patch_files(
            di / "s3_kernel_non_eva_v15_patch" / "patches" / f"{sub}.patch"
        )
    for sub in S4_EVA_EXT_GAP_V16_SUBPATCHES:
        patched_by_layer[f"v16_{sub}"] = extract_patch_files(
            di / "s4_eva_ext_gap_v16_patch" / "patches" / f"{sub}.patch"
        )
    for sub in TCB_CLASS_B_V17_SUBPATCHES:
        patched_by_layer[f"v17_{sub}"] = extract_patch_files(
            di / "tcb_class_b_v17_patch" / "patches" / f"{sub}.patch"
        )
    for sub in PIPELINE_COMPAT_V18_SUBPATCHES:
        patched_by_layer[f"v18_{sub}"] = extract_patch_files(
            di / "pipeline_compat_v18_patch" / f"{sub}.patch"
        )
    for sub in CLASS_A_WAVE1_V19_SUBPATCHES:
        patched_by_layer[f"v19_{sub}"] = extract_patch_files(
            di / "class_a_wave1_v19_patch" / sub / f"{sub}.patch"
        )
    for sub in CLASS_A_WAVE2_V20_SUBPATCHES:
        patched_by_layer[f"v20_{sub}"] = extract_patch_files(
            di / "class_a_wave2_v20_patch" / sub / f"{sub}.patch"
        )
    for sub in CLASS_A_WAVE3_V21_SUBPATCHES:
        patched_by_layer[f"v21_{sub}"] = extract_patch_files(
            di / "class_a_wave3_v21_patch" / sub / f"{sub}.patch"
        )
    for sub in CLASS_A_WAVE4_V22_SUBPATCHES:
        patched_by_layer[f"v22_{sub}"] = extract_patch_files(
            di / "class_a_wave4_v22_patch" / sub / f"{sub}.patch"
        )
    for sub in W2_PTR_STAGED_V23_SUBPATCHES:
        patched_by_layer[f"v23_{sub}"] = extract_patch_files(
            di / "w2_ptr_staged_v23_patch" / sub / f"{sub}.patch"
        )
    return patched_by_layer


def read_blobs(repo: Path, commit: str, paths: list[str]) -> dict[str, bytes]:
    """The content of each path at commit; a path absent there is left out."""
    request = "".join(f"{commit}:{rel}\n" for rel in paths).encode("utf-8")
    out = subprocess.run(
        ["git", "-C", str(repo), "cat-file", "--batch"],
        input=request,
        capture_output=True,
        check=True,
    ).stdout
    blobs: dict[str, bytes] = {}
    pos = 0
    for rel in paths:
        eol = out.index(b"\n", pos)
        header = out[pos:eol].split()
        pos = eol + 1
        if header[-1] == b"missing":
            continue
        size = int(header[2])
        if header[1] == b"blob":
            blobs[rel] = out[pos : pos + size]
        pos += size + 1
    return blobs


def rebuild_patched_files(
    ver_root: Path, base: str, paths: list[str]
) -> tuple[dict[str, bytes], dict[str, str]]:
    """Rebuild each patched upstream file in a scratch tree.

    Each path starts as its upstream_base_commit version (absent when the
    base has none), with LF line endings, then every layer patch and
    src/lib/dune wiring edit under ver_root is applied in apply_upstream_patches
    order. Returns the rebuilt content of each path, and the reason for each
    path a layer patch or wiring edit does not apply to.
    """
    failures: dict[str, str] = {}
    rebuilt: dict[str, bytes] = {}
    with tempfile.TemporaryDirectory(
        prefix="patched-rebuild-", ignore_cleanup_errors=True
    ) as tmp:
        root = Path(tmp)
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(
            ["git", "-C", str(root), "config", "core.autocrlf", "false"], check=True
        )
        for rel, data in read_blobs(FORK_ROOT, base, paths).items():
            dst = root / rel
            dst.parent.mkdir(parents=True, exist_ok=True)
            dst.write_bytes(data.replace(b"\r\n", b"\n"))
        apply_upstream_patches(ver_root, root, failures)
        for rel in paths:
            if rel in failures:
                continue
            f = root / rel
            if f.is_file():
                rebuilt[rel] = f.read_bytes().replace(b"\r\n", b"\n")
            else:
                failures[rel] = (
                    "absent from the upstream base and created by no layer patch"
                )
    return rebuilt, failures


def patched_file_problems(
    rebuilt: dict[str, bytes],
    not_applied: dict[str, str],
    base: str,
    patched_by_layer: dict[str, list[str]],
) -> list[str]:
    """One line per patched upstream file of the fork that is not its rebuild.

    The fork file is compared byte for byte, with no line-ending conversion.
    """
    layers: dict[str, list[str]] = {}
    for layer, files in patched_by_layer.items():
        for rel in files:
            layers.setdefault(rel, []).append(layer)
    problems: list[str] = []
    for rel in sorted(set(rebuilt) | set(not_applied)):
        via = ", ".join(layers.get(rel, []))
        if rel in not_applied:
            problems.append(
                f"{rel}: a layer patch does not apply to upstream base {base[:10]} "
                f"({not_applied[rel]}; layers: {via})"
            )
            continue
        fork_file = FORK_ROOT / rel
        if not fork_file.is_file():
            problems.append(f"{rel}: missing from the fork (layers: {via})")
        elif fork_file.read_bytes() != rebuilt[rel]:
            problems.append(
                f"{rel}: differs from upstream base {base[:10]} with its layer "
                f"patches applied (layers: {via})"
            )
    return problems


def materialize_patches(ver_root: Path, ref: str, dest: Path) -> str:
    """Write the dropin-integration/**/*.patch files of ver_root at ref under dest.

    Returns the full commit id of ref.
    """
    commit = git_rev_parse(ver_root, f"{ref}^{{commit}}")
    archive = subprocess.run(
        [
            "git",
            "-C",
            str(ver_root),
            "archive",
            "--format=tar",
            commit,
            "dropin-integration",
        ],
        capture_output=True,
        check=True,
    ).stdout
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        members = [
            m for m in tar.getmembers() if m.isfile() and m.name.endswith(".patch")
        ]
        tar.extractall(dest, members=members, filter="data")
    return commit


def check_patched_files(ver_root: Path, ref: str | None) -> int:
    """Compare every patched upstream file of the fork with its rebuild.

    The layer patches are read from the Frama-C-Verification commit ref
    (default: the manifest's source_commit, the commit the fork was synced
    from), not from the checkout, so the result does not depend on what the
    checkout has on disk. Nothing in the fork is written.
    """
    manifest = json.loads(
        (FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json").read_text(encoding="utf-8")
    )
    base = manifest["upstream_base_commit"]
    source_ref: str = ref or manifest["source_commit"]
    with tempfile.TemporaryDirectory(
        prefix="layer-patches-", ignore_cleanup_errors=True
    ) as tmp:
        patches_root = Path(tmp)
        commit = materialize_patches(ver_root, source_ref, patches_root)
        patched_by_layer = patched_files_by_layer(patches_root / "dropin-integration")
        paths = sorted({f for files in patched_by_layer.values() for f in files})
        rebuilt, not_applied = rebuild_patched_files(patches_root, base, paths)
    problems = patched_file_problems(rebuilt, not_applied, base, patched_by_layer)
    print(
        f"[check] layer patches of Frama-C-Verification {commit[:10]} on upstream base "
        f"{base[:10]}: {len(paths)} patched upstream files, {len(rebuilt)} rebuilt, "
        f"{len(not_applied)} not applied"
    )
    if problems:
        print(
            f"FAIL: {len(problems)} patched upstream file(s) are not their layer patches "
            f"applied to upstream base {base[:10]}:",
            file=sys.stderr,
        )
        for line in problems:
            print(f"  - {line}", file=sys.stderr)
        return 1
    print(f"OK: every patched upstream file equals its rebuild ({len(rebuilt)} files)")
    return 0


def apply_v4_patches(ver_root: Path) -> None:
    di = ver_root / "dropin-integration"
    patches = [di / "v4_patch" / "patches" / f"{sub}.patch" for sub in V4_SUBPATCHES]
    apply_patch_list(patches)


def apply_v5_patches(ver_root: Path) -> None:
    di = ver_root / "dropin-integration"
    patches = [di / "v5_patch" / "patches" / f"{sub}.patch" for sub in V5_SUBPATCHES]
    apply_patch_list(patches)


def apply_v6_stack_patches(ver_root: Path) -> None:
    apply_hptmap_kernel_patches(ver_root)
    apply_v6_patches(ver_root)
    apply_eva_ext_patches(ver_root)


def rel_posix(path: Path) -> str:
    return path.relative_to(FORK_ROOT).as_posix()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--verification-repo",
        type=Path,
        default=FORK_ROOT.parent / "Frama-C-Verification",
        help="Path to local Frama-C-Verification checkout.",
    )
    parser.add_argument(
        "--apply-patches",
        action="store_true",
        help="Also apply all v3 + v4 + v5 upstream wiring patches onto a clean upstream base.",
    )
    parser.add_argument(
        "--apply-v4-patches",
        action="store_true",
        help="Apply only the 5 v4_patch sub-patches onto an already v3-patched fork.",
    )
    parser.add_argument(
        "--apply-v5-patches",
        action="store_true",
        help="Apply only the 5 v5_patch sub-patches onto an already v4-patched fork.",
    )
    parser.add_argument(
        "--apply-v6-stack-patches",
        action="store_true",
        help="Apply hptmap_kernel_patch, v6_patch, and eva_ext_patch onto an already v5-patched fork.",
    )
    parser.add_argument(
        "--apply-v7-patches",
        action="store_true",
        help="Apply only the 6 eva_core_v7_patch sub-patches onto an already v6+eva_ext-patched fork.",
    )
    parser.add_argument(
        "--apply-v8-patches",
        action="store_true",
        help="Apply the 7 Drop-In v8a (wp_full_v8_patch) + v8b (cil_acsl_full_v8_patch) sub-patches onto an already v7-patched fork.",
    )
    parser.add_argument(
        "--apply-v9-patches",
        action="store_true",
        help="Apply the 11 Drop-In v9a (wp_gap_v9_patch) + v9b (eva_gap_v9_patch) sub-patches onto an already v8-patched fork.",
    )
    parser.add_argument(
        "--apply-v10-patches",
        action="store_true",
        help="Apply the 5 Drop-In v10 (eva_tail_v10_patch) sub-patches onto an already v9-patched fork.",
    )
    parser.add_argument(
        "--apply-v10b-patches",
        action="store_true",
        help="Apply the 8 Drop-In v10b (glue_v10_patch) sub-patches onto an already v10-patched fork.",
    )
    parser.add_argument(
        "--apply-v11-patches",
        action="store_true",
        help="Apply the 5 Drop-In v11 (kernel_v11_patch) Track 2 sub-patches onto an already v10b-patched fork.",
    )
    parser.add_argument(
        "--apply-v12-patches",
        action="store_true",
        help="Apply the 5 Drop-In v12 (wp_rte_ks_v12_patch) Layer 17 sub-patches onto an already v11-patched fork.",
    )
    parser.add_argument(
        "--apply-v13-patches",
        action="store_true",
        help="Apply the 5 Drop-In v13 (s1_abstract_interp_v13_patch) Layer 18 sub-patches onto an already v12-patched fork.",
    )
    parser.add_argument(
        "--apply-v14-patches",
        action="store_true",
        help="Apply the 2 Drop-In v14 (s2_eva_domains_v14_patch) Layer 19 sub-patches onto an already v13-patched fork.",
    )
    parser.add_argument(
        "--apply-v15-patches",
        action="store_true",
        help="Apply the 5 Drop-In v15 (s3_kernel_non_eva_v15_patch) Layer 20 sub-patches onto an already v14-patched fork.",
    )
    parser.add_argument(
        "--apply-v16-patches",
        action="store_true",
        help="Apply the 4 Drop-In v16 (s4_eva_ext_gap_v16_patch) Layer 21 sub-patches onto an already v15-patched fork.",
    )
    parser.add_argument(
        "--apply-v17-patches",
        action="store_true",
        help="Apply the 3 Drop-In v17 (tcb_class_b_v17_patch) Layer 22 sub-patches onto an already v16-patched fork.",
    )
    parser.add_argument(
        "--apply-v18-patches",
        action="store_true",
        help="Apply the 4 Drop-In v18 (pipeline_compat_v18_patch) Layer 23 sub-patches onto an already v17-patched fork.",
    )
    parser.add_argument(
        "--apply-v19-patches",
        action="store_true",
        help="Apply the 3 Drop-In v19 (class_a_wave1_v19_patch) Layer 24 sub-patches onto an already v18-patched fork.",
    )
    parser.add_argument(
        "--apply-v20-patches",
        action="store_true",
        help="Apply the 3 Drop-In v20 (class_a_wave2_v20_patch) Layer 25 sub-patches onto an already v19-patched fork.",
    )
    parser.add_argument(
        "--apply-v21-patches",
        action="store_true",
        help="Apply the 4 Drop-In v21 (class_a_wave3_v21_patch) Layer 26 sub-patches onto an already v20-patched fork.",
    )
    parser.add_argument(
        "--apply-v22-patches",
        action="store_true",
        help="Apply the 3 Drop-In v22 (class_a_wave4_v22_patch) Layer 27 sub-patches onto an already v21-patched fork.",
    )
    parser.add_argument(
        "--apply-v23-patches",
        action="store_true",
        help="Apply the 3 Drop-In v23 (w2_ptr_staged_v23_patch) Layer 28 sub-patches onto an already v22-patched fork.",
    )
    parser.add_argument(
        "--check-patched-files",
        action="store_true",
        help=(
            "Sync nothing: rebuild every patched upstream file from upstream_base_commit "
            "and the layer patches, compare it with the fork's file, and fail on each "
            "file that differs or that a layer patch does not apply to."
        ),
    )
    parser.add_argument(
        "--verification-ref",
        default=None,
        help=(
            "With --check-patched-files: the Frama-C-Verification commit to read the "
            "layer patches from (default: the manifest's source_commit)."
        ),
    )
    args = parser.parse_args()

    ver_root = args.verification_repo.resolve()
    if args.check_patched_files:
        return check_patched_files(ver_root, args.verification_ref)
    if args.verification_ref is not None:
        parser.error("--verification-ref only applies with --check-patched-files")
    di = ver_root / "dropin-integration"
    if not di.is_dir():
        print(f"ERROR: dropin-integration not found under {ver_root}", file=sys.stderr)
        return 2

    if args.apply_patches:
        apply_upstream_patches(ver_root)
    elif args.apply_v4_patches:
        apply_v4_patches(ver_root)
    elif args.apply_v5_patches:
        apply_v5_patches(ver_root)
    elif args.apply_v6_stack_patches:
        apply_v6_stack_patches(ver_root)
    elif args.apply_v7_patches:
        apply_eva_core_v7_patches(ver_root)
    elif args.apply_v8_patches:
        apply_v8_patches(ver_root)
    elif args.apply_v9_patches:
        apply_v9_patches(ver_root)
    elif args.apply_v10_patches:
        apply_v10_patches(ver_root)
    elif args.apply_v10b_patches:
        apply_v10b_patches(ver_root)
    elif args.apply_v11_patches:
        apply_v11_patches(ver_root)
    elif args.apply_v12_patches:
        apply_v12_patches(ver_root)
    elif args.apply_v13_patches:
        apply_v13_patches(ver_root)
    elif args.apply_v14_patches:
        apply_v14_patches(ver_root)
    elif args.apply_v15_patches:
        apply_v15_patches(ver_root)
    elif args.apply_v16_patches:
        apply_v16_patches(ver_root)
    elif args.apply_v17_patches:
        apply_v17_patches(ver_root)
    elif args.apply_v18_patches:
        apply_v18_patches(ver_root)
    elif args.apply_v19_patches:
        apply_v19_patches(ver_root)
    elif args.apply_v20_patches:
        apply_v20_patches(ver_root)
    elif args.apply_v21_patches:
        apply_v21_patches(ver_root)
    elif args.apply_v22_patches:
        apply_v22_patches(ver_root)
    elif args.apply_v23_patches:
        apply_v23_patches(ver_root)

    manifest_files: list[dict[str, Any]] = []
    manifest_cores: list[dict[str, Any]] = []

    def sync_core_group(
        cores: list[tuple[str, str, str]],
        dst_dir: Path,
        library: str,
        layer: str,
    ) -> None:
        dst_dir.mkdir(parents=True, exist_ok=True)
        for stage, mod, core_name in cores:
            entry_files: list[str] = []
            for ext in (".ml", ".mli"):
                src = ver_root / stage / "rocq" / "extracted" / f"{mod}{ext}"
                dst = dst_dir / f"{mod}{ext}"
                copy_lf(src, dst)
                rp = rel_posix(dst)
                entry_files.append(rp)
                manifest_files.append(
                    {
                        "path": rp,
                        "source": f"{stage}/rocq/extracted/{mod}{ext}",
                        "kind": "extracted_core",
                        "layer": layer,
                        "stage": stage,
                        "core": core_name,
                        "sha256": sha256_file(dst),
                    }
                )
            manifest_cores.append(
                {
                    "core": core_name,
                    "stage": stage,
                    "module": mod,
                    "layer": layer,
                    "library": library,
                    "files": entry_files,
                }
            )

    def sync_shim(src_rel: str, dst: Path, layer: str) -> None:
        src = ver_root / src_rel
        copy_lf(src, dst)
        manifest_files.append(
            {
                "path": rel_posix(dst),
                "source": src_rel,
                "kind": "audited_shim",
                "layer": layer,
                "sha256": sha256_file(dst),
            }
        )

    # 1. Kernel layer (src/verified_cores)
    k_dst = FORK_ROOT / "src" / "verified_cores"
    sync_core_group(KERNEL_CORES, k_dst, "frama-c.verified_cores", "kernel")
    sync_shim("fval-verified/rocq/zarith_shim.ml", k_dst / "zarith_shim.ml", "kernel")
    sync_shim("fval-verified/rocq/float_shim.ml", k_dst / "float_shim.ml", "kernel")
    sync_shim(
        "fval-verified/rocq/float_shim_stubs.c", k_dst / "float_shim_stubs.c", "kernel"
    )
    copy_lf(di / "kernel_patch" / "verified_cores.dune", k_dst / "dune")

    # 2. Engine layer (src/verified_engine_cores)
    e_dst = FORK_ROOT / "src" / "verified_engine_cores"
    sync_core_group(ENGINE_CORES, e_dst, "frama-c.verified_engine_cores", "engine")
    sync_shim("taint-verified/rocq/zarith_shim.ml", e_dst / "zarith_shim.ml", "engine")
    copy_lf(di / "engine_patch" / "verified_engine_cores.dune", e_dst / "dune")

    # 3. Non-Eva layer (src/verified_non_eva_cores)
    n_dst = FORK_ROOT / "src" / "verified_non_eva_cores"
    sync_core_group(NON_EVA_CORES, n_dst, "frama-c.verified_non_eva_cores", "non_eva")
    sync_shim("fval-verified/rocq/zarith_shim.ml", n_dst / "zarith_shim.ml", "non_eva")
    copy_lf(di / "non_eva_patch" / "verified_non_eva_cores.dune", n_dst / "dune")

    # 3b. Unified v4 subsystem layer (src/verified_v4_cores)
    v4_dst = FORK_ROOT / "src" / "verified_v4_cores"
    sync_core_group(V4_CORES, v4_dst, "frama-c.verified_v4_cores", "v4")
    sync_shim("fval-verified/rocq/zarith_shim.ml", v4_dst / "zarith_shim.ml", "v4")
    copy_lf(di / "v4_patch" / "verified_v4_cores.dune", v4_dst / "dune")

    # 3c. Unified v5 subsystem layer (src/verified_v5_cores)
    v5_dst = FORK_ROOT / "src" / "verified_v5_cores"
    sync_core_group(V5_CORES, v5_dst, "frama-c.verified_v5_cores", "v5")
    sync_shim("eacsl-verified/rocq/zarith_shim.ml", v5_dst / "zarith_shim.ml", "v5")
    copy_lf(di / "v5_patch" / "verified_v5_cores.dune", v5_dst / "dune")

    # 3d. Kernel-wide Hptmap_core layer (src/lib/utils/verified_hptmap_kernel)
    hk_dst = FORK_ROOT / "src" / "lib" / "utils" / "verified_hptmap_kernel"
    sync_core_group(
        HPTMAP_KERNEL_CORES, hk_dst, "frama-c.verified_hptmap_kernel", "hptmap_kernel"
    )
    sync_shim(
        "hptmap-verified/rocq/zarith_shim.ml",
        hk_dst / "zarith_shim.ml",
        "hptmap_kernel",
    )
    copy_lf(di / "hptmap_kernel_patch" / "verified_hptmap_kernel.dune", hk_dst / "dune")

    # 3e. Unified v6 subsystem layer (src/verified_v6_cores)
    v6_dst = FORK_ROOT / "src" / "verified_v6_cores"
    sync_core_group(V6_CORES, v6_dst, "frama-c.verified_v6_cores", "v6")
    sync_shim("fval-verified/rocq/zarith_shim.ml", v6_dst / "zarith_shim.ml", "v6")
    copy_lf(di / "v6_patch" / "verified_v6_cores.dune", v6_dst / "dune")

    # 3f. Standalone Eva cores layer (src/verified_eva_ext_cores)
    ee_dst = FORK_ROOT / "src" / "verified_eva_ext_cores"
    sync_core_group(EVA_EXT_CORES, ee_dst, "frama-c.verified_eva_ext_cores", "eva_ext")
    sync_shim("fval-verified/rocq/zarith_shim.ml", ee_dst / "zarith_shim.ml", "eva_ext")
    sync_shim("fval-verified/rocq/float_shim.ml", ee_dst / "float_shim.ml", "eva_ext")
    copy_lf(di / "eva_ext_patch" / "verified_eva_ext_cores.dune", ee_dst / "dune")

    # 3g. Final 8 standalone Eva cores layer (src/verified_eva_v7_cores)
    v7_dst = FORK_ROOT / "src" / "verified_eva_v7_cores"
    sync_core_group(
        EVA_CORE_V7_CORES, v7_dst, "frama-c.verified_eva_v7_cores", "eva_v7"
    )
    sync_shim("fval-verified/rocq/zarith_shim.ml", v7_dst / "zarith_shim.ml", "eva_v7")
    sync_shim("fval-verified/rocq/float_shim.ml", v7_dst / "float_shim.ml", "eva_v7")
    copy_lf(di / "eva_core_v7_patch" / "verified_eva_v7_cores.dune", v7_dst / "dune")

    # 3g2. Stage 49 WP Gap layer (src/verified_wp_gap_cores)
    wg_dst = FORK_ROOT / "src" / "verified_wp_gap_cores"
    sync_core_group(
        WP_GAP_V9_CORES, wg_dst, "frama-c.verified_wp_gap_cores", "wp_gap_v9"
    )
    sync_shim(
        "fval-verified/rocq/zarith_shim.ml", wg_dst / "zarith_shim.ml", "wp_gap_v9"
    )
    copy_lf(di / "wp_gap_v9_patch" / "verified_wp_gap_cores.dune", wg_dst / "dune")

    # 3g3. Stage 50 Eva Gap layer (src/verified_eva_gap_cores)
    eg_dst = FORK_ROOT / "src" / "verified_eva_gap_cores"
    sync_core_group(
        EVA_GAP_V9_CORES, eg_dst, "frama-c.verified_eva_gap_cores", "eva_gap_v9"
    )
    sync_shim(
        "fval-verified/rocq/zarith_shim.ml", eg_dst / "zarith_shim.ml", "eva_gap_v9"
    )
    copy_lf(di / "eva_gap_v9_patch" / "verified_eva_gap_cores.dune", eg_dst / "dune")

    # 3g4. Drop-In v10 Native Eva Tail layer (src/verified_eva_v10_cores)
    v10_dst = FORK_ROOT / "src" / "verified_eva_v10_cores"
    sync_core_group(
        EVA_TAIL_V10_CORES,
        v10_dst,
        "frama-c.verified_eva_v10_cores",
        "eva_tail_v10",
    )
    sync_shim(
        "fval-verified/rocq/zarith_shim.ml",
        v10_dst / "zarith_shim.ml",
        "eva_tail_v10",
    )
    copy_lf(
        di / "eva_tail_v10_patch" / "verified_eva_v10_cores.dune",
        v10_dst / "dune",
    )

    # 3h. fc-certc v2 (CIL <-> CompCert 3.18 Clight validator & toolchain)
    fc_dst = FORK_ROOT / "verified" / "fc_certc"
    fc_dst.mkdir(parents=True, exist_ok=True)
    for src_rel, dst_name, kind in FC_CERTC_FILES:
        src = ver_root / src_rel
        dst = fc_dst / dst_name
        copy_lf(src, dst)
        entry: dict[str, Any] = {
            "path": rel_posix(dst),
            "source": src_rel,
            "kind": kind,
            "layer": "fc_certc",
            "sha256": sha256_file(dst),
        }
        if kind == "extracted_core":
            entry["stage"] = "cil-clight-bridge"
            entry["core"] = "CilClightBridge_core"
        manifest_files.append(entry)

    # 4. Built-in Verified Eva Domains plugin (plugins/verified_eva_domains)
    p_root = FORK_ROOT / "plugins" / "verified_eva_domains"
    p_cores = p_root / "cores"
    p_src = p_root / "src"
    write_lf(p_root / "dune-project", VERIFIED_EVA_DUNE_PROJECT)
    write_lf(p_root / "frama-c-verified-eva.opam", "")
    sync_core_group(
        EVA_DOMAIN_CORES, p_cores, "frama-c-verified-eva.cores", "eva_domains"
    )
    write_lf(p_cores / "dune", VERIFIED_EVA_CORES_DUNE)

    p_src.mkdir(parents=True, exist_ok=True)
    for common_name in ("dropin_glue.ml", "dropin_bridge.ml"):
        common_src = di / "eva_plugins" / "common" / common_name
        common_dst = p_src / common_name
        copy_lf(common_src, common_dst)
        manifest_files.append(
            {
                "path": rel_posix(common_dst),
                "source": f"dropin-integration/eva_plugins/common/{common_name}",
                "kind": "adapter",
                "layer": "eva_domains",
                "sha256": sha256_file(common_dst),
            }
        )

    for adapter_dir, _domain_name in EVA_ADAPTERS:
        src = di / "eva_plugins" / adapter_dir / f"{adapter_dir}.ml"
        dst = p_src / f"{adapter_dir}.ml"
        copy_lf(src, dst)
        if adapter_dir == "verified_taint":
            apply_taint_overlay(
                dst, di / "engine_patch" / "verified-taint-overlay.patch"
            )
            apply_taint_overlay(
                dst,
                di
                / "s2_eva_domains_v14_patch"
                / "patches"
                / "verified_taint_overlay_v14.patch",
            )
        manifest_files.append(
            {
                "path": rel_posix(dst),
                "source": f"dropin-integration/eva_plugins/{adapter_dir}/{adapter_dir}.ml",
                "kind": "adapter",
                "layer": "eva_domains",
                "overlay_applied": adapter_dir == "verified_taint",
                "sha256": sha256_file(dst),
            }
        )

    for heuristics_name in (
        "cil_features.ml",
        "heuristic_model.ml",
        "verified_heuristics.ml",
    ):
        h_src = di / "eva_plugins" / "verified_heuristics" / heuristics_name
        h_dst = p_src / heuristics_name
        copy_lf(h_src, h_dst)
        manifest_files.append(
            {
                "path": rel_posix(h_dst),
                "source": f"dropin-integration/eva_plugins/verified_heuristics/{heuristics_name}",
                "kind": "adapter",
                "layer": "eva_domains",
                "sha256": sha256_file(h_dst),
            }
        )

    term_src = di / "eva_plugins" / "verified_termination" / "verified_termination.ml"
    term_dst = p_src / "verified_termination.ml"
    copy_lf(term_src, term_dst)
    manifest_files.append(
        {
            "path": rel_posix(term_dst),
            "source": "dropin-integration/eva_plugins/verified_termination/verified_termination.ml",
            "kind": "adapter",
            "layer": "eva_domains",
            "sha256": sha256_file(term_dst),
        }
    )

    init_dst = p_src / "verified_eva_domains_init.ml"
    write_lf(init_dst, VERIFIED_EVA_INIT_ML)
    write_lf(p_src / "dune", VERIFIED_EVA_SRC_DUNE)

    # 5. Self-contained regression test suites under verified/tests/
    tests_dst = FORK_ROOT / "verified" / "tests"
    copy_tree_lf(di / "kernel_patch" / "reproducers", tests_dst / "kernel")
    copy_tree_lf(di / "reproducers", tests_dst / "eva_domains")
    copy_lf(
        di / "eva_plugins" / "verified_termination" / "wp_variant_smoke.c",
        tests_dst / "verified_termination" / "wp_variant_smoke.c",
    )
    copy_tree_lf(di / "engine_patch" / "reproducers", tests_dst / "engine")
    copy_tree_lf(di / "non_eva_patch" / "reproducers", tests_dst / "non_eva")
    copy_tree_lf(di / "v4_patch" / "reproducers", tests_dst / "v4")
    copy_tree_lf(di / "v5_patch" / "reproducers", tests_dst / "v5")
    copy_tree_lf(
        di / "hptmap_kernel_patch" / "reproducers", tests_dst / "hptmap_kernel"
    )
    copy_tree_lf(di / "v6_patch" / "reproducers", tests_dst / "v6")
    copy_tree_lf(
        ver_root / "kernel-stdlib-aux-verified" / "diff" / "live",
        tests_dst / "v6" / "kernel-stdlib-aux-verified" / "diff" / "live",
    )
    copy_tree_lf(
        di / "eva_ext_patch" / "reproducers",
        tests_dst / "eva_ext" / "dropin-integration" / "eva_ext_patch" / "reproducers",
    )
    copy_lf(
        di / "eva_ext_patch" / "eva_ext_report.py",
        tests_dst / "eva_ext" / "eva_ext_report.py",
    )
    copy_tree_lf(
        di / "eva_core_v7_patch" / "reproducers",
        tests_dst
        / "eva_core_v7"
        / "dropin-integration"
        / "eva_core_v7_patch"
        / "reproducers",
    )
    copy_lf(
        di / "eva_core_v7_patch" / "eva_core_v7_report.py",
        tests_dst / "eva_core_v7" / "eva_core_v7_report.py",
    )
    copy_tree_lf(
        di / "wp_full_v8_patch" / "reproducers",
        tests_dst
        / "wp_full_v8"
        / "dropin-integration"
        / "wp_full_v8_patch"
        / "reproducers",
    )
    copy_lf(
        di / "wp_full_v8_patch" / "wp_full_v8_report.py",
        tests_dst / "wp_full_v8" / "wp_full_v8_report.py",
    )
    copy_tree_lf(
        di / "cil_acsl_full_v8_patch" / "reproducers",
        tests_dst
        / "cil_acsl_full_v8"
        / "dropin-integration"
        / "cil_acsl_full_v8_patch"
        / "reproducers",
    )
    copy_lf(
        di / "cil_acsl_full_v8_patch" / "cil_acsl_full_v8_report.py",
        tests_dst / "cil_acsl_full_v8" / "cil_acsl_full_v8_report.py",
    )
    copy_tree_lf(
        di / "wp_gap_v9_patch" / "reproducers",
        tests_dst
        / "wp_gap_v9"
        / "dropin-integration"
        / "wp_gap_v9_patch"
        / "reproducers",
    )
    copy_lf(
        di / "wp_gap_v9_patch" / "wp_gap_v9_report.py",
        tests_dst / "wp_gap_v9" / "wp_gap_v9_report.py",
    )
    copy_tree_lf(
        di / "eva_gap_v9_patch" / "reproducers",
        tests_dst
        / "eva_gap_v9"
        / "dropin-integration"
        / "eva_gap_v9_patch"
        / "reproducers",
    )
    copy_lf(
        di / "eva_gap_v9_patch" / "eva_gap_v9_report.py",
        tests_dst / "eva_gap_v9" / "eva_gap_v9_report.py",
    )
    copy_tree_lf(
        di / "eva_tail_v10_patch" / "reproducers",
        tests_dst
        / "eva_tail_v10"
        / "dropin-integration"
        / "eva_tail_v10_patch"
        / "reproducers",
    )
    copy_lf(
        di / "eva_tail_v10_patch" / "eva_tail_v10_report.py",
        tests_dst / "eva_tail_v10" / "eva_tail_v10_report.py",
    )
    copy_tree_lf(
        di / "glue_v10_patch" / "reproducers",
        tests_dst
        / "glue_v10"
        / "dropin-integration"
        / "glue_v10_patch"
        / "reproducers",
    )
    copy_lf(
        di / "glue_v10_patch" / "glue_v10_report.py",
        tests_dst / "glue_v10" / "glue_v10_report.py",
    )
    copy_tree_lf(
        di / "kernel_v11_patch" / "reproducers",
        tests_dst / "kernel_v11" / "reproducers",
    )
    copy_lf(
        di / "kernel_v11_patch" / "kernel_v11_report.py",
        tests_dst / "kernel_v11" / "kernel_v11_report.py",
    )
    copy_tree_lf(
        di / "pipeline_compat_v18_patch" / "reproducers",
        tests_dst / "pipeline_compat_v18",
    )

    # Merge ptests classifications from all layers into verified/tests/ptests_classification.json:
    # attributed cases ("soundness_fix", "precision") and, from generated input, the cases whose
    # change no layer is credited with ("unattributed"); see merge_ptests_classifications.
    merged_cls, cls_info = merge_ptests_classifications(di)
    write_lf(
        tests_dst / "ptests_classification.json",
        json.dumps(merged_cls, indent=2) + "\n",
    )
    cls_buckets: dict[str, int] = {}
    for entry in merged_cls.values():
        cls_buckets[entry["category"]] = cls_buckets.get(entry["category"], 0) + 1
    print(
        f"[sync] ptests classification ({cls_info['format']} input): "
        + ", ".join(f"{n} {c}" for c, n in sorted(cls_buckets.items()))
    )
    if cls_info["legacy_layers_ignored"]:
        print(
            "[sync] legacy ptests classification files not read: "
            + ", ".join(cls_info["legacy_layers_ignored"])
        )
    if cls_info["fork_table_keys_skipped"]:
        print(
            f"[sync] {len(cls_info['fork_table_keys_skipped'])} entries of the fork's own "
            "classification tables not applied to generated input; "
            f"{len(cls_info['fork_table_keys_unlisted'])} of them in no generated file"
            + "".join(
                f"\n[sync]   {key}" for key in cls_info["fork_table_keys_unlisted"]
            )
        )

    # 6. Record exact patched upstream file inventory from all layers, and the
    #    SHA-256 of each patched file rebuilt from the upstream base and the
    #    layer patches (audit_manifest.py checks the fork against it).
    patched_by_layer = patched_files_by_layer(di)
    unique_patched = sorted({f for files in patched_by_layer.values() for f in files})
    upstream_base = git_rev_parse(FORK_ROOT, "master")
    rebuilt, not_applied = rebuild_patched_files(
        ver_root, upstream_base, unique_patched
    )

    manifest: dict[str, Any] = {
        "schema_version": 1,
        "dropin_version": "v23",
        "source_repo": "https://github.com/Harvester57/Frama-C-verification",
        "source_commit": git_rev_parse(ver_root, "HEAD"),
        "upstream_repo": "https://git.frama-c.com/pub/frama-c.git",
        "upstream_base_commit": upstream_base,
        "core_count": len({c["core"] for c in manifest_cores}),
        "builtin_eva_domains": [d for _, d in EVA_ADAPTERS],
        "patched_upstream_files": patched_by_layer,
        "patched_upstream_file_count": len(unique_patched),
        "patched_upstream_sha256": {
            rel: hashlib.sha256(data).hexdigest()
            for rel, data in sorted(rebuilt.items())
        },
        "patched_upstream_not_applied": dict(sorted(not_applied.items())),
        "cores": manifest_cores,
        "files": sorted(manifest_files, key=lambda x: x["path"]),
    }

    manifest_path = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"
    write_lf(manifest_path, json.dumps(manifest, indent=2) + "\n")
    print(
        f"[sync] synced {manifest['core_count']} verified cores, "
        f"{len(manifest['builtin_eva_domains'])} built-in Eva domains, "
        f"{len(manifest['files'])} tracked files -> {rel_posix(manifest_path)}"
    )
    problems = patched_file_problems(
        rebuilt, not_applied, upstream_base, patched_by_layer
    )
    if problems:
        print(
            f"FAIL: {len(problems)} patched upstream file(s) are not their layer patches "
            f"applied to upstream base {upstream_base[:10]}:",
            file=sys.stderr,
        )
        for line in problems:
            print(f"  - {line}", file=sys.stderr)
        return 1
    print(
        f"[sync] {len(rebuilt)} patched upstream files equal their layer patches "
        f"applied to upstream base {upstream_base[:10]}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
