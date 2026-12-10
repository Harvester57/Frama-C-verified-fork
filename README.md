![Frama-C](share/frama-c.png?raw=true)

# Frama-C Verified Fork (`verified-main`)

This repository is a directly compilable fork of official [Frama-C](https://frama-c.com) (`35.0~~dev`, branched from clean upstream `master` at `e9c3c961da`) that integrates **48 Rocq-verified OCaml cores** (`14,582` proved statements, `0` `Admitted`, `0` custom axioms, bridged to CompCert `3.18`) from [Harvester57/Frama-C-verification](https://github.com/Harvester57/Frama-C-verification) (**Unified Drop-In Integration v10 — 100% of active standalone Frama-C cores wired live across 14 composable layers, all 24 `eva_ext` Section 3B structural glue fixes upgraded to direct Rocq calls, native Eva tail defects wired directly in `plugins/eva/src/`, and 432 distinct live GitHub issues + 2 `Cvalue_core` Eva forward/backward defects eliminated**), plus the bundled **`fc-certc` v2** CIL <-> CompCert `3.18` `Clight` translation validator ([`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py), `CilClightBridge_core`: `347` proved statements, Multi-TU linking, and `x86_64`/`aarch64`/`riscv64` support).

## Differences from Upstream Frama-C

All formal proofs and Rocq-to-OCaml extractions live in [Harvester57/Frama-C-verification](https://github.com/Harvester57/Frama-C-verification). This fork imports the extracted OCaml cores read-only (tracked by SHA-256 checksums in [VERIFIED_MANIFEST.json](./verified/VERIFIED_MANIFEST.json)), wires them directly into Frama-C's kernel (including `Hptmap`/`Hptset`, `src/lib/arithmetic/rational.ml`, `src/kernel/services/abstract_interp/`, `variadic/`, `analysis/`, `filecheck.ml`, `cil_printer.ml`, `cabs2cil.ml`, `cil.ml`, `unfold_loops.ml`, `inline.ml`, `logic_typing.ml`, and `share/libc/`), Eva engine/infra/apron/product/subdiv/memexec/builtins/logic-eval/partitioning/numerors/traces/mthread/inout/simple_memory/recursion/domain_mode/cvalue-fwd-bwd/offsm-bitwise, RTE, ACSL typing, CIL, parsing, KernelSpec/Report/Reduc, WP/Qed/VC/Region/Alias/Why3/WP-backend/WP-gap, From/PDG/Slicing/Sparecode/Impact/Scope, E-ACSL (OCaml + `segment`/`bittree` C runtimes), and ten specialized analysis/transformation plug-ins across **363 distinct upstream files**, ships **8 verified Eva domains** as a built-in Frama-C plug-in, and bundles **`fc-certc` v2** under [`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py).

| Layer | Fork location & Dune library | Verified Rocq cores | Upstream files patched | Live issues eliminated |
| :--- | :--- | :--- | ---: | :--- |
| **Kernel value & memory** | [`./src/verified_cores/`](./src/verified_cores/dune) (`frama-c.verified_cores`) | `Ival_core`, `Fval_core`, `BuiltinsFloat_core`, `Cvalue_core`, `Offsetmap_core`, `Model_core` | 13 (`src/kernel/`) | `#1`--`#8`, `#12`--`#17`, `#38`, `#106` (+ 7 kernel op/crash probes) |
| **Kernel `Hptmap`/`Hptset`** | [`./src/lib/utils/verified_hptmap_kernel/`](./src/lib/utils/verified_hptmap_kernel/dune) (`frama-c.verified_hptmap_kernel`) | `Hptmap_core` | 3 (`src/lib/utils/{hptmap,hptset}.ml`, `src/lib/dune`) | `#416`--`#419` (canonical Patricia trees, `O(1)` `compositional_bool`, `1.010x` Eva wall median) |
| **Eva engine taint hooks** | [`./src/verified_engine_cores/`](./src/verified_engine_cores/dune) (`frama-c.verified_engine_cores`) | `Taint_core` | 8 (`plugins/eva/src/`) | `#34` (Mem_exec ACSL taint bases), `#48` (tainted trace-partition merge) |
| **Standalone Eva cores (`eva_ext`)** | [`./src/verified_eva_ext_cores/`](./src/verified_eva_ext_cores/dune) (`frama-c.verified_eva_ext_cores`) | `BuiltinsMem_core`, `InitScoping_core`, `Partitioning_core`, `LogicEval_core`, `LogicEvalExt_core`, `Numerors_core`, `Traces_core`, `Mthread_core` | 46 across 7 sub-patches (`plugins/eva/src/`; 2 files layered cleanly over Engine) | Builtins `#49`--`#56`; Init/Scoping `#62`--`#67`; Partitioning `#68`--`#71`; Traces `#72`--`#81`; LogicEval(+Ext) `#82`--`#94`, `#123`--`#129`; Mthread `#95`--`#103`; Numerors `#130`--`#139` |
| **Drop-In v7 final Eva cores (`eva_core_v7`)** | [`./src/verified_eva_v7_cores/`](./src/verified_eva_v7_cores/dune) (`frama-c.verified_eva_v7_cores`) | `EvaInfra_core`, `ApronGlue_core`, `EvaGlue_core`, `MemExec_core`, `EvalTransfer_core`, `DomainProduct_core`, `SubdividedEval_core`, `Engine_core` | 37 across 6 sub-patches (`plugins/eva/src/`; 4 files layered cleanly over Engine / `eva_ext`) | EvaInfra `#140`--`#153`; ApronGlue `#118`--`#122`; EvaGlue `#216`--`#218` (+ native `#198`); EvalTransfer `#111`--`#113`; DomainProduct `#104`--`#105`; SubdividedEval `#42`; MemExec native `#32`--`#34`; Engine `Alarmset.combine` (`41/41` cases) |
| **Non-Eva v3 subsystems** | [`./src/verified_non_eva_cores/`](./src/verified_non_eva_cores/dune) (`frama-c.verified_non_eva_cores`) | `Rte_core`, `AcslTyping_core`, `Cil_core`, `CilTransform_core`, `WpQed_core`, `WpVc_core`, `WpRegionWhy3_core` | 23 (`src/lib/`, `src/kernel/`, `plugins/rte/`, `plugins/wp/`) | RTE `#192`--`#197`; ACSL `#236`--`#240`, `#298`; CIL `#199`--`#202`, `#210`, `#211`, `#243`--`#245`; WP/Qed/Why3 `#162` (`#164`), `#165`, `#221`, `#231`--`#233`, `#235`, `#282` |
| **Unified v4 subsystems** | [`./src/verified_v4_cores/`](./src/verified_v4_cores/dune) (`frama-c.verified_v4_cores`) | `Parser_core`, `KernelSpec_core`, `WpBackend_core`, `FromPdgSlicing_core` | 57 across 5 sub-patches (`src/lib/`, `src/kernel/`, `plugins/{report,reduc,wp,from,pdg,slicing,sparecode,impact,scope}/`; 5 files layered cleanly over Non-Eva v3) | Parsing `#331`--`#341`; KernelSpec/Report/Reduc `#212`--`#215`, `#222`--`#226`; Qed/WP backend `#299`--`#310`; From/PDG/Slicing/Sparecode/Impact/Scope `#311`--`#330` |
| **Unified v5 subsystems** | [`./src/verified_v5_cores/`](./src/verified_v5_cores/dune) (`frama-c.verified_v5_cores`) | `Eacsl_core`, `EacslExt_core`, `SpecializedPlugins_core` | 80 across 5 sub-patches (`src/lib/`, `plugins/e-acsl/{src,share}/`, `plugins/{aorai,instantiate,acsl-importer,inout,callgraph,loop_analysis,nonterm,volatile,security_slicing,constant_propagation}/`; 1 file layered cleanly over v4) | E-ACSL `#182`--`#191`; E-ACSL Ext `#254`--`#281` (OCaml + `segment`/`bittree` C runtimes); Aorai `#342`--`#350`; Instantiate `#351`--`#355`; ACSL-Importer `#356`--`#358`; Inout/Loop/Nonterm/Volatile/SecSlicing/ConstProp `#359`--`#377` |
| **Unified v6 subsystems** | [`./src/verified_v6_cores/`](./src/verified_v6_cores/dune) (`frama-c.verified_v6_cores`) | `KernelStdlibAux_core` | 48 across 5 sub-patches (`src/lib/dune`, `src/kernel/services/{ast_transformations/variadic,analysis,ast_queries/filecheck.ml,ast_printing/cil_printer.ml}`, `share/libc/`) | Variadic `#410`--`#415`; Kernel analyses `#390`--`#395`; AST printing `#400`, `#402`, `#404`, `#406`, `#408`, `#409`; `share/libc/` `#378`--`#389`, `#396`--`#399`, `#401`, `#403`, `#405`, `#407` |
| **Drop-In v8a full WP/Qed/Region/Alias (`wp_full_v8`)** | Reuses [`./src/verified_non_eva_cores/`](./src/verified_non_eva_cores/dune) (`frama-c.verified_non_eva_cores`) | `WpQed_core`, `WpVc_core`, `WpRegionWhy3_core` | 38 across 4 sub-patches (`src/lib/qed/`, `plugins/{wp,region,alias}/`; 6 files layered cleanly over Non-Eva v3 / v4) | WpQed `#154`--`#161`, `#163`, `#166`--`#179`; WpVc `#219`--`#220`, `#227`--`#230`, `#234`; WpRegion/MemVal/Alias `#283`--`#297`; plus newly uncovered `#420` (`MemRegion.frame`) and `#421` (`cfgWP.assign`/`init`) (`45/45` cases + controls) |
| **Drop-In v8b full CIL/CilTransform/ACSL (`cil_acsl_full_v8`)** | Reuses [`./src/verified_non_eva_cores/`](./src/verified_non_eva_cores/dune) (`frama-c.verified_non_eva_cores`) | `Cil_core`, `CilTransform_core`, `AcslTyping_core` | 7 across 3 sub-patches (`src/kernel/`; 3 files layered cleanly over Non-Eva v3) | Cil `#203`--`#209`; CilTransform `#246`--`#253`; AcslTyping `#241`--`#242` (`17/17` cases + controls + 4-way C99 oracle parity) |
| **Drop-In v9a Stage 49 WP Gap (`wp_gap_v9`)** | [`./src/verified_wp_gap_cores/`](./src/verified_wp_gap_cores/dune) (`frama-c.verified_wp_gap_cores`) | `WpGap_core` | 12 across 4 sub-patches (`plugins/wp/src/`; 3 files layered cleanly over Non-Eva v3 / v4 / v8a) | Stage 49 WP `#422`--`#429` plus `#288` default `Typed` root cause (`9/9` cases + controls) |
| **Drop-In v9b Stage 50 Eva Gap & Section 3B upgrades (`eva_gap_v9`)** | [`./src/verified_eva_gap_cores/`](./src/verified_eva_gap_cores/dune) (`frama-c.verified_eva_gap_cores`) | `EvaGap_core` | 29 across 7 sub-patches (`src/lib/dune`, `src/lib/arithmetic/`, `src/kernel/services/abstract_interp/`, `plugins/eva/{share/eva,src}/`; zero WP overlap) | Stage 50 Eva/kernel/Rational `#430`--`#439` (`10/10` cases + controls) + `24/24` `eva_ext` Section 3B structural glue upgrades (`24 -> 0` residual structural glue) |
| **Drop-In v10 Native Eva Tail (`eva_tail_v10`)** | [`./src/verified_eva_v10_cores/`](./src/verified_eva_v10_cores/dune) (`frama-c.verified_eva_v10_cores`) + [`./src/verified_cores/`](./src/verified_cores/dune) | `BuiltinsFloat_core`, `Cvalue_core`, `InoutSign_core`, `BitwiseOffsm_core` | 8 across 5 sub-patches (`plugins/eva/src/`; 2 files layered cleanly over Engine / v9b) | Builtins split/watch `#107`, `#110`; Inout `#114`--`#116`; Cvalue forward/backward `assume_pointer` & `backward_binop` float; native Bitwise Offsm `#35`--`#37`, `#39`--`#40` (`12/12` cases + controls + `1/1` CLI bitwise smoke) |
| **Built-in verified Eva domains** | [`./plugins/verified_eva_domains/`](./plugins/verified_eva_domains/src/dune) (`frama-c-verified-eva`) | `InoutSign_core` (`Hptmap_core` + `SignCexp`), `Equality_core` (`Hptmap_core` + `EqCexp`), `Taint_core` (`Hptmap_core` + `TaintCexp`, overlaid), `SymbolicLocs_core` (`Hptmap_core` + `SymLocsCexp`), `Octagons_core` (`Hptmap_core` + `OctCexp`), `Gauges_core` (`Hptmap_core` + `GaugesCexp`), `BitwiseOffsm_core` (`Hptmap_core` + `BitwiseCexp`), `MultidimGlue_core` (`Hptmap_core` + `MultidimGlueCexp`) | 0 (built-in plug-in) | Equality `#21`, `#22`, `#117`, `#181`, `#198`; SymbolicLocs `#57`--`#61`; Octagons `#9`, `#10`, `#32`; Gauges `#18`, `#19`; Bitwise `#41` (+ `Shiftlt`/`Ival.zero` verified in `BitwiseCexp`); Multidim `#24`--`#31` (+ 2 crashes); Taint `#33`, `#43`--`#47` |
| **Total** | **13 compilation units** (+ bundled `verified/fc_certc/`) | **48 unique Rocq cores** (`14,582` proved statements) + `CilClightBridge_core` (`347` statements) | **363 distinct files** | **432 distinct GitHub issues** (+ 2 `Cvalue_core` Eva forward/backward defects, + `Engine_core` `Alarmset.combine`, + 7 kernel probes, + 2 multidim crashes, `0` Section 3B structural glue remaining) |

### Using the Verified Capabilities

- **Kernel (including `Hptmap`/`Hptset`, variadic, kernel analyses, `cil_printer`, and `share/libc/`), Eva engine/builtins/logic-eval/partitioning/numerors/traces/mthread, RTE, ACSL typing, CIL, parsing, KernelSpec/Report/Reduc, WP/Why3/WP-backend, From/PDG/Slicing/Sparecode/Impact/Scope, E-ACSL, and the 10 specialized plug-ins** are active automatically on every `frama-c` invocation with no extra flags.
- **Built-in verified Eva domains** are auto-loaded by Frama-C (no `-load-module` required) alongside native domains, and can be selected directly via `-eva-domains`:

```bash
frama-c -eva-domains help
frama-c program.c -eva -eva-domains cvalue,verified-sign,verified-equality,verified-symbolic-locs,verified-taint,verified-octagon,verified-gauges,verified-bitwise,verified-multidim
```

### Ready-to-Use Docker Images (Official & Verified)

CI automatically builds, smoke-tests side by side, and publishes two matching ready-to-use containers (sharing the exact same OCaml `5.5`, Why3, Alt-Ergo `2.6.4`, Z3, and CVC5 base image via [`./verified/docker/Dockerfile`](./verified/docker/Dockerfile)) to GitHub Container Registry:

- **Verified Frama-C:** `ghcr.io/harvester57/frama-c-verified-fork:latest` (also tagged `:verified` and `:verified-<sha>`)
- **Official Frama-C baseline (`master`):** `ghcr.io/harvester57/frama-c-verified-fork:official` (also tagged `:official-<sha>`)

```bash
# Run the verified fork directly on a local C project
docker run --rm -v "$PWD:/workspace" ghcr.io/harvester57/frama-c-verified-fork:latest \
  frama-c program.c -eva -eva-domains cvalue,verified-equality,verified-taint

# Run the matching official upstream Frama-C baseline side by side
docker run --rm -v "$PWD:/workspace" ghcr.io/harvester57/frama-c-verified-fork:official \
  frama-c program.c -eva -eva-domains cvalue,equality,taint
```

### Verification Status and TCB Boundary

- **Self-contained assessment suite** ([`./verified/scripts/run_fork_assessment.py`](./verified/scripts/run_fork_assessment.py)):
  - Manifest & extraction hygiene audit ([`./verified/scripts/audit_manifest.py`](./verified/scripts/audit_manifest.py)): verifies SHA-256 checksums for all 136 tracked files and checks all 102 extracted OCaml files (`48` unique Frama-C wired cores + `CilClightBridge_core` in `verified/fc_certc/`) for zero `Obj.magic`, zero `assert false`, zero physical equality (`==`), zero mutable references, and LF line endings.
  - Built-in domain check: `8/8` verified Eva domains registered without `-load-module`.
  - Defect & control suites: `23/23` kernel probes, `3/3` Track 2 Eva cases, `90/90` Track 1 Eva domain cases, `32/32` engine taint-hook cases (native + `verified-taint`), `109/109` simultaneous 8-domain full-stack cases (`0` crashes), `36/36` non-Eva v3 RTE/ACSL/CIL/WP cases, `144/144` v4 Parser/KernelSpec/WpBackend/From-PDG-Slicing cases (`0` crashes), `165/165` v5 E-ACSL/E-ACSL-Ext/Specialized-Plugins cases (`0` crashes), `4/4` kernel `Hptmap_core` defects + `4/4` controls + `5/5` stress suites, `76/76` v6 `KernelStdlibAux_core` cases + `6/6` C99 printer round-trips + Eva/WP/E-ACSL libc sanity (`0` crashes), `67/67` `eva_ext` defects + `67/67` controls (`0` crashes), `41/41` Drop-In v7 defects + `41/41` controls (`0` crashes), `45/45` Drop-In v8a WP/Qed/VC/Region/Alias defects + `45/45` controls (`0` crashes), `17/17` Drop-In v8b CIL/CilTransform/ACSL defects + `17/17` controls + 4-way C99 oracle parity (`0` crashes), `9/9` Drop-In v9a Stage 49 `WpGap_core` defects + `9/9` controls (`0` crashes), `10/10` Drop-In v9b Stage 50 `EvaGap_core` defects + `10/10` controls + `24/24` dynamic Section 3B glue-upgrade probe (`0` crashes), and `12/12` Drop-In v10 native Eva tail defects + `12/12` controls + `1/1` CLI bitwise smoke (`0` crashes).
  - Upstream regression suites: all `3,313` cases across 73 upstream Eva (including `numerors`, `traces`, `mthread`), RTE, WP (`wp_acsl`, `wp_bts`, `wp_bytes`, `wp_eva`, `wp_gallery`, `wp_hoare`, `wp_manual`, `wp_plugin`, `wp_region`, `wp_store`, `wp_tip`, `wp_typed`, `wp_usage`), Region (`code`, `datamodels`, `guards`, `region`), Alias (`basic`, `fixed_bugs`, `offsets`, `real_world`), Report, PDG, Slicing, Sparecode, Impact, Scope, `tests/cil`, `tests/spec`, `tests/syntax`, `tests/libc`, `tests/saveload`, `tests/misc`, `tests/pretty_printing`, `tests/variadic/{declared,defined,erroneous,known}`, E-ACSL, Aorai, ACSL-Importer, Instantiate, Volatile, Loop Analysis, Callgraph, Constant Propagation, and Nonterm `ptests` suites (`3,040` byte-identical to upstream oracles, `221` classified soundness fixes, `52` classified precision diffs, `0` unexpected regressions; classifications in [`./verified/tests/ptests_classification.json`](./verified/tests/ptests_classification.json)).
- **Trusted Computing Base (TCB):** The 48 extracted OCaml cores (plus `CilClightBridge_core` in `verified/fc_certc/`) are machine-checked in Rocq `9.2` (`0` `Admitted`, `0` custom axioms). The 363 patched upstream wiring sites (including 12 E-ACSL C runtime files, 2 Mthread header/stub files, and 35 `share/libc/` files matching Rocq specifications, with `0` residual `eva_ext` Section 3B structural OCaml glue fixes), the 8 Eva domain OCaml adapters in [`./plugins/verified_eva_domains/src/`](./plugins/verified_eva_domains/src/dune), the 3 arithmetic/IEEE-754 rounding shims (`zarith_shim.ml`, `float_shim.ml`, `float_shim_stubs.c`), unpatched Frama-C code, and external SMT solvers remain in the unverified TCB.

### Branching Strategy, Sync Workflow, and Automated CI

- **`master`:** Kept strictly byte-identical to official upstream `https://git.frama-c.com/pub/frama-c.git` (`master`) as a clean linear sequence of upstream tree snapshots (starting from `e9c3c961da` so GitHub's 100 MB file-size limit is not tripped by CEA's 2014 301 MB historical E-ACSL blob). Update it anytime with [`./verified/scripts/sync_upstream_master.py`](./verified/scripts/sync_upstream_master.py).
- **`verified-main` (default branch):** The clean, compilable verified fork. New verified blocks are wired on short-lived feature branches (e.g., `wire/<subsystem>`) and merged into `verified-main` only after full build and assessment checks pass.
- **One-way sync from `Frama-C-Verification`:** Never hand-edit extracted `*_core_rocq.ml(i)` files in this fork. Update extracted cores, shims, adapters, regression suites, and [`./verified/VERIFIED_MANIFEST.json`](./verified/VERIFIED_MANIFEST.json) deterministically using [`./verified/scripts/sync_from_verification.py`](./verified/scripts/sync_from_verification.py):

```bash
python3 verified/scripts/sync_from_verification.py --verification-repo ../Frama-C-Verification
python3 verified/scripts/audit_manifest.py
```

- **Automated GitHub Actions CI:**
  - [`./.github/workflows/verified-ci.yml`](./.github/workflows/verified-ci.yml): Runs on every push/PR to `verified-main` (manifest/hygiene audit, full OCaml `5.5` build & install, all verified defect/control suites, all 73 upstream `ptests` suites, and clean Docker image builds + side-by-side smoke tests + GHCR publishing for both `:official` and `:verified`/`:latest`).
  - [`./.github/workflows/upstream-reassess.yml`](./.github/workflows/upstream-reassess.yml): Runs a fast 6-hourly check against both `origin/master` and live upstream Frama-C `master` (plus weekly forced re-assessment and manual `workflow_dispatch` on any upstream branch, tag, or commit). Whenever new upstream commits appear on either `origin/master` or live upstream Frama-C, it performs a trial merge via [`./verified/scripts/reassess_upstream.py`](./verified/scripts/reassess_upstream.py), reports any conflicts on our 363 patched files, builds and runs the full assessment suite on clean merges, and opens or updates a single deduplicated `upstream-reassess` GitHub issue if action is needed.

---

## Upstream Frama-C Overview

[Frama-C](https://frama-c.com) is a platform dedicated to the analysis of
source code written in C.

## A Collaborative Platform

Frama-C gathers several analysis techniques in a single collaborative
platform, consisting of a **kernel** providing a core set of features
(e.g., a normalized AST for C programs) plus a set of analyzers,
called **plug-ins**. Plug-ins can build upon results computed by other
plug-ins in the platform.

Thanks to this approach, Frama-C provides sophisticated tools, including:
- an analyzer based on abstract interpretation, aimed at verifying
  the absence of run-time errors (**Eva**);
- a program proof framework based on weakest precondition calculus (**WP**);
- a program slicer (**Slicing**);
- a tool for verification of temporal (LTL) properties (**Aoraï**);
- a runtime verification tool (**E-ACSL**);
- several tools for code base exploration and dependency analysis
  (**From**, **Impact**, **Metrics**, **Occurrence**, **Scope**, etc.).

These plug-ins share a common language and can exchange information via
**[ACSL](https://frama-c.com/acsl.html)** (*ANSI/ISO C Specification Language*)
properties. Plug-ins can also collaborate via their APIs.

## Installation

Installation packages for Linux and macOS are available on
[Frama-C's website](https://www.frama-c.com/html/get-frama-c.html).

Frama-C is developed mainly in Linux, often tested in macOS
(via Homebrew), and occasionally tested on Windows
(via the Windows Subsystem for Linux).

Other installation methods are available, see [INSTALL.md](INSTALL.md).

### Development branch

To install the development branch of Frama-C (updated nightly), one should use
[Opam](https://opam.ocaml.org/):

    opam pin add frama-c --dev-repo

This command will *pin* the development version of Frama-C and try to install it.
If installation fails due to missing external dependencies, try using
the same commands from the [Installation](#installation) section to get the
external dependencies and then install Frama-C.

### Distribution packages

Some Linux distributions have a `frama-c` package, kindly provided by
distribution packagers. Note that they may not correspond to the latest
Frama-C release.

## Usage

Frama-C can be run from the command-line, or via its graphical interface.

#### Simple usage

The recommended usage for simple files is one of the following lines:

    frama-c file.c -<plugin> [options]
    frama-c-gui file.c -<plugin> [options]

Where `-<plugin>` is one of the several Frama-C plug-ins,
e.g. `-eva`, or `-wp`, or `-metrics`, etc.
Plug-ins can also be run directly from the graphical interface.

To list all plug-ins, run:

    frama-c -plugins

Each plug-in has a help command
(`-<plugin>-help` or `-<plugin>-h`) that describes its own
options.

Finally, the list of options governing the behavior of Frama-C's kernel itself
is available through

    frama-c -kernel-help

#### Complex scenarios

For complex usage scenarios (several files and directories,
preprocessing directives, etc), we recommend the following two-step approach:

1. Parsing the input files and saving the result to a file;
2. Loading the parsing results and then running the analyses or the GUI.

Parsing complex C applications usually involves C preprocessor options
(e.g. GCC's `-D` and `-I`).
In Frama-C, they are passed via option `-cpp-extra-args`, as in this example:

    frama-c *.c -cpp-extra-args="-D<define> -I<include>" -save parsed.sav

The results can then be loaded into Frama-C for further analyses or for inspection
via the GUI:

    frama-c -load parsed.sav -<plugin> [options]
    frama-c-gui -load parsed.sav -<plugin> [options]

## Further reference

- Links to user and developer manuals, Frama-C archives,
  and plug-in manuals are available at <br> https://frama-c.com/html/get-frama-c.html

- The [Frama-C documentation page](https://frama-c.com/html/documentation.html)
  contains links to all manuals and plugins description, as well as tutorials,
  courses and more.

- [StackOverflow](https://stackoverflow.com/questions/tagged/frama-c) has several
  questions with the `frama-c` tag, which is monitored by several members of the
  Frama-C community.

- The [Frama-c-discuss mailing list](https://groupes.renater.fr/sympa/info/frama-c-discuss)
  is used for announcements and general discussions.

- The [Frama-C blog](https://frama-c.com/blog) has several posts about
  new developments of Frama-C, as well as general discussions about the C
  language, undefined behavior, floating-point computations, etc.

- The [Frama-C public repository](https://git.frama-c.com/pub/frama-c)
  contains a daily snapshot of the development version of Frama-C, as well as
  the [issues tracking system](https://git.frama-c.com/pub/frama-c/issues),
  for reporting bugs.
  These [contribution guidelines](CONTRIBUTING.md) detail how to submit
  issues or create merge requests.
