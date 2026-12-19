![Frama-C](share/frama-c.png?raw=true)

# Frama-C Verified Fork (`verified-main`)

<!-- BEGIN GENERATED: headline (python3 verified/scripts/render_readme.py) -->
A directly compilable fork of [Frama-C](https://frama-c.com) (`VERSION` `35~dev`, upstream base commit `861727a356`). It carries `52` OCaml modules that [Harvester57/Frama-C-verification](https://github.com/Harvester57/Frama-C-verification) extracts from Rocq, in `14` directories; the integration patches change `364` upstream files (OCaml sources for the most part, with build files and files of the C library). It adds `8` Eva domains that are selected by name (`-eva-domains verified-*`) next to the native ones, and bundles the `fc-certc` checker ([`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py)).

What the Rocq proofs state about each module, and which extracted functions Frama-C calls on live data, is reported by the [README of that repository](https://github.com/Harvester57/Frama-C-verification#readme) from its evidence ledger. This file restates neither. An earlier version of this file counted GitHub issues as eliminated by the fork; that count is withdrawn until the defect ledger of that repository computes it.
<!-- END GENERATED: headline -->

## Quick Start

### Run with Docker (Verified vs. Official Baseline)

CI builds and publishes matching containers on the same OCaml `5.5`, Why3, Alt-Ergo `2.6.4`, Z3, and CVC5 base image ([`./verified/docker/Dockerfile`](./verified/docker/Dockerfile)):

- **Verified Frama-C:** `ghcr.io/harvester57/frama-c-verified-fork:latest` (also `:verified`, `:verified-<sha>`)
- **Official Frama-C baseline (`master`):** `ghcr.io/harvester57/frama-c-verified-fork:official` (also `:official-<sha>`)

```bash
# Run the verified fork on a local C project
docker run --rm -v "$PWD:/workspace" ghcr.io/harvester57/frama-c-verified-fork:latest \
  frama-c program.c -eva -eva-domains cvalue,verified-equality,verified-taint

# Run the matching official upstream Frama-C baseline side by side
docker run --rm -v "$PWD:/workspace" ghcr.io/harvester57/frama-c-verified-fork:official \
  frama-c program.c -eva -eva-domains cvalue,equality,taint
```

### Using Verified Features

- **Linked by default:** the patched kernel, Eva engine, WP/Qed/Region/Alias, CIL/Parser/ACSL, RTE, E-ACSL and plug-in files call the extracted modules without extra flags. Which of those calls run during a given analysis is not measured here.
- **Opt-in Eva domains:** loaded without `-load-module` and selected by name next to the native domains via `-eva-domains`:

```bash
frama-c -eva-domains help
frama-c program.c -eva -eva-domains cvalue,verified-sign,verified-equality,verified-symbolic-locs,verified-taint,verified-octagon,verified-gauges,verified-bitwise,verified-multidim
```

## What Is Linked

<!-- BEGIN GENERATED: wired (python3 verified/scripts/render_readme.py) -->
The extracted OCaml is imported read-only from Frama-C-Verification and checksummed in [`./verified/VERIFIED_MANIFEST.json`](./verified/VERIFIED_MANIFEST.json). The table lists the modules of each integration layer as the manifest records them; a module linked by two layers appears in both. It says where a module is linked, not how much of Frama-C's behaviour it decides.

| Layer | Modules | Cores |
| :--- | ---: | :--- |
| Kernel abstract-interpretation values (`src/kernel/services/abstract_interp/`) | `6` | `BuiltinsFloat_core`, `Cvalue_core`, `Fval_core`, `Ival_core`, `Model_core`, `Offsetmap_core` |
| `Hptmap` / `Hptset` (`src/lib/utils/`) | `1` | `Hptmap_core` |
| Eva engine hooks (taint, memexec, partitioning) | `1` | `Taint_core` |
| Opt-in Eva domains (`plugins/verified_eva_domains/`) | `8` | `BitwiseOffsm_core`, `Equality_core`, `GaugesTerm_core`, `Gauges_core`, `InoutSign_core`, `MultidimGlue_core`, `Octagons_core`, `SymbolicLocs_core` |
| Eva builtins, logic evaluation, traces, numerors, mthread | `8` | `BuiltinsMem_core`, `InitScoping_core`, `LogicEvalExt_core`, `LogicEval_core`, `Mthread_core`, `Numerors_core`, `Partitioning_core`, `Traces_core` |
| Eva infrastructure, glue, evaluation and transfer | `8` | `ApronGlue_core`, `DomainProduct_core`, `Engine_core`, `EvaGlue_core`, `EvaInfra_core`, `EvalTransfer_core`, `MemExec_core`, `SubdividedEval_core` |
| Eva gap layer | `1` | `EvaGap_core` |
| Eva tail layer | `2` | `BitwiseOffsm_core`, `InoutSign_core` |
| WP/Qed, E-ACSL, CIL, RTE, kernel specification | `7` | `AcslTyping_core`, `CilTransform_core`, `Cil_core`, `Rte_core`, `WpQed_core`, `WpRegionWhy3_core`, `WpVc_core` |
| Parser, WP back end, From/PDG/Slicing | `4` | `FromPdgSlicing_core`, `KernelSpec_core`, `Parser_core`, `WpBackend_core` |
| E-ACSL extensions, CIL transformations, specialized plug-ins | `3` | `EacslExt_core`, `Eacsl_core`, `SpecializedPlugins_core` |
| Kernel analyses, variadic, printer, `share/libc` | `1` | `KernelStdlibAux_core` |
| WP gap layer | `1` | `WpGap_core` |
| `fc-certc` checker (`verified/fc_certc/`) | `1` | `CilClightBridge_core` |
<!-- END GENERATED: wired -->

## Checks and What Stays Unverified

<!-- BEGIN GENERATED: verification (python3 verified/scripts/render_readme.py) -->
- **Manifest and hygiene audit** ([`./verified/scripts/audit_manifest.py`](./verified/scripts/audit_manifest.py)): checks the SHA-256 of the `142` files the manifest lists (`104` extracted, `17` shims, `14` adapters, `7` `fc-certc` files), scans the extracted OCaml for `Obj.magic`, `assert false`, physical equality and mutable references, and compares each of the `364` patched upstream files with the upstream base commit plus its layer patches, as [`./verified/scripts/sync_from_verification.py`](./verified/scripts/sync_from_verification.py) rebuilds it (`364` rebuilt; `0` with a layer patch that does not apply to that base).
- **Assessment** ([`./verified/scripts/run_fork_assessment.py`](./verified/scripts/run_fork_assessment.py)): runs the fork's own cases and `72` upstream `ptests` suites, and fails on a result that differs from upstream's oracle without being listed. `318` results are listed in [`./verified/tests/ptests_classification.json`](./verified/tests/ptests_classification.json), copied by the sync from the classification files that Frama-C-Verification generates from its ablation records. `249` have a change attributed to a layer or to an issue (`116` under `precision`, `133` under `soundness_fix`): `soundness_fix` holds the changes whose computed impact is `soundness`; `precision` holds every other attributed change; for most of them no impact is computed. `69` are listed under `unattributed`: their result changes when a layer is applied and neither a layer nor an issue is credited with the change ([`docs/TEST_ORACLE_ATTRIBUTION.md`](https://github.com/Harvester57/Frama-C-verification/blob/main/docs/TEST_ORACLE_ATTRIBUTION.md)); the assessment reports them and does not fail on them. No pass count is printed here because no assessment report is committed in this repository.
- **Not verified:** the patched upstream files, the adapters and shims counted above, the rest of Frama-C, and the external provers.
<!-- END GENERATED: verification -->

## Branching, Sync Workflow & CI

- **`master`:** Clean linear snapshots of official upstream `https://git.frama-c.com/pub/frama-c.git` (`master`), updated via [`./verified/scripts/sync_upstream_master.py`](./verified/scripts/sync_upstream_master.py).
- **`verified-main` (default):** Compilable verified fork. Never hand-edit extracted `*_core_rocq.ml(i)` files here; synchronize one-way from `Frama-C-Verification` instead:

```bash
python3 verified/scripts/sync_from_verification.py --verification-repo ../Frama-C-Verification
python3 verified/scripts/audit_manifest.py
```

- **GitHub Actions CI:**
  - [`./.github/workflows/verified-ci.yml`](./.github/workflows/verified-ci.yml): Runs on every push/PR to `verified-main` (manifest audit, OCaml `5.5` build, defect suites, the upstream `ptests` suites of the assessment, and `:official` / `:verified` GHCR image builds + smoke tests).
  - [`./.github/workflows/upstream-reassess.yml`](./.github/workflows/upstream-reassess.yml): Checks upstream Frama-C on a schedule, trial-merges new commits via [`./verified/scripts/reassess_upstream.py`](./verified/scripts/reassess_upstream.py), and opens or updates a single tracking issue if action is needed.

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

Other installation methods are available, see [INSTALL.md](./INSTALL.md).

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
  These [contribution guidelines](./CONTRIBUTING.md) detail how to submit
  issues or create merge requests.
