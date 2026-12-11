![Frama-C](share/frama-c.png?raw=true)

# Frama-C Verified Fork (`verified-main`)

A directly compilable fork of official [Frama-C](https://frama-c.com) (`35.0~~dev`, branched from clean upstream `master` @ `e9c3c961da`) integrating **48 Rocq-verified OCaml cores** (`15,253` proved statements, `0` `Admitted`, `0` custom axioms, bridged to CompCert `3.18`) from [Harvester57/Frama-C-verification](https://github.com/Harvester57/Frama-C-verification).

It eliminates **438 confirmed live GitHub issues** (including `#441` `cfloat.mlw` `is_finite` guards, plus `bug_stale_status_after_tuning_revert` and `2` `Cvalue_core` forward/backward probe defects, expanding Track 2 `abstract_interp/` verified coverage from `72 -> 297` operations with `0` residual structural glue across `eva_ext_patch` and `non_eva_patch`) across Frama-C's kernel, Eva, WP, CIL/ACSL, RTE, E-ACSL, and analysis plug-ins with zero unexpected regressions across `73` upstream test suites, ships **8 built-in verified Eva domains**, and bundles the **`fc-certc` v4** CIL-to-CompCert `3.18` `Clight` translation validator ([`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py)).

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

- **Active by default:** All kernel, Eva engine, WP/Qed/Region/Alias, CIL/Parser/ACSL, RTE, E-ACSL, and plug-in verifications run automatically on every `frama-c` invocation with no extra flags.
- **Built-in verified Eva domains:** Auto-loaded without `-load-module` and selectable alongside native domains via `-eva-domains`:

```bash
frama-c -eva-domains help
frama-c program.c -eva -eva-domains cvalue,verified-sign,verified-equality,verified-symbolic-locs,verified-taint,verified-octagon,verified-gauges,verified-bitwise,verified-multidim
```

## What Is Verified

All formal proofs and Rocq-to-OCaml extractions live in [Harvester57/Frama-C-verification](https://github.com/Harvester57/Frama-C-verification). This fork imports the extracted OCaml cores read-only (checksummed in [`./verified/VERIFIED_MANIFEST.json`](./verified/VERIFIED_MANIFEST.json)) and wires them across **364 distinct upstream files**:

| Subsystem | Verified Scope | Cores |
| :--- | :--- | ---: |
| **Kernel & Data Structures** | `Hptmap`/`Hptset` Patricia trees, `Ival`/`Fval`/`Cvalue`/`Offsetmap`/`Model`, variadic, kernel analyses, AST printer, `share/libc` | `8` |
| **Eva Engine & Domains** | 8 built-in `Hptmap_core`-backed Eva domains ([`./plugins/verified_eva_domains/`](./plugins/verified_eva_domains/src/dune)) plus engine, builtins, partitioning, logic eval, traces, numerors, `mthread`, Apron glue | `25` |
| **WP, Qed, Region & Alias** | Qed simplifiers, Why3 theories/export, VC calculus & tacticals, `Typed`/`Region`/`Alias` memory models, CFG & `Sigma` lowering | `5` |
| **CIL, Parser, ACSL & RTE** | C/ACSL lexer & parser, CIL typing/lowering/unfolding/inlining, ACSL typechecking, RTE alarms, property status & `-report` | `6` |
| **E-ACSL** | Runtime assertion typing, translation, temporal/memory tracking, and `segment`/`bittree` C runtimes | `2` |
| **Slicing & Analysis Plug-ins** | `From`, `PDG`, `Slicing`, `Sparecode`, `Impact`, `Scope`, plus 10 specialized plug-ins (`Aorai`, `Instantiate`, `Inout`, `Loop`, `Nonterm`, `Volatile`, etc.) | `2` |
| **CompCert `3.18` Bridge (`fc-certc` v4)** | Verified CIL-to-`Clight` translation validator ([`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py), `662` statements, `84/84` `CertifiedEvaRelChecker`, Multi-TU, `x86_64`/`aarch64`/`riscv64`) | `1` (bundled) |

## Verification, Testing & TCB

- **Manifest & hygiene audit** ([`./verified/scripts/audit_manifest.py`](./verified/scripts/audit_manifest.py)): Verifies SHA-256 checksums for all `136` tracked files and enforces zero `Obj.magic`, `assert false`, physical equality (`==`), or mutable references across all `102` extracted OCaml files.
- **Automated assessment** ([`./verified/scripts/run_fork_assessment.py`](./verified/scripts/run_fork_assessment.py)): Checks all `8/8` built-in Eva domains, all live defect/control/stress suites (`0` crashes, `0` regressions), and `3,313` tests across `73` upstream `ptests` suites (`3,041` byte-identical, `218` soundness fixes, `54` precision diffs, `0` unexpected regressions; see [`./verified/tests/ptests_classification.json`](./verified/tests/ptests_classification.json)).
- **Trusted Computing Base (TCB):** All `48` extracted OCaml cores (plus `CilClightBridge_core`) are proved in Rocq `9.2` (`0` `Admitted`, `0` custom axioms). The `364` patched upstream wiring sites, `8` thin Eva domain adapters, `3` Zarith/IEEE-754 shims, unpatched Frama-C code, and external SMT solvers remain unverified.

## Branching, Sync Workflow & CI

- **`master`:** Clean linear snapshots of official upstream `https://git.frama-c.com/pub/frama-c.git` (`master`), updated via [`./verified/scripts/sync_upstream_master.py`](./verified/scripts/sync_upstream_master.py).
- **`verified-main` (default):** Compilable verified fork. Never hand-edit extracted `*_core_rocq.ml(i)` files here; synchronize one-way from `Frama-C-Verification` instead:

```bash
python3 verified/scripts/sync_from_verification.py --verification-repo ../Frama-C-Verification
python3 verified/scripts/audit_manifest.py
```

- **GitHub Actions CI:**
  - [`./.github/workflows/verified-ci.yml`](./.github/workflows/verified-ci.yml): Runs on every push/PR to `verified-main` (manifest audit, OCaml `5.5` build, defect suites, all `73` upstream `ptests` suites, and `:official` / `:verified` GHCR image builds + smoke tests).
  - [`./.github/workflows/upstream-reassess.yml`](./.github/workflows/upstream-reassess.yml): Checks upstream Frama-C every 6 hours, trial-merges new commits via [`./verified/scripts/reassess_upstream.py`](./verified/scripts/reassess_upstream.py), and opens or updates a single tracking issue if action is needed.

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
