#!/usr/bin/env bash
# Builds the fc-certc OCaml toolchain artifacts offline inside framac-certc:local:
#   1. export_cil_sexp.cmxs    (audited Frama-C 35.0 CIL + property + Eva exporter plugin)
#   2. cil_clight_validator.exe (native executable wrapping Rocq-extracted CilClightBridge_core)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROCQ_DIR="${1:-${SCRIPT_DIR}/../rocq}"
OUT_DIR="${2:-${SCRIPT_DIR}/_bin}"

mkdir -p "${OUT_DIR}"
BUILD_TMP="$(mktemp -d /tmp/fc-certc-build.XXXXXX)"
trap 'rm -rf "${BUILD_TMP}"' EXIT

cp -f "${ROCQ_DIR}/zarith_shim.ml" "${BUILD_TMP}/"
cp -f "${ROCQ_DIR}/extracted/cil_clight_bridge_core_rocq.ml" "${BUILD_TMP}/"
cp -f "${ROCQ_DIR}/extracted/cil_clight_bridge_core_rocq.mli" "${BUILD_TMP}/"
cp -f "${SCRIPT_DIR}/export_cil_sexp.ml" "${BUILD_TMP}/"
cp -f "${SCRIPT_DIR}/parse_clight.ml" "${BUILD_TMP}/"
cp -f "${SCRIPT_DIR}/cil_clight_validator.ml" "${BUILD_TMP}/"

cd "${BUILD_TMP}"

echo "[build] Compiling export_cil_sexp.cmxs (Frama-C 35.0 plugin)..."
ocamlfind ocamlopt -package frama-c.kernel,frama-c-eva.core,zarith,yojson \
  -shared -o "${OUT_DIR}/export_cil_sexp.cmxs" export_cil_sexp.ml

echo "[build] Compiling cil_clight_validator.exe (Rocq-extracted CilClightBridge_core + parse_clight)..."
ocamlfind ocamlopt -package zarith -c zarith_shim.ml
ocamlfind ocamlopt -package zarith -w -a -c cil_clight_bridge_core_rocq.mli cil_clight_bridge_core_rocq.ml
ocamlfind ocamlopt -package zarith -c parse_clight.ml
ocamlfind ocamlopt -package zarith,yojson -linkpkg \
  zarith_shim.cmx cil_clight_bridge_core_rocq.cmx parse_clight.cmx \
  cil_clight_validator.ml -o "${OUT_DIR}/cil_clight_validator.exe"

echo "[build] Built ${OUT_DIR}/export_cil_sexp.cmxs and ${OUT_DIR}/cil_clight_validator.exe"
