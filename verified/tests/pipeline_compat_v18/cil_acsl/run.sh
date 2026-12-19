#!/usr/bin/env bash
set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "${SCRIPT_DIR}"

WP_ARGS=(-wp-prover qed,alt-ergo -wp-timeout 8 -wp-cache none)

echo "=== Controls ==="
for c in ctl_56_float_cast_exact.c ctl_57_bool_cast_logic.c ctl_59_acsl_hex_octal_escapes.c; do
  echo "--- ${c} ---"
  frama-c -wp "${WP_ARGS[@]}" "${c}" -then -report
done

echo "=== Reproducers ==="
for r in 56_float_cast_exact.c 57_bool_cast_logic.c 59_acsl_hex_octal_escapes.c; do
  echo "--- ${r} ---"
  frama-c -wp "${WP_ARGS[@]}" "${r}" -then -report || true
done

echo "--- 59_acsl_oct_overflow.c ---"
frama-c -no-unicode 59_acsl_oct_overflow.c -print || true
