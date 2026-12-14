#!/bin/bash
# Run one tax-shell script against the pinned calculator.
#
#   src/tax_shells/launch.sh <work_dir> <script.py> [arguments...]
#
# Sets the working directory and import path the calculator needs and keeps JAX
# on the CPU. Relative paths in the arguments are read from the repository root.
set -euo pipefail
REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
if [[ -n "${ECEC_PROJECT_DIR:-}" ]]; then REPO="${ECEC_PROJECT_DIR}"; fi
WORK="$(cd "$1" && pwd)"; SCRIPT="$2"; shift 2
PYTHON="$(awk -F"'" '/^  python:/ {print $2}' "${REPO}/config/tax_shells.yaml")"
unset LD_LIBRARY_PATH PYTHONHOME
export JAX_PLATFORMS=cpu PYTHONDONTWRITEBYTECODE=1
export ECEC_CALCULATOR="${WORK}/calculator"
export PYTHONPATH="${WORK}/calculator/src:${REPO}/src/tax_shells"
cd "${WORK}/calculator"
exec "${PYTHON}" "${REPO}/src/tax_shells/${SCRIPT}" "$@"
