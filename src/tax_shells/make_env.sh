#!/bin/bash
# Build Python env for pinned tax calculator, readable by whole group.
#
#   src/tax_shells/make_env.sh <env_dir>
#
# Installs exact package versions in uv.lock of calculator commit named in
# config/tax_shells.yaml, on Bouchet's Python module. Writes <env_dir>/python,
# a wrapper that restores module's library path (launch.sh clears
# LD_LIBRARY_PATH) -- point calculator.python in config/tax_shells.yaml at it.
# Run on login node (needs internet), a few minutes. Rerun after commit changes.
set -euo pipefail
ENV="$1"
REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
CFG="${REPO}/config/tax_shells.yaml"
CALC="$(awk -F"'" '/^  repo:/ {print $2}' "${CFG}")"
COMMIT="$(awk -F"'" '/^  commit:/ {print $2}' "${CFG}")"
PYMOD='Python/3.12.3-GCCcore-13.3.0'   # calculator needs Python 3.12

umask 002
mkdir -p "${ENV}/lock"
git -c "safe.directory=${CALC}" -C "${CALC}" archive "${COMMIT}" pyproject.toml uv.lock | tar -x -C "${ENV}/lock"
module load "${PYMOD}"
python -m venv "${ENV}/venv"
"${ENV}/venv/bin/pip" install -q uv
(cd "${ENV}/lock" && "${ENV}/venv/bin/uv" export --frozen --no-dev --no-hashes --no-emit-project -o requirements.txt)
"${ENV}/venv/bin/uv" pip install --python "${ENV}/venv/bin/python" -r "${ENV}/lock/requirements.txt"
printf '#!/bin/bash\nexport LD_LIBRARY_PATH=%s\nexec %s/venv/bin/python "$@"\n' "${LD_LIBRARY_PATH}" "${ENV}" > "${ENV}/python"
chmod 775 "${ENV}/python"
echo "${COMMIT}" > "${ENV}/CALCULATOR_COMMIT"
chmod -R g+rwX "${ENV}"
env -u LD_LIBRARY_PATH "${ENV}/python" -c 'import jax; print("Env OK, jax", jax.__version__)'
echo "Set calculator.python in config/tax_shells.yaml to '${ENV}/python'"
