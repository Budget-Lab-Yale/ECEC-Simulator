#!/bin/bash
#
# launch_array.sh - Submit ECEC Simulator as a SLURM job array
#
# Submits three phases with dependencies:
#   1. Setup:    processing + calibration + save context
#   2. Year array: one job per simulation year (parallel)
#   3. Finalize: combine results and write output
#
# Usage:
#   ./slurm/launch_array.sh -r <runscript_id> [options] [-- extra R flags]
#
# Options:
#   -r, --runscript     Runscript ID (required)
#   -a, --calib-sample  Calibration sample percentage (default: 100)
#   --sim-sample        Simulation sample percentage (defaults to calib-sample, may be smaller)
#   -n, --n-draws       Monte Carlo draws per record (default: 10)
#   -N, --nsece         NSECE interface timestamp
#   -A, --acs           ACS interface timestamp
#   -C, --calibration   Calibration interface timestamp
#   -b, --baseline      Baseline interface timestamp (reuse converged baseline results)
#   -f, --fiscal-npv    Enable fiscal NPV calculations
#   --expected-only     Skip the choice draws (expected outputs only; not with -b)
#   --nsece-year        NSECE survey year, 2019 or 2024 (default: 2024)
#   --mem               Memory per job (default: 32G)
#   --price-solver      Equilibrium price solver: newton (default) or lbfgsb
#   --wedge-by-hours    Price wedges by hours of care: scaled (default) or off
#   --year-cpus         CPUs per year job (default: 1). With more than one, each year job
#                       evaluates the equilibrium solver's demand on that many worker
#                       processes (same results up to floating-point rounding)
#   --array-limit       Largest number of year jobs running at the same time (default: no limit)
#   --time              Time limit per job (default: 4:00:00)
#   --partition         SLURM partition (default: day)
#   --output-root       Folder for run outputs (default: config/default_paths.yaml)
#   --tax-shells-dir    Folder of precalculated taxes (default: config/default_paths.yaml)
#   --scratch-dir       Folder for files passed between jobs
#                       (default: slurm/scratch/<runscript>)
#   --log-dir           Folder for SLURM logs (default: slurm/logs)
#   --job-prefix        Prefix of SLURM job names (default: ecec)
#
# Two launches of one runscript at the same time (for example the 2019 and 2024
# surveys) need different --scratch-dir values.
#
# Examples:
#   ./slurm/launch_array.sh -r report_runs -n 20 -C 202602052017 --sim-sample 20 -f
#   ./slurm/launch_array.sh -r policy_bc_smoke -n 1 -C 202602052017 --sim-sample 1 --time 1:00:00

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(dirname "${SCRIPT_DIR}")"

# Defaults
RUNSCRIPT=""
MEM="32G"
YEAR_CPUS="1"
ARRAY_LIMIT=""
TIME="4:00:00"
PARTITION="day"
R_FLAGS=""
SCRATCH_OPT=""
LOG_DIR="${PROJECT_DIR}/slurm/logs"
JOB_PREFIX="ecec"

# Parse arguments
while [[ $# -gt 0 ]]; do
  case "$1" in
    -r|--runscript)
      RUNSCRIPT="$2"; shift 2 ;;
    -a|--calib-sample)
      R_FLAGS="${R_FLAGS} -a $2"; shift 2 ;;
    --sim-sample)
      R_FLAGS="${R_FLAGS} --sim-sample $2"; shift 2 ;;
    -n|--n-draws)
      R_FLAGS="${R_FLAGS} -n $2"; shift 2 ;;
    -N|--nsece)
      R_FLAGS="${R_FLAGS} -N $2"; shift 2 ;;
    -A|--acs)
      R_FLAGS="${R_FLAGS} -A $2"; shift 2 ;;
    -C|--calibration)
      R_FLAGS="${R_FLAGS} -C $2"; shift 2 ;;
    -b|--baseline)
      R_FLAGS="${R_FLAGS} -b $2"; shift 2 ;;
    -f|--fiscal-npv)
      R_FLAGS="${R_FLAGS} -f"; shift ;;
    --expected-only)
      R_FLAGS="${R_FLAGS} --expected-only"; shift ;;
    --price-solver)
      R_FLAGS="${R_FLAGS} --price-solver $2"; shift 2 ;;
    -o|--overwrite-param-defaults)
      R_FLAGS="${R_FLAGS} -o"; shift ;;
    --calib-target1-name)
      R_FLAGS="${R_FLAGS} --calib-target1-name $2"; shift 2 ;;
    --calib-target1-value)
      R_FLAGS="${R_FLAGS} --calib-target1-value $2"; shift 2 ;;
    --calib-target2-name)
      R_FLAGS="${R_FLAGS} --calib-target2-name $2"; shift 2 ;;
    --calib-target2-value)
      R_FLAGS="${R_FLAGS} --calib-target2-value $2"; shift 2 ;;
    --wedge-by-hours)
      R_FLAGS="${R_FLAGS} --wedge-by-hours $2"; shift 2 ;;
    --no-price-wedge)
      R_FLAGS="${R_FLAGS} --no-price-wedge"; shift ;;
    --no-labor-cost-multipliers|--no-stanford-multipliers)
      R_FLAGS="${R_FLAGS} --no-labor-cost-multipliers"; shift ;;
    --nsece-year)
      R_FLAGS="${R_FLAGS} --nsece-year $2"; shift 2 ;;
    --no-employment-targeting)
      R_FLAGS="${R_FLAGS} --no-employment-targeting"; shift ;;
    --output-root)
      R_FLAGS="${R_FLAGS} --output-root $2"; shift 2 ;;
    --tax-shells-dir)
      R_FLAGS="${R_FLAGS} --tax-shells-dir $2"; shift 2 ;;
    --scratch-dir)
      SCRATCH_OPT="$2"; shift 2 ;;
    --log-dir)
      LOG_DIR="$2"; shift 2 ;;
    --job-prefix)
      JOB_PREFIX="$2"; shift 2 ;;
    --mem)
      MEM="$2"; shift 2 ;;
    --year-cpus)
      YEAR_CPUS="$2"; shift 2 ;;
    --array-limit)
      ARRAY_LIMIT="%$2"; shift 2 ;;
    --time)
      TIME="$2"; shift 2 ;;
    --partition)
      PARTITION="$2"; shift 2 ;;
    --)
      shift; R_FLAGS="${R_FLAGS} $*"; break ;;
    *)
      echo "Error: unknown option: $1"
      exit 1 ;;
  esac
done

if [[ -z "${RUNSCRIPT}" ]]; then
  echo "Error: --runscript (-r) is required"
  echo "Usage: $0 -r <runscript_id> [options]"
  exit 1
fi

# Read runscript CSV to determine year range
RUNSCRIPT_CSV="${PROJECT_DIR}/config/runscripts/${RUNSCRIPT}.csv"
if [[ ! -f "${RUNSCRIPT_CSV}" ]]; then
  echo "Error: runscript not found: ${RUNSCRIPT_CSV}"
  exit 1
fi

# Extract year range from baseline row (first data row)
YEAR_RANGE=$(awk -F',' 'NR==2 { print $NF }' "${RUNSCRIPT_CSV}" | tr -d '[:space:]')

# Handle case where years isn't the last column - find it by header
YEARS_COL=$(head -1 "${RUNSCRIPT_CSV}" | tr ',' '\n' | grep -n '^years$' | cut -d: -f1)
if [[ -n "${YEARS_COL}" ]]; then
  YEAR_RANGE=$(awk -F',' -v col="${YEARS_COL}" 'NR==2 { print $col }' "${RUNSCRIPT_CSV}" | tr -d '[:space:]')
fi

YEAR_START=$(echo "${YEAR_RANGE}" | cut -d: -f1)
YEAR_END=$(echo "${YEAR_RANGE}" | cut -d: -f2)
N_YEARS=$(( YEAR_END - YEAR_START + 1 ))

echo "=== ECEC SLURM Job Array Launcher ==="
echo "  Runscript:  ${RUNSCRIPT}"
echo "  Years:      ${YEAR_START}-${YEAR_END} (${N_YEARS} years)"
echo "  Memory:     ${MEM}"
echo "  Year CPUs:  ${YEAR_CPUS}"
if [[ -n "${ARRAY_LIMIT}" ]]; then
  echo "  Year jobs at once: at most ${ARRAY_LIMIT#%}"
fi
echo "  Time:       ${TIME}"
echo "  Partition:  ${PARTITION}"
echo "  R flags:    ${R_FLAGS}"
echo ""

# Create scratch directory
SCRATCH_DIR="${SCRATCH_OPT:-${PROJECT_DIR}/slurm/scratch/${RUNSCRIPT}}"
mkdir -p "${SCRATCH_DIR}/year_results"
echo "  Scratch dir: ${SCRATCH_DIR}"

# Ensure logs directory exists
mkdir -p "${LOG_DIR}"

# Phase 1: Setup
SETUP_JOB=$(sbatch --parsable \
  --export="ALL,ECEC_PROJECT_DIR=${PROJECT_DIR}" \
  --job-name="${JOB_PREFIX}-setup-${RUNSCRIPT}" \
  --output="${LOG_DIR}/setup_%j.out" \
  --error="${LOG_DIR}/setup_%j.err" \
  --partition="${PARTITION}" \
  --mem="${MEM}" \
  --time="${TIME}" \
  "${PROJECT_DIR}/slurm/phase_setup.sh" \
  "${RUNSCRIPT}" "${SCRATCH_DIR}" ${R_FLAGS})
echo "  Setup job:    ${SETUP_JOB}"

# Phase 2: Year array (depends on setup)
ARRAY_JOB=$(sbatch --parsable \
  --export="ALL,ECEC_PROJECT_DIR=${PROJECT_DIR}" \
  --dependency="afterok:${SETUP_JOB}" \
  --array="1-${N_YEARS}${ARRAY_LIMIT}" \
  --job-name="${JOB_PREFIX}-year-${RUNSCRIPT}" \
  --output="${LOG_DIR}/year_%A_%a.out" \
  --error="${LOG_DIR}/year_%A_%a.err" \
  --partition="${PARTITION}" \
  --cpus-per-task="${YEAR_CPUS}" \
  --mem="${MEM}" \
  --time="${TIME}" \
  "${PROJECT_DIR}/slurm/phase_year.sh" \
  "${RUNSCRIPT}" "${SCRATCH_DIR}")
echo "  Year array:   ${ARRAY_JOB} (array 1-${N_YEARS})"

# Phase 3: Finalize (depends on all year array tasks)
FINALIZE_JOB=$(sbatch --parsable \
  --export="ALL,ECEC_PROJECT_DIR=${PROJECT_DIR}" \
  --dependency="afterok:${ARRAY_JOB}" \
  --job-name="${JOB_PREFIX}-finalize-${RUNSCRIPT}" \
  --output="${LOG_DIR}/finalize_%j.out" \
  --error="${LOG_DIR}/finalize_%j.err" \
  --partition="${PARTITION}" \
  --mem=16G \
  --time="${TIME}" \
  "${PROJECT_DIR}/slurm/phase_finalize.sh" \
  "${RUNSCRIPT}" "${SCRATCH_DIR}")
echo "  Finalize job: ${FINALIZE_JOB}"

echo ""
echo "Job chain submitted: ${SETUP_JOB} -> ${ARRAY_JOB}[1-${N_YEARS}] -> ${FINALIZE_JOB}"
echo "Monitor: squeue -u \$USER"
