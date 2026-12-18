#!/usr/bin/env bash
# =============================================================================
# entrypoint.sh — Act4Cap Integrated Downscaling & Environmental Routine
# =============================================================================
# Entrypoint for the WKUBE routine container. Sources config defaults, parses
# environment variable overrides, validates TASK, and invokes R/orchestrator.R.
# =============================================================================
set -euo pipefail
umask 0000

# --- help dispatch ---
if [ "${1:-}" = "-h" ] || [ "${1:-}" = "--help" ]; then
  echo "Act4Cap Integrated Modelling Orchestrator"
  echo "Usage: entrypoint.sh [TASK]"
  echo "Tasks: trial | downscale | swat | biodiversity | postprocess | all"
  echo "Environment variables configure execution; see docs/routine_config.schema.json"
  exit 0
fi

if [ "${1:-}" = "--version" ]; then
  cat .build_id 2>/dev/null || echo "development"
  exit 0
fi

if [ -n "${1:-}" ] && [[ "$1" != -* ]] && [[ "$1" != *=* ]]; then
  echo "ERROR: Positional task argument '$1' is deprecated. Pass TASK=$1 as an environment variable or config." >&2
  exit 1
fi

TASKS="trial downscale swat biodiversity postprocess all"
is_task() { case " $TASKS " in *" $1 "*) return 0 ;; *) return 1 ;; esac; }

# --- load knob defaults from generated registry ---
[ -f config/knobs.generated.sh ] && . config/knobs.generated.sh

KN=(); KV=(); KS=()
knob() {
  local n="$1" env_var def blank v s
  eval "env_var=\${KNOB_ENV_$n:-$n}; def=\${KNOB_DEFAULT_$n-}; blank=\${KNOB_BLANK_$n-}"
  v="${!env_var-}"
  if [ -n "$v" ]; then s="environment"
  elif [ -n "${!env_var+x}" ]; then v="$blank"; s="blank -> registry"
  else v="$def"; s="default"; fi
  printf -v "$n" '%s' "$v"
  KN+=("$n"); KV+=("$v"); KS+=("$s")
}

if [ ${#KNOB_REGISTRY[@]} -gt 0 ]; then
  for n in "${KNOB_REGISTRY[@]}"; do knob "$n"; done
else
  echo "ERROR: config/knobs.generated.sh missing or empty. Run: Rscript tools/gen_config.R" >&2; exit 1
fi

# --- normalise boolean / optional switches ---
off() { case "$(printf '%s' "${1:-}" | tr 'A-Z' 'a-z')" in ""|0|no|off|false|auto|default) return 0;; *) return 1;; esac; }
for v in TRIAL FORCE; do
  if off "${!v:-}"; then export "$v=0"; else export "$v=1"; fi
done

export TASK MACRO_MODEL INPUT_FILE CUSTOM_INPUT_FILE DOWNSCALE_OUTPUT SCENARIO POSTMODELS RUN_SWAT RUN_BIODIVERSITY YEARS RESOLUTION NCORES WORK_DIR OUTPUT_DIR INPUT_DIR CASCADING_GAMBLE_DIR CASCADE_ENGINE_SOURCE SWATPLUS_DIR BIODIVERSITY_LINK_DIR TRIAL FORCE RUN_DATE VERSION_TAG

if ! is_task "$TASK"; then
  echo "ERROR: unknown TASK '$TASK'. Allowed: $TASKS" >&2; exit 1
fi

# --- job ID in the output path ---
# A job on the accelerator project drive (/mnt/wdrv) can add files but not overwrite them, so every accelerator job
# writes to its own run folder: R/version_labels.R puts job<ACT4CAP_JOB_ID> into the folder and file names.
# WKUBE names the pod <job id>--<n>-<suffix> (e.g. 28700--170562-4k4d5) and the container's hostname is the pod name.
# A run off the accelerator has no job ID and keeps the folder name without it.
case "$WORK_DIR" in
  /mnt/wdrv|/mnt/wdrv/*)
    if [[ "${HOSTNAME:-}" =~ ^([0-9]+)--[0-9]+-[a-z0-9]+$ ]]; then
      ACT4CAP_JOB_ID="${BASH_REMATCH[1]}"
    else
      echo "ERROR: WORK_DIR is on the accelerator drive but the hostname '${HOSTNAME:-}' is not a WKUBE pod name (<job id>--<n>-<suffix>); cannot put the job ID in the output path." >&2
      exit 1
    fi ;;
  *) ACT4CAP_JOB_ID="" ;;
esac
export ACT4CAP_JOB_ID

# --- banner ---
BUILD_ID="unknown"
[ -f .build_id ] && BUILD_ID="$(cat .build_id)"
echo "============================================================================="
echo ">>> Act4Cap Integrated Modelling Orchestrator"
echo ">>> Build ID:     $BUILD_ID"
echo ">>> Working Dir:  $PWD"
echo ">>> Task:         $TASK"
echo ">>> Job ID:       ${ACT4CAP_JOB_ID:-none (not an accelerator job; output path without job ID)}"
echo ">>> Macro Model:  $MACRO_MODEL"
echo ">>> Scenario:     $SCENARIO"
echo ">>> SWAT+:        $RUN_SWAT"
echo ">>> Biodiversity: $RUN_BIODIVERSITY"
echo ">>> Cores:        $NCORES"
echo "============================================================================="
echo ">>> Active Knob Configuration:"
for i in "${!KN[@]}"; do
  printf "    %-22s = %-30s (%s)\n" "${KN[$i]}" "${KV[$i]}" "${KS[$i]}"
done
echo "-----------------------------------------------------------------------------"

# --- persistent storage redirection & unified pipeline consolidation (FUSE mount) ---
if [ -n "$WORK_DIR" ] && [ -d "$(dirname "$WORK_DIR")" ]; then
  WDRV_BASE="$(dirname "$WORK_DIR")"
  mkdir -p "$WORK_DIR/00_inputs/macro_models" \
           "$WORK_DIR/00_inputs/swatplus_assets" \
           "$WORK_DIR/00_inputs/biodiversity_assets" \
           "$WORK_DIR/01_interimmodel/gamble-cascade" \
           "$WORK_DIR/01_interimmodel/snapshots" \
           "$WORK_DIR/02_postmodels/swatplus" \
           "$WORK_DIR/$OUTPUT_DIR" \
           "$WORK_DIR/99_archive" \
           "$WORK_DIR/logs"

  # gamble-cascade: only the copy vendored in the image (vendor/gamble-cascade, one upstream commit plus its
  # cascade-core pin, VENDOR_PROVENANCE.json). No clone of a moving branch, no fallback to another copy.
  GAMBLE_TARGET="$WORK_DIR/01_interimmodel/gamble-cascade"
  SNAPSHOT_MODE="${CASCADE_ENGINE_SOURCE:-vendored}"
  if [ "$SNAPSHOT_MODE" != "vendored" ]; then
    echo "ERROR: CASCADE_ENGINE_SOURCE='$SNAPSHOT_MODE' is not supported; only 'vendored' (the gamble-cascade commit in the image) is." >&2
    exit 1
  fi
  if [ ! -f /app/vendor/gamble-cascade/VENDOR_PROVENANCE.json ] || [ ! -f /app/vendor/gamble-cascade/pipelines/AGMIP/run_downscaling.R ]; then
    echo "ERROR: /app/vendor/gamble-cascade is missing or has no VENDOR_PROVENANCE.json." >&2
    exit 1
  fi
  rm -rf /tmp/gamble-cascade-live
  mkdir -p /tmp/gamble-cascade-live
  cp -a /app/vendor/gamble-cascade/. /tmp/gamble-cascade-live/
  GC_COMMIT="$(python3 -c 'import json;print(json.load(open("/app/vendor/gamble-cascade/VENDOR_PROVENANCE.json"))["gamble_cascade_commit"])')"
  printf 'vendored:%s\n' "$GC_COMMIT" > /tmp/gamble-cascade-live/.resolved_provenance
  echo ">>> gamble-cascade: vendored commit ${GC_COMMIT}"
  # Large data files are Git LFS pointers in the bundle; place the pinned contents from the work drive
  # (sha256 checked against each pointer; a mismatch stops the job, a missing file stays a pointer).
  # The engine data lives in WORK_DIR/01_interimmodel/gamble-cascade-data/<data_folder>/, named in VENDOR_PROVENANCE.json
  # (data_folder: the commit whose data/ that folder holds; a later commit with identical data/ reuses it). The shared
  # gamble-cascade/data that older jobs read is never used. Every file is checked by sha256 below, whatever the folder.
  GC_DATA_FOLDER="$(python3 -c 'import json;print(json.load(open("/app/vendor/gamble-cascade/VENDOR_PROVENANCE.json")).get("data_folder",""))')"
  if [ -z "$GC_DATA_FOLDER" ]; then
    echo "ERROR: VENDOR_PROVENANCE.json names no data_folder for gamble-cascade ${GC_COMMIT}." >&2
    exit 1
  fi
  GC_DATA="$WORK_DIR/01_interimmodel/gamble-cascade-data/${GC_DATA_FOLDER}"
  if [ ! -d "$GC_DATA" ]; then
    echo "ERROR: no data folder for the vendored gamble-cascade commit: $GC_DATA" >&2
    exit 1
  fi
  echo ">>> gamble-cascade data: $GC_DATA"
  if ! python3 /app/tools/place_lfs_data.py "$GC_DATA" /tmp/gamble-cascade-live/data \
        /tmp/gamble-cascade-live/.lfs_placement.json /app/vendor/gamble-cascade/VENDOR_PROVENANCE.json; then
    echo "ERROR: data in $GC_DATA does not match the vendored gamble-cascade commit ${GC_COMMIT}." >&2
    exit 1
  fi
  # Intermediates are never shared between jobs: each job computes its own under its output folder.
  mkdir -p /tmp/gamble-cascade-live/data/intermediate
  export CASCADING_GAMBLE_DIR="/tmp/gamble-cascade-live"

  # Provision act4cap-swatplus scripts in /tmp/swatplus-live when using default/vendored SWATPLUS_DIR
  if [ "$SWATPLUS_DIR" = "vendor/act4cap-swatplus" ] || [ "$SWATPLUS_DIR" = "/app/vendor/act4cap-swatplus" ] || [ "$SWATPLUS_DIR" = "$WORK_DIR/02_postmodels/swatplus" ]; then
    rm -rf /tmp/swatplus-live 2>/dev/null || true
    mkdir -p /tmp/swatplus-live
    SWAT_PROV="unknown"
    if [ -d "/app/vendor/act4cap-swatplus" ]; then
      cp -rf /app/vendor/act4cap-swatplus/. /tmp/swatplus-live/
      SWAT_SHA="$(cat /app/vendor/act4cap-swatplus/.vendor_commit 2>/dev/null || echo vendored)"
      SWAT_PROV="container_vendor:${SWAT_SHA}"
      echo ">>> Seeded /tmp/swatplus-live from container image (/app/vendor/act4cap-swatplus, ${SWAT_SHA})"
    fi
    printf '%s\n' "$SWAT_PROV" > /tmp/swatplus-live/.resolved_provenance
    if [ ! -f "/tmp/swatplus-live/0_run_pipeline.py" ]; then
      echo "ERROR: Could not provision /tmp/swatplus-live (0_run_pipeline.py missing)." >&2
      exit 1
    fi
    export SWATPLUS_DIR="/tmp/swatplus-live"
    if [ -z "${ACT4CAP_DEFAULTS_DIR:-}" ] && [ -f "$WORK_DIR/00_inputs/swatplus_assets/default_hru_shp/hrus1.shp" ]; then
      export ACT4CAP_DEFAULTS_DIR="$WORK_DIR/00_inputs/swatplus_assets/default_hru_shp"
      echo ">>> Linked ACT4CAP_DEFAULTS_DIR -> $ACT4CAP_DEFAULTS_DIR"
    fi
  fi

  # Set top-level directory permissions only (NEVER chmod -R across FUSE mounts!)
  chmod a+rwX "$WORK_DIR/$OUTPUT_DIR" "$WORK_DIR/02_postmodels" 2>/dev/null || true
  if [ ! -L "$OUTPUT_DIR" ]; then
    rm -rf "$OUTPUT_DIR"
    ln -s "$WORK_DIR/$OUTPUT_DIR" "$OUTPUT_DIR"
    echo ">>> Linked $OUTPUT_DIR -> $WORK_DIR/$OUTPUT_DIR"
  fi
fi

# Agent rulebooks are checked against the pinned hub commit (read-only) by
# R/orchestrator.R via R/check_rules.R; the pin is never moved at run time.

# --- dispatch execution to R orchestrator ---
echo ">>> Starting R orchestrator..."
exec Rscript R/orchestrator.R "$@"
