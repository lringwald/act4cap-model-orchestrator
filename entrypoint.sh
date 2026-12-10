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

# --- banner ---
BUILD_ID="unknown"
[ -f .build_id ] && BUILD_ID="$(cat .build_id)"
echo "============================================================================="
echo ">>> Act4Cap Integrated Modelling Orchestrator"
echo ">>> Build ID:     $BUILD_ID"
echo ">>> Working Dir:  $PWD"
echo ">>> Task:         $TASK"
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

  # Sync or source gamble-cascade and its submodules (cascade-core, gamble-core)
  GAMBLE_TARGET="$WORK_DIR/01_interimmodel/gamble-cascade"
  SNAPSHOT_MODE="${CASCADE_ENGINE_SOURCE:-live}"
  if [ "$SNAPSHOT_MODE" = "live" ] || [ "$SNAPSHOT_MODE" = "freeze" ] || [ "$SNAPSHOT_MODE" = "vendored" ]; then
    echo ">>> Provisioning gamble-cascade ($SNAPSHOT_MODE) and engine submodules in /tmp/gamble-cascade-live..."
    rm -rf /tmp/gamble-cascade-live 2>/dev/null || true
    mkdir -p /tmp/gamble-cascade-live
    PROV_SRC="unknown"
    if [ -d "/app/vendor/gamble-cascade" ]; then
      cp -rf /app/vendor/gamble-cascade/. /tmp/gamble-cascade-live/
      VENDOR_SHA="$(git -C /app/vendor/gamble-cascade rev-parse --short HEAD 2>/dev/null || echo vendored)"
      PROV_SRC="container_vendor:${VENDOR_SHA}"
      echo ">>> Seeded /tmp/gamble-cascade-live from container image (/app/vendor/gamble-cascade, ${VENDOR_SHA})"
    elif [ -d "$GAMBLE_TARGET/pipelines" ] || [ -d "$GAMBLE_TARGET/scripts" ]; then
      cp -rf "$GAMBLE_TARGET/pipelines" "$GAMBLE_TARGET/scripts" /tmp/gamble-cascade-live/ 2>/dev/null || true
      PROV_SRC="shared_workspace:${GAMBLE_TARGET}"
      echo ">>> Seeded /tmp/gamble-cascade-live scripts from shared workspace ($GAMBLE_TARGET)"
    fi
    # Refresh from GitHub only in live/freeze mode (never in vendored mode); replace cleanly without dirty overlay
    if [ "$SNAPSHOT_MODE" = "live" ] || [ "$SNAPSHOT_MODE" = "freeze" ]; then
      if GIT_TERMINAL_PROMPT=0 GIT_LFS_SKIP_SMUDGE=1 git clone --depth 1 --recursive https://github.com/lringwald/gamble-cascade.git /tmp/gamble-cascade-git; then
        GIT_SHA="$(git -C /tmp/gamble-cascade-git rev-parse --short HEAD 2>/dev/null || echo live)"
        rm -rf /tmp/gamble-cascade-live
        mv /tmp/gamble-cascade-git /tmp/gamble-cascade-live
        PROV_SRC="github_live:${GIT_SHA}"
        echo ">>> Refreshed /tmp/gamble-cascade-live from live GitHub repository (${GIT_SHA})"
      else
        rm -rf /tmp/gamble-cascade-git 2>/dev/null || true
        echo ">>> WARNING: GitHub clone of gamble-cascade failed; falling back to pinned container copy (${PROV_SRC})" >&2
      fi
    fi
    printf '%s\n' "$PROV_SRC" > /tmp/gamble-cascade-live/.resolved_provenance
    if [ -f "/tmp/gamble-cascade-live/pipelines/AGMIP/run_downscaling.R" ]; then
      mkdir -p /tmp/gamble-cascade-live/data/intermediate
      if [ -d "$GAMBLE_TARGET/data" ]; then
        for d_sub in "$GAMBLE_TARGET/data"/*; do
          [ -e "$d_sub" ] || continue
          b_sub="$(basename "$d_sub")"
          if [ "$b_sub" = "intermediate" ]; then
            # Symlink existing cached .rds/.qs files into local writable /tmp/gamble-cascade-live/data/intermediate
            for f_int in "$d_sub"/*; do
              [ -e "$f_int" ] || continue
              ln -sf "$f_int" "/tmp/gamble-cascade-live/data/intermediate/$(basename "$f_int")" 2>/dev/null || true
            done
          else
            rm -rf "/tmp/gamble-cascade-live/data/$b_sub" 2>/dev/null || true
            ln -s "$d_sub" "/tmp/gamble-cascade-live/data/$b_sub"
          fi
        done
      fi
      export CASCADING_GAMBLE_DIR="/tmp/gamble-cascade-live"
      echo ">>> Activated gamble-cascade in /tmp/gamble-cascade-live (provenance=${PROV_SRC}, linked data from $GAMBLE_TARGET/data)"
    else
      echo "ERROR: Could not provision /tmp/gamble-cascade-live (pipelines/AGMIP/run_downscaling.R missing)." >&2
      exit 1
    fi
  elif [[ "$SNAPSHOT_MODE" == snapshot:* ]]; then
    SNAP_NAME="${SNAPSHOT_MODE#snapshot:}"
    SNAP_DIR="$WORK_DIR/01_interimmodel/snapshots/$SNAP_NAME"
    if [ -d "$SNAP_DIR" ]; then
      echo ">>> [Reproducibility] Activating frozen snapshot: $SNAP_DIR"
      export CASCADING_GAMBLE_DIR="$SNAP_DIR"
    else
      echo "ERROR: Requested snapshot '$SNAP_NAME' not found in $WORK_DIR/01_interimmodel/snapshots/." >&2
      exit 1
    fi
  else
    echo "ERROR: Unknown CASCADE_ENGINE_SOURCE '$SNAPSHOT_MODE'." >&2
    exit 1
  fi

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
    if [ "$SNAPSHOT_MODE" = "live" ] || [ "$SNAPSHOT_MODE" = "freeze" ]; then
      if GIT_TERMINAL_PROMPT=0 GIT_LFS_SKIP_SMUDGE=1 git clone --depth 1 https://github.com/lringwald/act4cap-swatplus.git /tmp/swatplus-git; then
        SWAT_GIT_SHA="$(git -C /tmp/swatplus-git rev-parse --short HEAD 2>/dev/null || echo live)"
        rm -rf /tmp/swatplus-live
        mv /tmp/swatplus-git /tmp/swatplus-live
        SWAT_PROV="github_live:${SWAT_GIT_SHA}"
        echo ">>> Refreshed /tmp/swatplus-live from live GitHub repository (${SWAT_GIT_SHA})"
      else
        rm -rf /tmp/swatplus-git 2>/dev/null || true
        echo ">>> WARNING: GitHub clone of act4cap-swatplus failed; falling back to pinned container copy (${SWAT_PROV})" >&2
      fi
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
