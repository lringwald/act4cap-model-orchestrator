"""WKUBE routines for the ACT4CAP orchestrator on the IIASA Accelerator, project `act4cap27`.

    accli dispatch act4cap27 trial -f wkube.py

Always ask the user before dispatching.

The image is built from REPO_REF of the public act4cap-model-orchestrator repository (Dockerfile; vendored
gamble-cascade a0688b5 + cascade-core ab7fb7c, VENDOR_PROVENANCE.json). The project space is mounted at /mnt/wdrv:
    /mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/macro_models/merged/   macro-model inputs (INPUT_FILE)
    /mnt/wdrv/ACT4CAP-model-pipeline/01_interimmodel/gamble-cascade-data/<commit>/   large data files of the
                                     vendored commit (121 of 175 uploaded 2026-12-18), placed when their sha256 matches
    /mnt/wdrv/ACT4CAP-model-pipeline/03_outputs/                      outputs (job folders tagged by model, input,
                                                                      date and TRIAL)
Every key in `conf` becomes an environment variable for entrypoint.sh (config/knobs.json).
"""
from accli import WKubeTask

REPO_URL = "https://github.com/lringwald/act4cap-model-orchestrator"
REPO_REF = "fix/pipeline-blockers"   # PR #2; the builder caches by repo + ref, hence force_build=True

GB = 1024 ** 3


def routine(name, conf, cores=4, ram_gb=24, hours=12):
    return WKubeTask(
        name=f"act4cap: {name}",
        repo_url=REPO_URL,
        repo_branch=REPO_REF,
        docker_filename="Dockerfile",
        force_build=True,
        command="/app/entrypoint.sh",
        required_cores=cores,
        required_ram=ram_gb * GB,
        required_storage_local=20 * GB,
        required_storage_workflow=50 * GB,
        timeout=hours * 60 * 60,
        conf=conf,
    )


# Trial 2026-12-18: first run of the pinned engine. GLOBIOM, base, the input of the December runs, real downscaling
# (trial mode no longer fakes it) and biodiversity on a 250-cell slice; SWAT+ off until its redesign.
# RAM: an AgMIP 10 km job peaked at 8.4 GB (job 22795); 48 GB requests waited unscheduled.
trial = routine("trial GLOBIOM base, pinned engine (PR #2)", {
    "TASK": "trial",
    "TRIAL": "1",
    "MACRO_MODEL": "globiom",
    "SCENARIO": "base",
    "INPUT_FILE": "20261210_act4cap_agmip_merge.csv",
    "YEARS": "2020,2030,2040,2050",
    "RUN_SWAT": "0",
    "RUN_BIODIVERSITY": "1",
    "POSTMODELS": "biodiversity",
    "RESOLUTION": "10km",
    "NCORES": "4",
    "FORCE": "0",
    "RUN_DATE": "20261218",
    "VERSION_TAG": "pinned2",  # new output folder: jobs cannot overwrite files from job 28700
    "WORK_DIR": "/mnt/wdrv/ACT4CAP-model-pipeline",
    "OUTPUT_DIR": "03_outputs",
    "INPUT_DIR": "00_inputs/macro_models",
    "CASCADE_ENGINE_SOURCE": "vendored",
})
