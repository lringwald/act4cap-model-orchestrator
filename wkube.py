"""WKUBE routines for the ACT4CAP orchestrator on the IIASA Accelerator, project `act4cap27`.

    accli dispatch act4cap27 trial -f wkube.py
    accli dispatch act4cap27 swat_feasibility -f wkube.py
    accli dispatch act4cap27 swat_switch -f wkube.py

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


def routine(name, conf, cores=4, ram_gb=24, hours=12, command="/app/entrypoint.sh", local_gb=20):
    return WKubeTask(
        name=f"act4cap: {name}",
        repo_url=REPO_URL,
        repo_branch=REPO_REF,
        docker_filename="Dockerfile",
        force_build=True,
        command=command,
        required_cores=cores,
        required_ram=ram_gb * GB,
        required_storage_local=local_gb * GB,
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


# HRU re-weighting feasibility test, 2026-12-21 (decision 2 of the SWAT+ redesign; tools/swat_feasibility/run.sh).
# Reference and re-weighted copies of the template setup, simulated 1985 under wine64 at the same time.
# Sizing: one desktop core ran about 60 s per simulated day with 5 GB per run (2026-12-19), so about 6 h per run;
# the setup is 11.4 GB, copied to local disk once and shared by both runs. Job 28746 peaked at 15.8 GB during the copy,
# so 24 GB.
swat_feasibility = routine("SWAT+ HRU re-weighting feasibility test", {
    "WORK_DIR": "/mnt/wdrv/ACT4CAP-model-pipeline",
    "SIM_END_YEAR": "1985",
}, cores=4, ram_gb=24, hours=24, command="/app/tools/swat_feasibility/run.sh", local_gb=40)

# Land-use switch test, 2026-12-21 (decision 4: carry the model state by switching HRU fractions inside one run).
# Three runs at once (static re-weighted; switch with the wetland workaround; the same plus the roughness correction
# for the clone's time of concentration, 2026-12-22), 1985-1986, switch on 1986-01-01.
# Each run took about 5 GB in job 28794, so 32 GB.
swat_switch = routine("SWAT+ land-use switch test", {
    "WORK_DIR": "/mnt/wdrv/ACT4CAP-model-pipeline",
    "SIM_END_YEAR": "1986",
    "TEST": "switch",
}, cores=4, ram_gb=32, hours=24, command="/app/tools/swat_feasibility/run.sh", local_gb=40)
