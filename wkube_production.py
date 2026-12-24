"""WKUBE production routines for the ACT4CAP orchestrator on the IIASA Accelerator, project `act4cap27`.

    accli dispatch act4cap27 full_globiom -f wkube_production.py
    accli dispatch act4cap27 full_capri   -f wkube_production.py
    accli dispatch act4cap27 full_magnet  -f wkube_production.py

Always ask the user before dispatching. (The trial and SWAT+ test routines are in wkube.py on fix/pipeline-blockers.)

Full pipeline without SWAT+ (user, 2026-12-22): downscaling of one macro model for all 6 scenarios of the
20261210 merge, then biodiversity (BII and cSAR) and the synthesis. The image is built from REPO_REF of the public
act4cap-model-orchestrator repository: vendored gamble-cascade 1f61b42 (a0688b5 + the GCM region for MAGNET,
gamble-cascade PR #22) and the patched ACT4CAPbiodiversity (.vendor_commit). Outputs go to
/mnt/wdrv/ACT4CAP-model-pipeline/03_outputs/ in folders tagged by model, input, date and VERSION_TAG.
"""
from accli import WKubeTask

REPO_URL = "https://github.com/lringwald/act4cap-model-orchestrator"
REPO_REF = "fix/biodiversity-postprocess"   # PR #3; the builder caches by repo + ref, hence force_build=True

GB = 1024 ** 3

# Sizing: the 2026-12 local runs took 2-4 h per model for 6 scenarios on 8 cores; biodiversity about 8 min per
# scenario; an AgMIP 10 km job peaked at 8.4 GB (job 22795). 24 h and 32 GB leave room for 4 cores.
def routine(name, conf, cores=4, ram_gb=32, hours=24, local_gb=40):
    return WKubeTask(
        name=f"act4cap: {name}",
        repo_url=REPO_URL,
        repo_branch=REPO_REF,
        docker_filename="Dockerfile",
        force_build=True,
        command="/app/entrypoint.sh",
        required_cores=cores,
        required_ram=ram_gb * GB,
        required_storage_local=local_gb * GB,
        required_storage_workflow=100 * GB,
        timeout=hours * 60 * 60,
        conf=conf,
    )


def full(model, scenario="all"):
    label = "all scenarios" if scenario == "all" else f"scenario {scenario}"
    return routine(f"full {model.upper()} {label}, GAMBLE prior (C.1 override), no SWAT+ (PR #3)", {
        "TASK": "all",
        "TRIAL": "0",
        "MACRO_MODEL": model,
        "SCENARIO": scenario,
        "INPUT_FILE": "20261210_act4cap_agmip_merge.csv",
        "YEARS": "2020,2030,2040,2050",
        "RUN_SWAT": "0",
        "RUN_BIODIVERSITY": "1",
        "POSTMODELS": "biodiversity",
        "BIO_MAX_UNCOVERED_SHARE": "0.02",
        "RESOLUTION": "10km",
        "NCORES": "4",
        "FORCE": "0",
        # prior20261224: first runs with the GAMBLE prior (VENDOR_PROVENANCE.json "prior"); new output folders, nothing
        # from earlier jobs (prod20261222, run without prior) is reused or overwritten
        "VERSION_TAG": "prior20261224",
        "WORK_DIR": "/mnt/wdrv/ACT4CAP-model-pipeline",
        "OUTPUT_DIR": "03_outputs",
        "INPUT_DIR": "00_inputs/macro_models",
        "CASCADE_ENGINE_SOURCE": "vendored",
    })


# Test of the prior wiring: one model and scenario (CAPRI base), then the full runs
prior_test_capri = full("capri", "base")
full_globiom = full("globiom")
full_capri = full("capri")
full_magnet = full("magnet")
