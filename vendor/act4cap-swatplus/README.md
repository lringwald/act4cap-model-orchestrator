# ACT4CAP SWAT+ Catchment Hydrology & Water Quality Pipeline

This repository hosts the catchment-scale hydrological and water quality modeling pipeline linking **ACT4CAP** downscaled macroeconomic and land-use scenarios (from CASCADE / GAMBLE) to **SWAT+** Hydrologic Response Units (HRUs) across Europe.

---

## 📌 Architecture & Role in ACT4CAP

The ACT4CAP modeling cascade runs from macroeconomic equilibrium models through spatial downscaling down to catchment biophysical and biodiversity modeling:

```mermaid
flowchart LR
    A["Macro Models<br/>(CAPRI, GLOBIOM, IMAGE, MAGNET, CLUMONDO)"] --> B["Cascade Spatial Downscaling<br/>(10km AgMIP Parquet / GeoTIFF)"]
    B --> C["act4cap-swatplus<br/>(HRU Land Use & Fertilizer Harmonization)"]
    C --> D["SWAT+ Catchment Simulations<br/>(Runoff, Water Yield, N/P Leaching, Sediment)"]
    B --> E["Biodiversity Link<br/>(BII & cSAR)"]
    D --> F["ACT4CAP Policy Synthesis"]
    E --> F
```

### Pipeline Workflow Stages

The pipeline scripts run sequentially via `0_run_pipeline.py`:

| Step | Script | Description |
|:---:|:---|:---|
| **0** | `0_run_pipeline.py` | Orchestrates the entire pipeline execution across scenarios (`baseline` or `climate`) |
| **1** | `1_merged_script.py` | Reclassifies downscaled land-use rasters into SWAT+ land-use classes & extracts N/P fertilizer inputs |
| **2** | `2_update_hru_landuse.py` | Intersects raster land use with European SWAT+ HRU polygons and updates `hru-data.hru` |
| **3** | `3_align_fertilizer.py` | Harmonises multi-year N and P fertilizer rasters and reprojects to EPSG:4326 |
| **4** | `4_prepare_mgt_files.py` | Computes crop fertilizer requirements and compiles SWAT+ management tables (`lum.dtl`, `management.sch`) |
| **5** | `5_prepapre_txtinout.py` | Assembles the complete `TxtInOut` directory with weather, management, executables, and `time.sim` |
| **6** | `6_run_swatplus.py` | Executes the 64-bit SWAT+ model engine (sequential or parallel) |

---

## 🚀 Usage

### Requirements
Install Python dependencies:
```bash
pip install -r requirements.txt
```
*(Dependencies: `numpy`, `pandas`, `xarray`, `rioxarray`, `rasterio`, `geopandas`, `shapely`)*

### Execution Examples
Run the full baseline pipeline:
```bash
python 0_run_pipeline.py --scenario baseline
```

Run climate scenarios (e.g. for specific SSPs and GCMs):
```bash
python 0_run_pipeline.py --scenario climate --ssps ssp1rcp26 --gcms gfdl-esm4 mpi-esm1-2-hr
```

Run specific steps only:
```bash
python 0_run_pipeline.py --only 1 2
```

Inspect execution plan without running:
```bash
python 0_run_pipeline.py --list
```

---

## ⚙️ Configuration & Environment Variables

Settings in `config.py` can be dynamically overridden using environment variables without modifying source code:

- `ACT4CAP_SCENARIO`: Scenario name (aliases: `base`, `baseline`, `climate`, or custom folder names)
- `ACT4CAP_INPUT_ROOT`: Path to downscaled AgMIP land-use outputs (e.g. `DS_ACT4CAP_AgMIP_...`)
- `ACT4CAP_ROOT`: Working root for SWAT+ scenario outputs
- `ACT4CAP_CLIMATE_ROOT`: Path to GCM climate weather files (`ssp1rcp26`, `ssp3rcp70`, etc.)
- `ACT4CAP_SSPS`: `|`-separated list of SSPs to filter
- `ACT4CAP_GCMS`: `|`-separated list of GCMs to filter
- `ACT4CAP_FORCE`: Set to `1` to bypass cached intermediate steps

---

## 📦 Large Data Assets

Large spatial assets (>100 MB) such as European HRU shapefiles (`default_hru_shp/hrus1.shp`) and climate weather archives are stored on persistent project storage (`/mnt/wdrv/swatplus_runs`) and excluded from Git tracking via `.gitignore`.

