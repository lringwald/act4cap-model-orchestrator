# AgMIP Downscaled Land Use Classes by Macro Model

**Generated on**: 2026-10-07

This document provides the complete, authoritative inventory of all **Land Use (LU)** classes downscaled and reported across the 5 macro-economic models (**GLOBIOM, CAPRI, IMAGE, MAGNET, CLUMONDO**) at 10km grid resolution under the AgMIP / ACT4CAP harmonization framework.

---

## 1. Class Count Summary by Model

| Macro Model | Total Reported LU Classes | Crop Resolution | Forest Resolution | Non-Agricultural Classes |
| :--- | :---: | :--- | :--- | :--- |
| **CAPRI** | **21** | Level 4 (14 specific crops) + PRM/FRU | Level 2 (FOR/MAN, FOR/PRIM) | BUI, GRS, OLD, ONV |
| **MAGNET** | **19** | Level 3/4 (11 crops) + PRM (FRU, NUT) | Level 2 (FOR/MAN, FOR/PRIM) | BUI, GRS, OLD, ONV |
| **GLOBIOM** | **16** | Level 4 (9 crops) + PRM | Level 2 (FOR/MAN, FOR/PRIM) | BUI, GRS, OLD, ONV |
| **IMAGE** | **16** | Level 3/4 (9 crops) + PRM | Level 2 (FOR/MAN, FOR/PRIM) | BUI, GRS, OLD, ONV |
| **CLUMONDO** | **8** | Level 2 (CRP/ARA, CRP/PRM) | Level 2 (FOR/MAN, FOR/PRIM) | BUI, GRS, OLD, ONV |

---

## 2. Master Comparison Matrix of All Reported Classes

| LU Class Code | Major Category | Thematic Level | Description | GLOBIOM | CAPRI | IMAGE | MAGNET | CLUMONDO |
| :--- | :--- | :--- | :--- | :---: | :---: | :---: | :---: | :---: |
| `CRP|ARA` | Cropland (Arable) | Level 2 (Division) | Arable Land (annual crops, fallow, temporary grassland) | NO | NO | NO | NO | YES |
| `CRP|ARA|OCR` | Cropland (Arable) | Level 3 (Residual Pool) | Other Arable Crops (composite pool of non-explicit crops) | YES | YES | YES | YES | NO |
| `CRP|ARA|OTH` | Cropland (Arable) | Level 3 (Residual Pool) | Other / Residual Arable Cropland (catch-all balance) | YES | YES | YES | YES | NO |
| `CRP|ARA|CGR` | Cropland (Arable) | Level 3 (Sub-group) | Coarse Grains (Barley, Rye, Oats, Maize, Sorghum, Millet) | NO | NO | YES | YES | NO |
| `CRP|ARA|OSD` | Cropland (Arable) | Level 3 (Sub-group) | Oilseeds (Rapeseed, Sunflower, Soybeans, other oil crops) | NO | NO | YES | YES | NO |
| `CRP|ARA|PFB` | Cropland (Arable) | Level 3 (Sub-group) | Plant Fiber Crops (Cotton, Flax, Hemp) | NO | YES | YES | YES | NO |
| `CRP|ARA|VFN` | Cropland (Arable) | Level 3 (Sub-group) | Vegetables, Fruit, Nuts & Pulses (composite arable pool) | NO | NO | YES | NO | NO |
| `CRP|ARA|CGR|MAI` | Cropland (Arable) | Level 4 (Specific Crop) | Grain Maize / Corn | YES | YES | NO | NO | NO |
| `CRP|ARA|CGR|OCG` | Cropland (Arable) | Level 4 (Specific Crop) | Other Coarse Grains (Barley, Rye, Oats, Triticale) | YES | YES | NO | NO | NO |
| `CRP|ARA|ECP` | Cropland (Arable) | Level 4 (Specific Crop) | Energy Crops (Dedicated annual/perennial biomass crops) | NO | YES | NO | NO | NO |
| `CRP|ARA|OSD|OOC` | Cropland (Arable) | Level 4 (Specific Crop) | Other Oil Crops (Soybeans, Olives, Linseed, Groundnuts) | YES | YES | NO | NO | NO |
| `CRP|ARA|OSD|SRS` | Cropland (Arable) | Level 4 (Specific Crop) | Sunflower & Rapeseed (temperate oilseeds) | YES | YES | NO | NO | NO |
| `CRP|ARA|PFB|COT` | Cropland (Arable) | Level 4 (Specific Crop) | Cotton (Fiber crop) | YES | NO | NO | NO | NO |
| `CRP|ARA|RIC` | Cropland (Arable) | Level 4 (Specific Crop) | Paddy & Dryland Rice | YES | YES | YES | YES | NO |
| `CRP|ARA|SGC` | Cropland (Arable) | Level 4 (Specific Crop) | Sugar Crops (Sugar beet & Sugar cane) | NO | YES | YES | YES | NO |
| `CRP|ARA|VFN|PULS` | Cropland (Arable) | Level 4 (Specific Crop) | Pulses / Grain Legumes (Beans, Peas, Chickpeas, Lentils) | NO | YES | NO | YES | NO |
| `CRP|ARA|VFN|ROOT` | Cropland (Arable) | Level 4 (Specific Crop) | Root & Tuber Crops (Potatoes, Sweet potatoes, Cassava) | NO | YES | NO | YES | NO |
| `CRP|ARA|VFN|VEG` | Cropland (Arable) | Level 4 (Specific Crop) | Arable Fresh Vegetables & Melons | NO | YES | NO | YES | NO |
| `CRP|ARA|WHT` | Cropland (Arable) | Level 4 (Specific Crop) | Wheat (Winter, Spring & Durum wheat) | YES | YES | YES | YES | NO |
| `CRP|PRM` | Cropland (Permanent) | Level 2 (Division) | Permanent Crops (orchards, vineyards, olive groves, citrus) | YES | NO | YES | NO | YES |
| `CRP|PRM|FRU` | Cropland (Permanent) | Level 3 (Sub-group) | Permanent Fruit Orchards / Plantations | NO | YES | NO | YES | NO |
| `CRP|PRM|NUT` | Cropland (Permanent) | Level 3 (Sub-group) | Permanent Nut Orchards / Groves | NO | NO | NO | YES | NO |
| `FOR|MAN` | Forest | Level 2 (Management) | Managed / Commercial Forest (timber, planted & semi-natural managed) | YES | YES | YES | YES | YES |
| `FOR|PRIM` | Forest | Level 2 (Management) | Primary / Undisturbed / Protected Forest | YES | YES | YES | YES | YES |
| `GRS` | Grassland / Pasture | Level 1 (Direct) | Grassland / Pastures / Meadows | YES | YES | YES | YES | YES |
| `OLD` | Other Natural Land | Level 1 (Direct) | Other Natural Land (shrublands, sparsely vegetated natural land) | YES | YES | YES | YES | YES |
| `ONV` | Other Non-Vegetated Land | Level 1 (Direct) | Other Non-Vegetated Land (bare soil, rocks, snow, ice) | YES | YES | YES | YES | YES |
| `BUI` | Urban / Built-up | Level 1 (Direct) | Built-up / Urban / Infrastructure land | YES | YES | YES | YES | YES |

---

## 3. Thematic Hierarchy Definitions

- **Level 1 (Major Land Cover)**: `BUI` (Built-up), `GRS` (Grassland), `OLD` (Other natural land), `ONV` (Other non-vegetated land).
- **Level 2 (Forest & Crop Divisions)**: `FOR|MAN` (Managed forest), `FOR|PRIM` (Primary forest), `CRP|ARA` (Arable cropland), `CRP|PRM` (Permanent crops).
- **Level 3 (Crop Sub-groups)**: `CRP|ARA|CGR` (Coarse grains), `CRP|ARA|OSD` (Oilseeds), `CRP|ARA|VFN` (Veg/Fruit/Nuts), `CRP|ARA|OCR` (Other crops pool), `CRP|ARA|OTH` (Remaining arable pool).
- **Level 4 (Specific Crop Commodities)**: `CRP|ARA|WHT` (Wheat), `CRP|ARA|CGR|MAI` (Maize), `CRP|ARA|CGR|OCG` (Other coarse grains), `CRP|ARA|OSD|SRS` (Sunflower/Rapeseed), `CRP|ARA|OSD|OOC` (Other oilseeds), `CRP|ARA|PFB|COT` (Cotton), `CRP|ARA|RIC` (Rice), `CRP|ARA|SGC` (Sugar crops), `CRP|ARA|VFN|PULS` (Pulses), `CRP|ARA|VFN|ROOT` (Root crops), `CRP|ARA|VFN|VEG` (Vegetables), `CRP|ARA|ECP` (Energy crops).
