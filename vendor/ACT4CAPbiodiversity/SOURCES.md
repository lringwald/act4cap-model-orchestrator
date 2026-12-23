# Source cards: ACT4CAPbiodiversity datasets

Written 2026-12-22 for the ACT4CAP orchestrator from the files themselves, the package code and its README. **Unknown** means the package does not document it and nobody has confirmed it yet. It is not filled in from what is usual. The questions go to the package authors (maintainer in DESCRIPTION).

All six files come from upstream https://github.com/sibyllerp/ACT4CAPbiodiversity at commit 3e0f793 and are byte-identical to it (see `.vendor_commit`), except `agmip_lc_class.rda`, which has two rows added locally. The README says the method is adapted from Leclère et al. (2020), Nature, doi:10.1038/s41586-020-2705-y, and from https://github.com/iiasa/Biodiversity_Link. Which tables come from which source has not been checked.

Fields per card: content (what the file holds), keys, units, source, version, licence, known issues and sha256 (of the file in `data/`).

## agmip_lc_class: crosswalk from AgMIP land classes to BII and cSAR classes
- **Content:** 70 rows, columns `LU_class`, `LC`, `LC_bii`, `LC_csar`. It maps every AgMIP class (and the abandonment and restoration age classes the package creates) to a BII class and a cSAR class.
- **Source:** package authors. Local change (8d366d6): the row `CRP|PRM|OTH → cropland_other / permanent_crops` was added here. That is a classification decision to be confirmed by the authors. Local change (2026-12-22, user decision): `OLD|FOR → forest_managed / forest_managed`, MAGNET's pool of start-map managed forest beyond its own forest area, read as managed forest as in the downscaling.
- **Known issues:** outside-model classes (`*_other`, e.g. MAGNET `GRS_other`) have no row on purpose: they are exogenous and the orchestrator leaves them out of biodiversity (decision 2026-12-22). `ONV` and `OLD` map to BII `other` and to cSAR `primary` (factor 0).
- **sha256:** d53471c3e80ca48b57a5b3860c2117b2ae201ed78023c6b65a0cf63ec3b4edbb

## bii_coefs: BII coefficient per land class and ecosystem (forest `_f` / non-forest `_nf`)
- **Content:** 21 rows, columns `LUclass`, `BII`, `weightSum` (all 1).
- **Values:** range 0.379–1.087. `forest_unmanaged` is 1.015 and `restored_f` is 1.087, i.e. above 1.
- **Source and version:** unknown (probably the Bending-the-curve / Biodiversity_Link coefficients; not confirmed).
- **sha256:** 2eca1ecbb11ff0b5b5358acde75943e6f9c85887eebffd9cf4f88083b0ebb50b

## csar_coefs: cSAR characterisation factors per ecoregion and land class
- **Content:** 804 ecoregions × 15 land classes. The code divides the factors by 1,000 and multiplies them by area in km².
- **Units of the factors:** unknown.
- **Source and version:** unknown.
- **Known issues:** the ecoregions `Rock and Ice` and `Lake` of `eco_map_SimU` have no factors (895 km² in GLOBIOM 2026-12; counted in the coverage table). The managed-forest factor is computed in the code as the mean of `extensive_forestry` and `intensive_forestry`.
- **sha256:** 4f8691aea7455f35213b9744a3e1d8b44054990ef72ac7918701136f6b427b7b

## eco_map_SimU: share of each GLOBIOM simulation unit (SimU) in each ecoregion
- **Content:** 286,114 rows (212,669 SimUs, 785 ecoregions), columns `ns` (SimU ID), `ecoregion`, `simu_area`, `intersect_area`, `simu_share_in_eco` (= intersect_area / simu_area), `total_eco_area`, `share_in_eco_area`.
- **Area units:** unknown.
- **Source:** unknown. Ecoregion codes look like WWF terrestrial ecoregions (not confirmed); SimU geometry version also unknown.
- **Known issues:** in 25,207 SimUs the shares sum to more than 1 (at most 1.00015), a polygon-overlay precision artefact scaled to 1 in the code (bf92043). Coastal SimUs sum below 1.
- **sha256:** cf73a2ef535963b3588731747173387258d82e2bd4cf404c565ddd3da9001f3d

## f_nf_share_SimU: forest / non-forest potential ecosystem share per SimU
- **Content:** 212,707 rows, columns `SimUID`, `forest_share`, `nonforest_share`. They sum to 1 in every row; no NA.
- **Source:** unknown.
- **Known issues:** 1,635 cells (22,607 km², 0.52%) of the GLOBIOM 2026-12 land have no SimU in the master mapping 2026-11-27c, so they get no BII value (counted in the coverage table).
- **sha256:** 0fdb15d949cc9689af33500113cf7d1d11a3f32f1919a4fc5c9c4ea1d6896f31

## pot_npp_SimU: potential net primary productivity per SimU
- **Content:** 212,707 rows, columns `SimUID`, `pot_npp`. Range 0.25–1,475; 10,291 NA.
- **Units:** unknown (used only as relative weights in the production-weighted BII).
- **Source:** unknown.
- **sha256:** e6f8ee48380d6197b111a43c4a4f412b6c66e4df186e816ae755016195da4f15

## Spatial link
SimU-level data are moved to the 10 km grid with the area weights of the downscaling run's master mapping (`GLOB_5arcminID_area_km2`, read at run time and recorded with its sha256 in the run manifest). They are not part of this package.
