# Dataset Source Cards

One card per external dataset (data-integrity rulebook, Principle 4). Fields
marked *unverified* have not been checked against the provider or the data.

---

## SSP population, global 1/8° (Jones & O'Neill, SEDAC v1.01)

**Status:** ingested and cropped (stages 1–2 of data-integrity Principle 5).
Not yet harmonized to the project grid, validated, or used by any pipeline;
treat as **experimental**.

| Field | Content |
| :--- | :--- |
| Name, provider | Global One-Eighth Degree Population Base Year and Projection Grids Based on the Shared Socioeconomic Pathways, Revision 01. Jones, B. and O'Neill, B. C.; distributed by NASA SEDAC (CIESIN), now hosted by NASA Earthdata (ESDIS) |
| Version, release date | v1.01 (Revision 01); release 2020-04-09 (CMR metadata); readme dated January 2020. Downloaded 2026-11-26 |
| Access | DOI [10.7927/m30p-j498](https://doi.org/10.7927/m30p-j498); CMR collection `C3540929631-ESDIS` (short name `CIESIN_SEDAC_PD_SSPBSYR_1_8th`); files from `https://data.earthdata.nasa.gov/nasa-earth/human-dimensions/sedac-root/downloads/data/popdynamics/popdynamics-1-8th-pop-base-year-projection-ssp-2000-2100-rev01/`. Requires Earthdata Login. Script: `scripts/core/download_ssp_pop_sedac_1_8th.R` |
| Licence & citation | Readme "Use constraints": free to use, copy, distribute, transmit and adapt for commercial and non-commercial purposes, with clear attribution. Cite the data set: Jones, B., and B. C. O'Neill. 2020. *Global One-Eighth Degree Population Base Year and Projection Grids Based on the Shared Socioeconomic Pathways, Revision 01.* Palisades, NY: NASA SEDAC. https://doi.org/10.7927/m30p-j498. Accessed 26 November 2026. And the paper: Jones, B., and B. C. O'Neill. 2016. Spatially explicit global population scenarios consistent with the Shared Socioeconomic Pathways. *Environmental Research Letters* 11: 084003. https://doi.org/10.1088/1748-9326/11/8/084003 |
| Coverage | Global land, extent −180…180°E, −55.875…83.75°N. Base year 2000; projections 2010–2100 every 10 years for SSP1–SSP5. Urban, rural and total population. Resolution 0.125° (7.5 arc-min), 2880 × 1117 cells |
| Reference system | WGS 84 geographic (EPSG:4326, embedded in the GeoTIFFs). The base-year NetCDF files carry no CRS; their grid is identical to the GeoTIFFs' (checked with `terra::compareGeom`), and the script assigns EPSG:4326 from them. `AREA_OR_POINT=Area`. Cells are not equal-area |
| Definitions | Values are number of persons per cell (readme), extensive; stored as Int32 with NoData 2147483647. Projections are consistent with the SSP national population and urbanization projections (method: Jones & O'Neill 2016). Known metadata issue: the NetCDF variables carry `units=Degree`, which is wrong; the script drops it |
| Files received | Projections: `…-proj-ssp{1..5}-geotiff.zip`. Base year: `…-byr-netcdf.zip` (no GeoTIFF is distributed for 2000; ASCII, Esri Grid and NetCDF only). Readme `…-readme.txt`. The NetCDF zip also contains the 2016 reference paper (PDF) |
| Checksums | SHA-256 of the files as received: `data/01_raw/ssp_population_sedac_1_8th/SHA256SUMS` (verified by the script on every run). `…-byr-netcdf.zip` `cc4bb1b9…1ded6e`; `ssp1` `06640736…1860c2`; `ssp2` `35b18181…768ea0`; `ssp3` `93aa4393…249499`; `ssp4` `2b31f0dc…110973`; `ssp5` `24d7d278…527b65e`; readme `878c27d7…8693b` |
| Derived files | `data/02_intermediate/ssp_population_sedac_1_8th/EU_<SSP\|BYR>_<total\|urban\|rural>_<year>.tif` (153 COGs, cropped to −12…35°E, 34…72°N without resampling; Int32 persons, EPSG:4326) and `inventory_control_totals.csv` (Europe-box and global totals per file). Check from the 2026-11-26 run: urban + rural = total exactly in every SSP × year. The box also includes North Africa and western Turkey (2000 total in the box: 664.5 M) |
| Fitness for purpose | Coarse: one cell is ≈ 158 km² at 35°N and ≈ 67 km² at 70°N (`terra::expanse`). Using it on the EPSG:3035 project grid needs an area-weighted, conserving reprojection as an extensive variable (spatial rulebook, Principle 2). Not yet compared with the 1 km products (Wang et al. 2022 figshare, Gao 2020 SEDAC) or with Eurostat totals |
| Contact / owner | lringwald (ingested 2026-11-26) |

---

## SSP population, global 1 km downscaled (Gao, SEDAC v1.01)

**Status:** not ingested. Script `scripts/core/download_ssp_pop_sedac.R`
(CMR collection `C3540932167-ESDIS`, DOI 10.7927/q7z9-9r69). Checked
2026-11-26: every CMR granule links to `…-byr-geotiff.zip`, and the projection
archives (`…-proj-<ssp>-geotiff.zip`) return HTTP 404, so the projections are
currently not downloadable from the provider. Source card to be completed on
ingest.

---

## iBIOM LAMASUS Land Use and Management (LUM) 100 m -> 1 km Shares (2000, 2010, 2018)

**Status:** ingested and aggregated to `1 km` shares (`data/02_intermediate/`) with date vintage `2026-11-26`.

| Field | Content |
| :--- | :--- |
| Name, provider | LAMASUS Land Use Management 100m - European Coverage (`2000`, `2010`, `2018`); iBIOM-EU Database, IIASA (`See, L. et al., 2025`) |
| Access & DOI | IIASA Accelerator project `ibiom`: `acc://ibiom/iBIOM_Explorer/Land_use_and_management/{2000,2010,2018}/ibiom_LUM_europe_100m_<year>.tif` (Accelerator mtime `2026-08-13`). Zenodo DOI [`10.5281/zenodo.21787459`](https://doi.org/10.5281/zenodo.21787459). Script: `scripts/core/aggregate_ibiom_lum_to_1km.R` |
| Source geometry | Single-band categorical Cloud-Optimized GeoTIFF (`INT2U`, `NoData = NaN`), `100 m` resolution, `45242 x 56332`, extent `[918900, 6552100, 916700, 5440900]`, `EPSG:3035` (`origin = 0,0`, nested 10:1 in `INSPIRE_Europe_buffer_1km.tif`) |
| Checksums (SHA-256) | `2000`: `bae4d63df2bd13525b09871e8a2c1cf54af2f4aacce44cf9834efd15f5eaa4bb`; `2010`: `024e38db86eb1fa8f8f603fc86c764bf1a177d58168a8d571c333a2e8325f129`; `2018`: `fbe40e17a5cc13c78fb6d26ecadaecef58b3e7d3c94fb90241bcdd3df35e66b3` |
| Classification coverage | **60 distinct integer codes** across all 3 years: managed/unmanaged forests (`1`–`7`), agroforestry (`14`), pasture/grassland (`15`–`26`), urban (`27`–`31`), other land cover (`32`, absent from legacy 2025 RDS, `0.75 km²` in `2018`), **all 19 CLC unmanaged / bare / wetlands / water classes (`321`–`324`, `331`–`335`, `411`–`423`, `511`–`523`, totaling `349,295–354,220 km²`)**, arable cropland (`2001`–`2005`), permanent crops (`3001`–`3005`), heterogeneous (`4012`–`4013`), and leftover classes (`10000`, `20000`, `40000`). Differs from legacy 2025 `LUM_fit_with_energy_levels_and_new_FM_2018_EEA_1kmID.rds` by `44,420.94 km²` across codes (notably updated forestry `5`/`6` vs. `20000` and CLC `321`–`324`). |
| Derived files (`2026-11-26`) | `data/02_intermediate/ibiom_lum_shares_1km_2026-11-26.parquet` (`INSPIRE_Europe_buffer_1kmID`, `EEA_1kmID`, `year`, `lum_class`, `area_ha` `1..100`, `share` `0.01..1.00`), per-year `EEA_1kmID` tables `ibiom_LUM_europe_1km_{2000,2010,2018}_EEA_1kmID_2026-11-26.rds`, and `ibiom_lum_class_universe_2026-11-26.csv` |
| Control totals (1 km) | `2000`: `17,541,597` rows (`4,426,926` cells, `4,368,970.08 km²`); `2010`: `17,861,020` rows (`4,426,926` cells, `4,368,969.83 km²`); `2018`: `17,832,850` rows (`4,427,126` cells, `4,369,162.68 km²`); max per-cell share sum = `1.00` |
| Contact / owner | lringwald (aggregated 2026-11-26) |

---

## Protected areas and NaturaConnect 2030 priorities, 1 km shares (`all_PA_shares_merged.rds`)

**Status:** ingested. 12 source rasters were converted to per-layer 1 km tables and merged into one table (`data/02_intermediate/`, files dated `2026-09-29`). **No build script exists in the repository** (searched cascadinggamble-core and gamble-core on 2026-12-15), so the tif → table step and the merge cannot be reproduced from code yet. The control check below confirms that the merged table matches its per-layer input.

| Field | Content |
| :--- | :--- |
| Name, provider | NaturaConnect prioritisation scenarios: current protected areas and the 2030 expansion and restoration priorities of the Trans-European Nature Network. Louise O'Connor (IIASA, NaturaConnect, Horizon Europe). `readme.docx` dated `2026-01-23`. Cited in this project as "EEA, WDPA & NaturaConnect Consortium (O'Connor et al., 2026)". Method note: `Scenarios-for-a-Trans-European-Nature-Network-prioritisation.pdf` (in the source folder) |
| Underlying data | `allPA`: WDPA, all protected-area management categories, Natura 2000 and national designations (~25 % of European land). `N2K`: Natura 2000 sites (~18 % of EU land). `StPA`: WDPA IUCN categories I–II, "strict" protection (~3 % of EU land) |
| Access | IIASA SharePoint, team `BIOCLIMA3`: `Shared Documents/Data repository/Priorities_NaturaConnect` (OneDrive sync: `IIASA/BIOCLIMA 3 - Data repository/Priorities_NaturaConnect`). Licence and reuse terms are not stated in the readme. IIASA project data: ask the author before redistributing |
| Source geometry | 12 single-band GeoTIFFs, `1 km`, values `0..1` = share of the 1 km cell. `6500 x 5300` cells, extent x `500000..7000000`, y `700000..6000000`. CRS: LAEA Europe given as a PROJ string (`lat_0=52 lon_0=10 x_0=4321000 y_0=3210000 GRS80`), equal to EPSG:3035 but without the EPSG tag |
| Layers | **Current:** `allPA.tif`, `N2K.tif`, `StPA.tif` (2025-12-10). **Expansion priorities** (2026-01-23): `ConventionalProtection_{16,22,23}_expansion.tif` reach 30 % protection, building on all existing PAs, 30 % per country. `StrictProtection_{16,22,23}_expansion.tif` reach 10 % strict protection, nested in the 30 % and building on StPA. `Restoration_{16,18,23}.tif` are the top 20 % restoration priorities |
| Variants (`variants.xlsx`, 144 variants) | All four used here are: climate resilience `1`, connectivity `1`, `expand_on = all`, `constraints_by = country`. `16`: Nature for Nature (NfN), cost `0`. `18`: Nature as Culture (NaC), cost `0`. `22`: NfN, opportunity costs avoided. `23`: Nature for Society (NfS), opportunity costs avoided. (The readme describes only 16, 22 and 23; `Restoration_18` is in the folder as well) |
| Checksums of the source rasters (SHA-256) | `allPA.tif` `034679d9adf1c5dd3cdf95bf8b0607e886e15c593a8f11a7f9424dae4f294a95`; `N2K.tif` `9f906adb20e1ab08a57900435b7ed99309cd4db6516b361acabf316a2136e1d4`; `StPA.tif` `809c98b2cb52fb04378982654760af8094a97ee7dfc6dc1cc58f762f784910ae`; `ConventionalProtection_16/22/23_expansion.tif` `4b0ab3f9715f5164294c9365102d79eab92597b187b02aaecdb6d30d9489eded` / `609f562c8ecfd44a88ca25256c7ecf208283b3bdf6b3ea1fb50ecbb7b1ba9a4e` / `b2df9873ff57b01da40b4268eba1030db1d90e979efb45dd37224ab92af9aad5`; `StrictProtection_16/22/23_expansion.tif` `458fa79ae9f39c62cb5325d951bdd4b1d8a7ac37b004a4ec27cc25f09e33fa00` / `ec770b400828b099e0fd69a5ead984c256173f1c5a746fc1012fb37671a5d805` / `8a51804498e5c6789081bc95aa972efc8255d2c9c79eedb95c93f71390d9a692`; `Restoration_16/18/23.tif` `df664cc5d6d56357d9a176d834f789f6c3ce20bddc169726d0c30e162ed7560c` / `f5b541c5d738cbd889121fc2e217444cebaf853f97fd05d4938d57565384449f` / `69a9bc3a3632e94a0845d37e6ba4b6835d82fa093539525c8d10de30fe1650c0`; `readme.docx` `1a2ae5e7a2b6385f1e7669a1f1ec36583f57005798a0aa10df57ad827297e6a3`; `variants.xlsx` `899022c4cea086e2c41bae28feea7878c6073f8e727c6590fcbd129fb8417baf` |
| Derived files (`2026-09-29`) | Per layer, in `data/02_intermediate/`: `allPA.rds`, `N2K.rds`, `StPA.rds`, `ConventionalProtection_{16,22,23}_expansion.rds`, `StrictProtection_{16,22,23}_expansion.rds`, `Restoration_{16,18,23}.rds`, each with `INSPIRE_Europe_buffer_1kmID` and one share column. An earlier copy, `data/aux_files/allPA.rds` (2026-09-15, same size), is read by `scripts/core/process_exogenous_priors.R`. The merge, `all_PA_shares_merged.rds` (40,749,673 bytes, SHA-256 `93026a3b895de8d9193cd377a65fb71af51b31fec7e716126f0cf04b44ccd323`), is a `data.table` of `6,387,084` rows: one per cell of `INSPIRE_Europe_buffer_1km.tif`, IDs `1..6,387,084`, no NA. Its 13 columns are `INSPIRE_Europe_buffer_1kmID`, `allPA_share`, `N2K_share`, `StPA_share`, `CvPA_{16,22,23}_expansion_share` (ConventionalProtection), `StPA_{16,22,23}_expansion_share` (StrictProtection) and `RstA_{16,18,23}_share` (Restoration) |
| Control totals (sum of shares = km², 1 km cells) | `allPA` `1,245,480` (cells > 0: `1,857,151`; = 1: `862,242`); `N2K` `943,750`; `StPA` `199,045`; `CvPA` 16/22/23 `261,851` / `261,847` / `264,434`; `StPA` expansion 16/22/23 `297,188` / `297,187` / `300,995`; `RstA` 16/18/23 `1,006,786` / `1,006,798` / `960,822`. Check on 2026-12-15: `allPA_share` equals `data/02_intermediate/allPA.rds` in every cell (max difference 0) |
| Used by | `pipelines/AGMIP/compile_agmip_start_map.R` and `pipelines/LAMASUS_GLOBIOM/compile_DS_start_map.R` use `allPA_share`, joined to `EEA_1kmID` through the master mapping (max share per `EEA_1kmID`). The protected part of each ONV-type LUM code becomes code `3200` "Natural protected" (AgMIP `ONV`); the protected part of each forest code except `1` becomes code `1` (AgMIP `FOR|PRIM`). `pipelines/BIOCLIMA3_CAPRI/compile_NRR_degradation_intersect.R` uses all current and variant layers. `scripts/core/merge_all_variables.R` puts all columns into the 1 km predictor inputs |
| Open items | Add the build script (tif → `INSPIRE_Europe_buffer_1kmID` table, and the merge), and record whether the rasters were resampled or read cell by cell onto the INSPIRE grid. Ask the author for the licence and a citable reference |
| Contact / owner | Source: Louise O'Connor (IIASA). Ingest: lringwald (2026-09-29); card written 2026-12-15 |

---

## Master 1 km mapping, region-consistent vintage 2026-11-27 (project-derived)

**Status:** superseded by 2026-11-27b (below). Its parquet was removed from
`data/aux_files/` on 2026-11-27 (user decision); the sidecar files (manifest, recodes,
diff, GLOBIOM area tables) are kept. The parquet remains on
`acc://leostestkitchen/mapping_vintage/runs/mapping-20261127-4/data/aux_files/` (sha256 below).
Earlier vintages (2026-04-29 … 2026-08-12) are kept unchanged.

| Field | Content |
| :--- | :--- |
| Name, provider | `one_kmID_master_mapping_2026-11-27.parquet`; derived in this project from the 2026-08-12 vintage (only the region columns recomputed) |
| Build | IIASA Accelerator project `leostestkitchen`, job 21547, run ID `mapping-20261127-4`, 2026-11-27 09:29 UTC. Job folder `deploy/wkube_mapping_vintage/`; code `scripts/core/aux_codes/build_mapping_region_consistent_vintage.R` (sha256 `3500400e…7f62`) and `mapping_region_harmonization.R` (`25aa8f6e…7bfb`), hashes in the manifest match the repository files. Manifest `code.commit` is null: the G: checkout's git index was broken at build time. R 4.5.3, terra 1.9.11, GDAL 3.8.4, arrow 23.0.1.2, data.table 1.18.2.1, FNN 1.1.4.1 |
| Inputs (sha256 in manifest, all equal to `deploy/wkube_mapping_vintage/local_inputs_hashed_2026-11-27.sha256`) | `one_kmID_master_mapping_2026-08-12.parquet` (`848fd2b9…3ae`); `INSPIRE_Europe_buffer_1km.tif`; `NUTS_LAMASUS/shp_nuts.shp` (level-3 features); `CAPRI_NUTS/NUTS2SUP_NONuts2_TRNuts1_V5_2023.shp`; `GLOB_country_REGION59_REGION37_mapping.rds`; `GLOBIOM_full_mapping.rds`; `GLOBIOM_SimUID_raster/` |
| Rules | Two separate, exact hierarchies (decisions 2026-11-26/27), documented in the header of `mapping_region_harmonization.R`. NUTS side: NUTS3 from level-3 polygons; outside polygons nearest NUTS3 of the giscoR country, else NA; ISO3C / CAPRI country / GLOB_country (NUTS-implied) via lookup tables in the manifest (`tables`), microstates merged into host; CH, IS (LI via CH) get `<cc>_noCAPRI`, `CAPRI_covered = FALSE`; CAPRI regions kept from the CAPRI geometry within the right country (CAPRI is nested in NUTS at country level only). GLOBIOM side: SimU columns unchanged; final `GLOB_country` / `GLOB_LUID` = the fragment's SimU country / LUID; `GLOB_REGION59/37` from `GLOB_country` (NA for `NotAccounted`); new `GLOB_NUTS3` = NUTS3 relabelled to follow `GLOB_country` (sentinel `GLOB_NA` where `GLOB_country` has no NUTS3) |
| Content | 8,053,046 rows × 63 columns (61 of 2026-08-12 + `CAPRI_covered`, `GLOB_NUTS3`), 6,387,084 cells. Same rows as 2026-08-12 (`GLOB_5arcminID_area_km2` identical) |
| Changes vs 2026-08-12 (checked 2026-11-27 on the full file) | Iceland: `CAPRI_NUTS` was `UKM00000` (Scotland) for all 211,756 rows, now `IS_noCAPRI` (161,737 km² of cells). 16,106 rows (cells outside NUTS coverage at the eastern border: Russia, Belarus, Ukraine, Moldova) now have NUTS0–3 = NA; they keep their geometry-derived `CAPRI_NUTS`. `GLOB_REGION59/37`: NA count 26,502 → 19,087, following the SimU country. Full per-column, per-NUTS0 table: `…_diff_vs_2026-08-12.csv`; every recode (column, NUTS0, from, to, cells, km²): `…_recodes.csv` |
| GLOBIOM checks (manifest `globiom`) | 6,579,255 fragments, 4,905,358.99 km²; 0 SimUs and 0 zones above their SimU-raster area (14,710 SimUs, 1,005 zones; `…_globiom_simu_area.csv`, `…_globiom_zone_area.csv`); border strips where NUTS and GLOBIOM country differ: 55,392.51 km² (largest Serbia-Monte/NotAccounted 13,064 km²); `GLOB_NUTS3` relabelled 43,173 km² (max 20 km); none 18,233 km² |
| Checksums (SHA-256) | parquet `5f6c1e12fb94aca2f4201a7cc85b8d1baa2bf575eb3172a50f5f9f9a71bdf1dd` (equals manifest; verified after download and after copy); `_manifest.json` `915cf25466172fc4e0ccc5f10bde33840db8c71926b4a5166e9fd8112fde3a2f`; `_recodes.csv` `e47433f2d5024f195230951b1b776f746f15da12f091a2a48e8cb4f19f345c2d`; `_diff_vs_2026-08-12.csv` `58cd0580cdfb99109aae2d9863f8fd894ca689e60430739300a82753beef4446`; `_globiom_simu_area.csv` `863a06d170945a3ab60e60f8fc3ea28892df737cb44fe967d170354c9f14ae08`; `_globiom_zone_area.csv` `41a0f4cee3c4fc2ea14b3e3d074391522f39e7d63fbfc0daf6fda5767ff3867e` |
| Job logs | `logs/` (build.log, inputs.sha256, scripts.sha256, banner.txt) remain on `acc://leostestkitchen/mapping_vintage/runs/mapping-20261127-4/logs/`; not downloaded |
| Contact / owner | lringwald (built 2026-11-27) |

## Master 1 km mapping, region-consistent vintage 2026-11-27b (project-derived)

**Status:** superseded by 2026-11-27c (below) on 2026-11-29; kept unchanged. Was selected by
LAMASUS_GLOBIOM from 2026-11-27 to 2026-11-29. Supersedes 2026-11-27 (same rules plus the change below);
only the 2026-11-27 sidecar files are kept locally. RE-group check (replica of gamble-core prod/2026-11-26 `run_lu_pixel_model.R:836-866` on
the mapping, region = NUTS3; not the full design build): rows reassigned 2026-08-12 → 2026-11-27b:
ISO3C 105,762 → 0; CAPRI_NUTS (2-char key) 98,851 → 0; GLOB_country 13,855 → 65,348 (44,720.6 km²;
0 with `GLOB_NUTS3` as region). Note: `get_latest_file_aux()` picks the alphabetically last name, so
it now returns 2026-11-27b.

| Field | Content |
| :--- | :--- |
| Name, provider | `one_kmID_master_mapping_2026-11-27b.parquet`; derived in this project from the 2026-08-12 vintage (only the region columns recomputed) |
| Change vs 2026-11-27 | User decision 2026-11-27: Gibraltar, Jersey and Guernsey (`NUTS0_NO_CAPRI` = GI, GG, JE in `mapping_region_harmonization.R`, also in manifest `tables`) get their own `<NUTS0>_noCAPRI` and `CAPRI_covered = FALSE`, instead of the nearest UK CAPRI region (`UKK00000`, ~1,500 km from Gibraltar). `GLOB_country` stays UK (their SimUs' country). New acceptance check in `check_region_consistency()`. Isle of Man unchanged (UK CAPRI regions) |
| Build | IIASA Accelerator project `leostestkitchen`, job 21564, run ID `mapping-20261127-7`, 2026-11-27 12:18 UTC. Job folder `deploy/wkube_mapping_vintage/`; `run.sh` now builds in a local scratch folder in the container and copies outputs back (job 21563 failed: R could not resolve the input symlink on the FUSE mount; job 21562 hung in the image build, never ran). Code `build_mapping_region_consistent_vintage.R` (sha256 `542096307d11…c173`) and `mapping_region_harmonization.R` (`2d8169680f0d…58a1`), equal to the repository files. Manifest `code.commit` null (git index broken). Software as 2026-11-27 |
| Inputs | Identical to 2026-11-27 (manifest `inputs` block equal, checked) |
| Content | 8,053,046 rows × 63 columns, 6,387,084 cells |
| Changes vs 2026-11-27 (checked on the full files) | Only `CAPRI_NUTS` and `CAPRI_covered` differ, in 2,362 rows: GG 868 rows `UKK00000` → `GG_noCAPRI`; JE 1,158 rows → `JE_noCAPRI`; GI 336 rows → `GI_noCAPRI`; `CAPRI_covered` TRUE → FALSE in the same rows. All other 61 columns identical. ISO3C GGY/JEY/GIB, `GLOB_country` UK. `_diff_vs_2026-08-12.csv`, `_globiom_simu_area.csv`, `_globiom_zone_area.csv` are byte-identical to the 2026-11-27 ones |
| Changes vs 2026-08-12 | As in the 2026-11-27 card, plus the GI/GG/JE change above |
| Checksums (SHA-256) | parquet `ec87757c858ad1ab082dcb13e62b6c79aee467bae4b9893e03ca170a3c3c0f36` (equals manifest and job log; verified after download and after copy); `_manifest.json` `2c614b89ab283d1160c4a6449ce95054fea25cdfd96a9c11745df2be5f258408`; `_recodes.csv` `63dffa6e1020640fe83e8ec9d1d187f4842d5962684da5c8920b72440101f744`; `_diff_vs_2026-08-12.csv` `58cd0580cdfb99109aae2d9863f8fd894ca689e60430739300a82753beef4446`; `_globiom_simu_area.csv` `863a06d170945a3ab60e60f8fc3ea28892df737cb44fe967d170354c9f14ae08`; `_globiom_zone_area.csv` `41a0f4cee3c4fc2ea14b3e3d074391522f39e7d63fbfc0daf6fda5767ff3867e` |
| Job logs | `logs/` (build.log, inputs.sha256, scripts.sha256, outputs.sha256, banner.txt) remain on `acc://leostestkitchen/mapping_vintage/runs/mapping-20261127-7/logs/`; not downloaded (key lines read with `accli logs leostestkitchen 21564`) |
| Contact / owner | lringwald (built 2026-11-27) |

## Master 1 km mapping, region-consistent vintage 2026-11-27c (project-derived)

**Status:** built, checked, placed in `data/aux_files/` (2026-11-29). Supersedes 2026-11-27b. Used by
all four pipelines as the newest vintage by name: every script reads the mapping through
`resolve_grid_mapping_file()` (`scripts/core/grid_mapping.R`), which takes the newest
`one_kmID_master_mapping_<date>[letter].parquet` unless a pipeline's `config.R` names one
(`grid_mapping_file`, empty by default; project convention, user decision 2026-12-01). From 2026-11-29
to 2026-12-01 the four configs named 2026-11-27c explicitly (same file). Before 2026-11-29, BIOCLIMA3 and
BMLEH read the newest parquet in the orchestrator but the alphabetically first file (2026-05-28) in
`process_capri_subclasses*.R` and in standalone `compile_CAPRI_start_map.R`, and BMLEH's report scripts
a fixed 2026-05-28: two vintages in one run. RE-group check (same replica as for 2026-11-27b, region = NUTS3): reassigned rows ISO3C 0;
CAPRI_NUTS (2-char key) 0; GLOB_country 71,928 (49,541.2 km²), 0 with `GLOB_NUTS3` as region.

| Field | Content |
| :--- | :--- |
| Name, provider | `one_kmID_master_mapping_2026-11-27c.parquet`; derived in this project from the 2026-08-12 vintage (only the region columns recomputed) |
| Change vs 2026-11-27b | User decision 2026-11-29: every 1 km cell of the grid belongs to a NUTS region. Rule 2b in `mapping_region_harmonization.R`: a cell outside the level-3 polygons whose giscoR country has no NUTS0 (Russia, Belarus, Ukraine, Moldova, Morocco; border cells of the buffered grid) takes the NUTS3 of the nearest cell with a NUTS3, any country (Euclidean, cell centres, EPSG:3035; no distance threshold, distances reported). Until 2026-11-27b these cells had NUTS0–3 = NA. Cells outside the polygons in a NUTS country were and are filled within their own country (rule 2). ISO3C, CAPRI country and the NUTS-implied GLOB_country then follow the new NUTS0 (rule 3) |
| Build | Local, host PCC010, run ID `local-20261129-27c`, 2026-11-29 13:05 CET, in a scratch folder outside Google Drive with copies of the inputs. Code `build_mapping_region_consistent_vintage.R` (sha256 `a2450447f9c5…44cd`) and `mapping_region_harmonization.R` (`206e659d5ae5…02a6`), equal to the repository files of the commit that adds this card. Manifest `code.commit` null (no `.git` in the build folder). R 4.5.2, terra 1.9.11, GDAL 3.12.1, arrow 23.0.1.2, data.table 1.18.2.1, FNN 1.1.4.1. Build log: `one_kmID_master_mapping_2026-11-27c_build.log` |
| Inputs | Identical to 2026-11-27 / 2026-11-27b (staged copies hashed against `deploy/wkube_mapping_vintage/local_inputs_hashed_2026-11-27.sha256`; manifest `inputs` block) |
| Content | 8,053,046 rows × 63 columns, 6,387,084 cells; no NUTS3 = NA (2026-11-27b: 16,106 rows) |
| NUTS3 fill (manifest `nuts3_fill`) | 5,057,825 cells inside level-3 polygons; 1,316,269 filled within their own country; 12,990 cells (12,911.4 km²) filled from the nearest cell of any country: distance median 1.41 km, p90 10.8 km, p99 16.1 km, max 20.0 km. Largest moves (giscoR country → NUTS0): RUS → FI 3,311 cells, MAR → ES 2,208, RUS → EE 847, UKR → RO 834, UKR → PL 776, BLR → LT 771, RUS → PL 757, RUS → LT 743 |
| Changes vs 2026-11-27b (checked on the full files) | On the 16,106 formerly-NA rows: NUTS0–3 and ISO3C set; `CAPRI_covered` TRUE on all (was TRUE on 309 of them with a non-NUTS ISO3C); `CAPRI_NUTS` changed on 10; non-GLOBIOM rows (5,257): `GLOB_country` now NUTS-implied (1,739 changed, e.g. Morocco → Spain), `GLOB_NUTS3` = NUTS3; GLOBIOM rows (10,849): `GLOB_country` unchanged (their SimU's), `GLOB_NUTS3` = NUTS3 on 4,269 rows in EU SimUs, `GLOB_NA` on 6,548 rows in Russian, Belarusian, Ukrainian, Moldovan or Moroccan SimUs. Elsewhere: 1 row `CAPRI_NUTS`, 6 rows `GLOB_NUTS3` (the new cells are additional nearest neighbours along the border). No GLOBIOM fragment changed `GLOB_country`. Every NUTS3 has one ISO3C and one CAPRI country; no ISO3C outside the NUTS countries remains |
| GLOBIOM checks (manifest `globiom`) | 6,579,255 fragments, 4,905,358.99 km²; 0 of 14,710 SimUs and 0 of 1,005 zones above their SimU-raster area; mapped areas per SimU and zone equal to 2026-11-27b (raster areas differ by < 1e-12 relative, GDAL 3.12 vs 3.8); border strips 59,835.26 km²; `GLOB_NUTS3` relabelled 36,798 km² (max 7.3 km), none 23,037 km² |
| Checksums (SHA-256) | parquet `f8eeb16778398ad4636eb196cc9918b911c9253651ed66e8eefdda227793a033` (equals manifest; verified after copy); `_manifest.json` `e26ae50cf4eff5f225eb76371f4962c30b09cd1dbc47a1c308b56872aaf90a8b`; `_recodes.csv` `0be403804d1985c7cde88351efa68b9dbd48f4a9fa47ef3910e0b902a3d460dc`; `_diff_vs_2026-08-12.csv` `f2020a527c855a8855e5b8f20adbd13c84a45af2437d10ddeb0df015e2c7dbc4`; `_globiom_simu_area.csv` `2dd291c941c92d83bb6f9a0b2bc75393f1d417438c4af217be4fe27b984a14b4`; `_globiom_zone_area.csv` `acced27b06ac8fc6e5edc40ef152f02bb1a49cc45334fd9628c79ed0472a986e` |
| Contact / owner | lringwald (built 2026-11-29) |

---

## Gridded GDP (PPP), total per 1 km cell, 2000 and 2005 (Earth Engine community catalogue)

**Status:** in use as a driver (`GDP_2000`, `GDP_2005` in `data/02_intermediate/prior_model_1km_master_inputs.parquet`;
cascadinggamble-jax channel `drv_GDP`, log1p). Card written 2026-11-28 from the download script and the data.
**Meaning: total GDP per cell, an extensive (sum) quantity, not GDP per capita.** The user confirmed on
2026-11-28 that per-capita GDP was never intended. "perCapita" in the asset path is a misleading label.

| Field | Content |
| :--- | :--- |
| Name, provider | Earth Engine image `projects/sat-io/open-datasets/GRIDDED_HDI_GDP/total_gdp_perCapita_1990_2020_30arcsec`, bands `PPP_<year>` (`scripts/core/download_gdp.R:2,33,43`). Original publication, version and licence *unverified* |
| Native resolution, CRS | 30″ (from the asset name); CRS *unverified* |
| Unit | GDP at purchasing-power parity per pixel; currency base year *unverified* |
| Download | `ee_image_to_drive(scale = 1000, region = 12°W–35°E, 34°N–72°N)` for 1995–2020 every 5 years; no `crs` and no resampling method set, so Earth Engine defaults applied (*unverified* which) |
| To the 1 km grid | `scripts/core/aggregate_ee_data.R`: `exact_extract` onto the 1 km polygons, with the function **mean**, or **sum** if the file shares a raster geometry with GlobPOP (`:69-73`). Which one was applied is *unverified*. For an extensive variable the sum is correct; a mean scales values by roughly the pixel/cell area ratio |
| Values (checked, `GDP_2000`) | 5,284,287 non-missing cells; 1st/25th/50th/75th/99th percentiles 0 / 0 / 43,472 / 416,592 / 39,502,227; max 2.67e9. 25% zeros (unpopulated cells), missing in 17.3% of bundle cells. Consistent with totals, not with per-capita values |
| Known issues | (1) Misleading asset label (above). (2) Aggregation rule and Earth Engine resampling not traced. (3) The parquet (2026-09-15) has no build manifest; checksum as read by the cascadinggamble-jax bundles: `b080953c5aea0b8fce851f33c52f8f4b6977aba404cfd53be0c924532a64f8b2` (whole driver table) |
| Contact / owner | lringwald |

---

## AgMIP 10 km downscaling inputs with SSP2 socio covariates (project-derived, 2026-12-10)

**Status:** final build, stored and verified 2026-12-14. The GAMBLE predictor's covariate table for the AgMIP
downscaling units (10 km × ISO3C) per time step, with Gao population and Wang & Sun GDP (SSP2) in every year.
Read by the GAMBLE projection step (gamble-core); the AgMIP pipeline in this repository does not read it yet.

| Field | Content |
| :--- | :--- |
| Store (authoritative) | `acc://leostestkitchen/gprod-inputs-agmip-10km-2026-12-10/agmip_downscale_inputs_10km.rds`, with `SHA256SUMS` in the same folder (uploaded 2026-12-14; downloaded back and `sha256sum -c` OK) |
| Producing job | WKUBE job 27370 (`accli job leostestkitchen 27370`), DONE 2026-12-10 18:17, peak RAM 10.3 GB; output `/mnt/wdrv/gprod-dsinputs-b15f277/agmip_downscale_inputs_10km.rds` (same checksum, verified 2026-12-14) |
| Code | gamble-core commit `b15f277` (branch `dsin-b15f277` on the `gamble-paper-zest` remote): `tools/build_downscale_inputs.R` with `--socio`, `codes/downscale_inputs.R`, job script `deploy/downscale_inputs_wkube.py` |
| Upstream socio table | `socio_1km_gao_wsgdp_ssp2.parquet` (sha256 `807e604c23e0da51cb71d52debfaa706071a2397249ffb6db5d8ff7f1158b3ed`; `.json` `250dbfb0e8d62bf80baf6f15cc1f61ab7a6ca008e66ea3ed2b91ed48d8eedae6`), store `acc://leostestkitchen/gprod-inputs-socio-2026-12-09/` with `SHA256SUMS`. Built by `build_socio_1km_projection.R`: population Gao 1 km SSP2; GDP Wang & Sun (Zenodo 7898409) history 2000–2020 and SSP2 2030+, times the country price factor (master GDP 2020 / Wang & Sun 2020), joined per country at 2020 |
| Grid | master 1 km mapping 2026-11-27c (parquet sha256 `f8eeb167…a033`, card above) |
| Content (checked 2026-12-14) | data.table, 351,894 rows × 50 columns, no NA; years 2000, 2010, 2020, 2030, 2040, 2050 × 58,649 units; 28 ISO3C, 27 `Ns_reg`. Columns include `ns`, `ISO3C`, `Ns_reg`, `year`, `Pop`, `GDP`, `log1p_Pop`, `log1p_GDP`, terrain, climate, soil, `GHM_HI`, `GHM_TI`, `yield_level`, `yield_response`, `n_imputed`. Non-socio columns are identical to the previous build (job 22795) |
| Decisions | SSP2 for every scenario. Product levels of Pop and GDP are used in every year, with no anchoring to the fit's 2020 values (the fitted elasticities are kept, no refit) |
| Known differences vs the previous build (accepted) | Population 1.16–1.17× the old values. GDP country totals 0.94–1.00×, but the median 10 km unit is −1.1 in log (Wang & Sun concentrates GDP in cities). Median 2020–2050 growth 0.37 (old 0.44). 2050 country GDP ratio new/old from 0.72 (IRL) to 1.20 (GRC) |
| Checksum (SHA-256) | `aa739188ccc676cb1fdbb2adfab6077310027d427a582fe802c8853df637d061` (store, WKUBE output and the local copy agree) |
| Not to use | the previous build (job 22795, old socio covariates; `old.rds` in the local check folder) except for comparison; jobs 27357, 27367, 27369 (PREPARING_TIMEOUT, no output); `/mnt/wdrv/gprod-dsinputs-9356676/` (never written). The local copy in the `agmip_check` scratch folder is a working copy, not a source |
| Contact / owner | lringwald (built 2026-12-10) |
