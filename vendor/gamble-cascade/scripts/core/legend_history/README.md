# Legend history

Scripts that once built or edited a column of the LUM legend table, kept for lineage only. Each stops when run.
Since 2026-11-26 there is ONE table, `data/aux_files/LAMASUS_LUM_thematic_mapping.csv`, changed only through
`scripts/core/legend_add_codes.R` (new codes) and `scripts/core/legend_project_columns.R` (project columns, renames).

| Script | Built | Now |
| --- | --- | --- |
| `build_globiom_subclass.R` (was gamble-core `prep/`) | `GLOBIOM_subclass`, `GLOBIOM_subclass_nest`: the Natural split (grassland / shrubland) read off `BIOCLIMA_DS_reporting`; asserted all 54 managed rows unchanged | `LAMASUS_GLOBIOM`, `LAMASUS_GLOBIOM__nest` |
| `build_class_column.R` (was `pipelines/BMLEH_Los1_CAPRI/gamble_model/`) | `BMLEH_Los1_label`: AgMIP cropland names + short-rotation (code 7) and grassland intensity splits, checked against `data/BMLEH_Los1_thematic_mapping.csv` | `BMLEH_Los1_CAPRI` |
| `update_lum_mapping.R` (was `pipelines/AGMIP/`) | AgMIP labels / abbreviations for legacy codes (organic `*999`, 3200, 9999) in a separate copy | `AGMIP`, `AGMIP__level1` (code 20000 -> `CRP|ARA`, decision 2026-11-26) |
