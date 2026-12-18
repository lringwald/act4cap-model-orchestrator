# AGMIP - prior module

`agmip-d77d3f4` | 4 chains x 1000 draws | 64,251 pixels | 9 classes | 160 covariates | 26 REs on `ISO3C` | generated 2026-12-14 12:57

## Run settings & sampler specification

```
segment 1
design  /mnt/wdrv/gprod-designs-2026-11-27b/pixel_model_inputs_AGMIP.rds
parent  (cold start)
sweeps  6000 (burn 2000, thin 4) x 4 chains
built   2026-11-29 18:59:44
```

### MCMC

| setting | value |
| --- | --- |
| niter | 6000 |
| nburn | 2000 |
| thin | 4 |
| chains | 4 |
| cores | 4 |

### Data & design

| setting | value |
| --- | --- |
| pixels_total | 64251 |
| pixels_train | 49828 |
| test_frac | 0.2 |
| subsample_cap | 0 |
| classes | 9 |
| covariates | 160 |
| re_groups | 26 |
| baseline | FOR.MAN |
| re_idx | intercept  , allPA_share, CISI       , log1p_Pop  , log1p_GDP  , GHM_HI     , GHM_TI      |
| group_col | ISO3C |
| mundlak | MDL_Slope_rad                                    , MDL_Elevation                                    , MDL_Aspect_cos_mean                              , MDL_Aspect_sin_mean                              , MDL_allPA_share                                  , MDL_CISI                                         , MDL_Growing_Degree_Days_gdd5                     , MDL_Precipitation_Seasonality_bio15              , MDL_Annual_Precipitation_bio12                   , MDL_spei48                                       , MDL_log1p_Pop                                    , MDL_log1p_GDP                                    , MDL_GHM_HI                                       , MDL_GHM_TI                                       , MDL_yield_level                                  , MDL_yield_response                               , MDL_allPA_share_x_Slope_rad                      , MDL_allPA_share_x_Elevation                      , MDL_allPA_share_x_Aspect_cos_mean                , MDL_allPA_share_x_Aspect_sin_mean                , MDL_allPA_share_x_allPA_share                    , MDL_allPA_share_x_CISI                           , MDL_allPA_share_x_Growing_Degree_Days_gdd5       , MDL_allPA_share_x_Precipitation_Seasonality_bio15, MDL_allPA_share_x_Annual_Precipitation_bio12     , MDL_allPA_share_x_spei48                         , MDL_allPA_share_x_log1p_Pop                      , MDL_allPA_share_x_log1p_GDP                      , MDL_allPA_share_x_GHM_HI                         , MDL_allPA_share_x_GHM_TI                         , MDL_allPA_share_x_yield_level                    , MDL_allPA_share_x_yield_response                 , MDL_CISI_x_Slope_rad                             , MDL_CISI_x_Elevation                             , MDL_CISI_x_Aspect_cos_mean                       , MDL_CISI_x_Aspect_sin_mean                       , MDL_CISI_x_allPA_share                           , MDL_CISI_x_CISI                                  , MDL_CISI_x_Growing_Degree_Days_gdd5              , MDL_CISI_x_Precipitation_Seasonality_bio15       , MDL_CISI_x_Annual_Precipitation_bio12            , MDL_CISI_x_spei48                                , MDL_CISI_x_log1p_Pop                             , MDL_CISI_x_log1p_GDP                             , MDL_CISI_x_GHM_HI                                , MDL_CISI_x_GHM_TI                                , MDL_CISI_x_yield_level                           , MDL_CISI_x_yield_response                        , MDL_log1p_Pop_x_Slope_rad                        , MDL_log1p_Pop_x_Elevation                        , MDL_log1p_Pop_x_Aspect_cos_mean                  , MDL_log1p_Pop_x_Aspect_sin_mean                  , MDL_log1p_Pop_x_allPA_share                      , MDL_log1p_Pop_x_CISI                             , MDL_log1p_Pop_x_Growing_Degree_Days_gdd5         , MDL_log1p_Pop_x_Precipitation_Seasonality_bio15  , MDL_log1p_Pop_x_Annual_Precipitation_bio12       , MDL_log1p_Pop_x_spei48                           , MDL_log1p_Pop_x_log1p_Pop                        , MDL_log1p_Pop_x_log1p_GDP                        , MDL_log1p_Pop_x_GHM_HI                           , MDL_log1p_Pop_x_GHM_TI                           , MDL_log1p_Pop_x_yield_level                      , MDL_log1p_Pop_x_yield_response                   , MDL_log1p_GDP_x_Slope_rad                        , MDL_log1p_GDP_x_Elevation                        , MDL_log1p_GDP_x_Aspect_cos_mean                  , MDL_log1p_GDP_x_Aspect_sin_mean                  , MDL_log1p_GDP_x_allPA_share                      , MDL_log1p_GDP_x_CISI                             , MDL_log1p_GDP_x_Growing_Degree_Days_gdd5         , MDL_log1p_GDP_x_Precipitation_Seasonality_bio15  , MDL_log1p_GDP_x_Annual_Precipitation_bio12       , MDL_log1p_GDP_x_spei48                           , MDL_log1p_GDP_x_log1p_Pop                        , MDL_log1p_GDP_x_log1p_GDP                        , MDL_log1p_GDP_x_GHM_HI                           , MDL_log1p_GDP_x_GHM_TI                           , MDL_log1p_GDP_x_yield_level                      , MDL_log1p_GDP_x_yield_response                   , MDL_GHM_HI_x_Slope_rad                           , MDL_GHM_HI_x_Elevation                           , MDL_GHM_HI_x_Aspect_cos_mean                     , MDL_GHM_HI_x_Aspect_sin_mean                     , MDL_GHM_HI_x_allPA_share                         , MDL_GHM_HI_x_CISI                                , MDL_GHM_HI_x_Growing_Degree_Days_gdd5            , MDL_GHM_HI_x_Precipitation_Seasonality_bio15     , MDL_GHM_HI_x_Annual_Precipitation_bio12          , MDL_GHM_HI_x_spei48                              , MDL_GHM_HI_x_log1p_Pop                           , MDL_GHM_HI_x_log1p_GDP                           , MDL_GHM_HI_x_GHM_HI                              , MDL_GHM_HI_x_GHM_TI                              , MDL_GHM_HI_x_yield_level                         , MDL_GHM_HI_x_yield_response                      , MDL_GHM_TI_x_Slope_rad                           , MDL_GHM_TI_x_Elevation                           , MDL_GHM_TI_x_Aspect_cos_mean                     , MDL_GHM_TI_x_Aspect_sin_mean                     , MDL_GHM_TI_x_allPA_share                         , MDL_GHM_TI_x_CISI                                , MDL_GHM_TI_x_Growing_Degree_Days_gdd5            , MDL_GHM_TI_x_Precipitation_Seasonality_bio15     , MDL_GHM_TI_x_Annual_Precipitation_bio12          , MDL_GHM_TI_x_spei48                              , MDL_GHM_TI_x_log1p_Pop                           , MDL_GHM_TI_x_log1p_GDP                           , MDL_GHM_TI_x_GHM_HI                              , MDL_GHM_TI_x_GHM_TI                              , MDL_GHM_TI_x_yield_level                         , MDL_GHM_TI_x_yield_response                      , Slope_rad                      , Elevation                      , Aspect_cos_mean                , Aspect_sin_mean                , allPA_share                    , CISI                           , Growing_Degree_Days_gdd5       , Precipitation_Seasonality_bio15, Annual_Precipitation_bio12     , spei48                         , log1p_Pop                      , log1p_GDP                      , GHM_HI                         , GHM_TI                         , yield_level                    , yield_response                 , intercept  , allPA_share, CISI       , log1p_Pop  , log1p_GDP  , GHM_HI     , GHM_TI      |
| dispersion | none |

### Sampler switches

Every non-default argument the sampler was called with, including those hardcoded in `estimate_prior.R`.

| setting | value |
| --- | --- |
| symmetric | TRUE |
| symmetric_hs | TRUE |
| intercept | FALSE |
| use_re | TRUE |
| re_regularize | TRUE |
| re_asis | TRUE |
| use_horseshoe | TRUE |
| hs_no_intercept | TRUE |
| fe_support_strength | 0 |
| re_support_strength | 1 |
| estimate_slab_c2 | TRUE |
| collapse_slab_c2 | 4 |
| slab_c2_max | Inf |
| slab_df_re | 10 |
| slab_s2_re | 4 |
| hs_groups | ^MDL_ |
| use_bart | FALSE |
| calc_loo | FALSE |

## Convergence

**Not converged (rulebook C.1 hard limits).** 1 of 3273 sampled parameters are beyond Rhat > 1.1 or ESS/S < 0.01: mu (fixed effects) (1). These parameters, and every quantity derived from them, are not reportable; beta_rotated marks the affected rows (c1_hard = TRUE). A further 507 are in the soft zone. Not assessed: tau (HS global scales, per family / const-sum block): draws not stored by the sampler.

| block | n | rhat_max | share>1.01 | share>1.05 | n>1.1 | rel_bulk_min | rel_tail_min | share_rel<0.10 | n_rel<0.01 | ess_bulk_min | ess_tail_min | mcse_sd_max | n_hard | n_soft |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| log_lik (joint) | 1 | 1.001 | 0 | 0 | 0 | 0.411 | 0.727 | 0 | 0 | 1644.638 | 2907.017 | 0.025 | 0 | 0 |
| mu (fixed effects) | 1440 | 1.11 | 0.227 | 0.002 | 1 | 0.011 | 0.011 | 0.072 | 0 | 45.828 | 42.435 | 0.148 | 1 | 346 |
| b_g (group effects) | 1638 | 1.023 | 0.019 | 0 | 0 | 0.047 | 0.111 | 0.014 | 0 | 187.958 | 443.876 | 0.073 | 0 | 40 |
| sigma_re | 63 | 1.012 | 0.032 | 0 | 0 | 0.064 | 0.092 | 0.095 | 0 | 255.799 | 366.954 | 0.063 | 0 | 6 |
| kappa (HS local) | 130 | 1.072 | 0.6 | 0.008 | 0 | 0.013 | 0.015 | 0.885 | 0 | 50.779 | 58.803 | 0.14 | 0 | 115 |
| slab_c2 (RE) | 1 | 1.006 | 0 | 0 | 0 | 0.144 | 0.337 | 0 | 0 | 577.59 | 1348.656 | 0.042 | 0 | 0 |

Parameters outside the target zone (hard first, then by Rhat; at most 25):

| block | param | rhat | ess_bulk | ess_tail | rel_bulk | rel_tail | zone |
| --- | --- | --- | --- | --- | --- | --- | --- |
| mu (fixed effects) | MDL_log1p_Pop | CRP.PRM | 1.11 | 45.828 | 161.614 | 0.011 | 0.04 | HARD |
| kappa (HS local) | kappa | MDL_log1p_Pop | col 1 | 1.072 | 50.779 | 77.326 | 0.013 | 0.019 | soft |
| mu (fixed effects) | MDL_yield_response | FOR.MAN | 1.069 | 58.064 | 149.056 | 0.015 | 0.037 | soft |
| mu (fixed effects) | MDL_log1p_Pop | FOR.MAN | 1.057 | 71.397 | 232.775 | 0.018 | 0.058 | soft |
| kappa (HS local) | kappa | MDL_Annual_Precipitation_bio12 | col 1 | 1.05 | 74.911 | 347.751 | 0.019 | 0.087 | soft |
| kappa (HS local) | kappa | MDL_log1p_GDP_x_log1p_GDP | col 1 | 1.048 | 93.015 | 58.803 | 0.023 | 0.015 | soft |
| kappa (HS local) | kappa | MDL_GHM_HI_x_log1p_Pop | col 1 | 1.048 | 126.58 | 247.698 | 0.032 | 0.062 | soft |
| mu (fixed effects) | MDL_Growing_Degree_Days_gdd5 | CRP.PRM | 1.048 | 91.133 | 225.789 | 0.023 | 0.056 | soft |
| kappa (HS local) | kappa | MDL_GHM_HI_x_log1p_GDP | col 1 | 1.044 | 141.047 | 245.4 | 0.035 | 0.061 | soft |
| mu (fixed effects) | MDL_GHM_TI | OLD | 1.044 | 64.227 | 399.513 | 0.016 | 0.1 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | no_choice | 1.044 | 1035.558 | 511.008 | 0.259 | 0.128 | soft |
| kappa (HS local) | kappa | MDL_GHM_TI | col 1 | 1.043 | 67.402 | 155.992 | 0.017 | 0.039 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | CRP.PRM | 1.043 | 3484.166 | 545.87 | 0.871 | 0.136 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | OLD | 1.043 | 3549.617 | 665.375 | 0.887 | 0.166 | soft |
| kappa (HS local) | kappa | MDL_CISI_x_CISI | col 1 | 1.042 | 191.163 | 358.294 | 0.048 | 0.09 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | ONV | 1.042 | 2360.05 | 530.657 | 0.59 | 0.133 | soft |
| mu (fixed effects) | MDL_GHM_TI | CRP.PRM | 1.042 | 82.559 | 266.115 | 0.021 | 0.067 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | BUI | 1.041 | 1643.519 | 430.171 | 0.411 | 0.108 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | GRS | 1.041 | 3555.568 | 574.048 | 0.889 | 0.144 | soft |
| kappa (HS local) | kappa | MDL_GHM_TI_x_log1p_Pop | col 1 | 1.04 | 152.399 | 69.943 | 0.038 | 0.017 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | CRP.ARA | 1.039 | 235.714 | 473.684 | 0.059 | 0.118 | soft |
| mu (fixed effects) | MDL_Annual_Precipitation_bio12 | CRP.PRM | 1.038 | 1299.787 | 971.786 | 0.325 | 0.243 | soft |
| mu (fixed effects) | MDL_yield_response | ONV | 1.038 | 198.207 | 703.369 | 0.05 | 0.176 | soft |
| mu (fixed effects) | MDL_GHM_HI_x_log1p_Pop | FOR.PRIM | 1.038 | 745.515 | 601.739 | 0.186 | 0.15 | soft |
| mu (fixed effects) | MDL_log1p_GDP_x_log1p_GDP | CRP.PRM | 1.037 | 990.099 | 126.664 | 0.248 | 0.032 | soft |

## Held-out performance

| metric | value |
| --- | --- |
| McFadden R2 | 0.2949 |
| log-likelihood | -16,800 |
| null log-likelihood | -23,828 |
| held-out pixels | 12,930 |

## Calibration

Every (pixel, class) pair binned by predicted share. Mean absolute gap **0.0037**.

| bin | n | pred | obs | gap |
| --- | --- | --- | --- | --- |
| 1 | 8665 | 0.0019 | 0.0023 | 4e-04 |
| 2 | 8665 | 0.0044 | 0.0029 | -0.0015 |
| 3 | 8665 | 0.0082 | 0.0059 | -0.0023 |
| 4 | 8665 | 0.0135 | 0.0115 | -0.002 |
| 5 | 8665 | 0.0226 | 0.0215 | -0.0012 |
| 6 | 8665 | 0.039 | 0.0388 | -2e-04 |
| 7 | 8665 | 0.0611 | 0.0596 | -0.0015 |
| 8 | 8665 | 0.0886 | 0.0908 | 0.0022 |
| 9 | 8665 | 0.1265 | 0.1291 | 0.0027 |
| 10 | 8665 | 0.1885 | 0.1933 | 0.0047 |
| 11 | 8665 | 0.3151 | 0.3274 | 0.0123 |
| 12 | 8665 | 0.6223 | 0.6091 | -0.0132 |

## What the country random effect buys

Same held-out pixels, scored with pooled coefficients vs with country deviations.

| model | log_lik | mcfadden | gain_nats |
| --- | --- | --- | --- |
| pooled (mu only) | -17507.91 | 0.2652 | 0 |
| with country RE | -16800.38 | 0.2949 | 707.5272 |

## Shrinkage

Per-SD scale. 1,440 coefficients; 207 with posterior sign-probability >= 0.9.

| threshold | n_above | pct |
| --- | --- | --- |
| 1 | 58 | 4 |
| 0.5 | 100 | 6.9 |
| 0.1 | 258 | 17.9 |
| 0.05 | 343 | 23.8 |
| 0.01 | 731 | 50.8 |
| 0.001 | 1327 | 92.2 |

## Which classes get confused

Strongest negative PARTIAL error-correlation partner per class (raw correlation just recovers the sum-to-one constraint; `FOR.MAN` dropped for invertibility).

| class | partner | partial_r |
| --- | --- | --- |
| CRP.ARA | GRS | -0.298 |
| GRS | CRP.ARA | -0.298 |
| ONV | CRP.ARA | -0.289 |
| FOR.PRIM | ONV | -0.245 |
| no_choice | OLD | -0.184 |
| OLD | no_choice | -0.184 |
| BUI | CRP.ARA | -0.182 |
| CRP.PRM | CRP.ARA | -0.176 |

## Per-class skill

Nats gained against the null per class, and share of the total gain.

| class | obs | pred | ratio | gain_nats | share_of_gain |
| --- | --- | --- | --- | --- | --- |
| CRP.ARA | 0.2497 | 0.2542 | 1.0178 | 1808.95 | 0.2574 |
| FOR.MAN | 0.2998 | 0.3005 | 1.0024 | 1160.321 | 0.1651 |
| GRS | 0.1287 | 0.1248 | 0.9701 | 832.2138 | 0.1184 |
| FOR.PRIM | 0.0423 | 0.0437 | 1.0313 | 728.0509 | 0.1036 |
| CRP.PRM | 0.0384 | 0.0384 | 1 | 593.0672 | 0.0844 |
| BUI | 0.0545 | 0.0508 | 0.9305 | 579.5602 | 0.0825 |
| no_choice | 0.0386 | 0.0383 | 0.9934 | 537.3107 | 0.0765 |
| ONV | 0.1343 | 0.1406 | 1.0464 | 449.9006 | 0.064 |
| OLD | 0.0136 | 0.0088 | 0.6439 | 338.4631 | 0.0482 |

## Design summary

| item | value |
| --- | --- |
| pixels (fit) | 64,251 |
| pixels (held out) | 12,930 |
| classes | 9 |
| covariates | 160 |
| RE groups | 26 |
| RE-bearing covariates | 7 |
| inert covariates | 1 |
| baseline class (used by the fit) | FOR.MAN |
| baseline class (recorded in the design) | ONV   <- DIFFERS from the fit |
| classes below 0.1% of area | 0 |
| outcome year | 2018 |

Class prevalence, largest first.

| class | area_share | cum |
| --- | --- | --- |
| FOR.MAN | 0.33096 | 0.33096 |
| CRP.ARA | 0.23646 | 0.56742 |
| ONV | 0.13885 | 0.70626 |
| GRS | 0.13066 | 0.83693 |
| BUI | 0.05598 | 0.8929 |
| no_choice | 0.03747 | 0.93037 |
| FOR.PRIM | 0.03356 | 0.96394 |
| CRP.PRM | 0.02621 | 0.99015 |
| OLD | 0.00985 | 1 |

## Spatial residuals

Mean total-variation distance per held-out pixel on a coarse grid: min 0.042, median 0.202, max 0.555 over 782 bins.

## Per-class fit

ratio = predicted / observed share.

| class | obs | pred | ratio | dLL |
| --- | --- | --- | --- | --- |
| FOR.MAN | 0.29979 | 0.30052 | 1.00243 | -3509.339 |
| CRP.ARA | 0.24973 | 0.25418 | 1.0178 | -2670.918 |
| ONV | 0.13434 | 0.14057 | 1.04642 | -3036.942 |
| GRS | 0.12867 | 0.12482 | 0.97007 | -2579.249 |
| BUI | 0.05454 | 0.05075 | 0.93051 | -1471.819 |
| FOR.PRIM | 0.04234 | 0.04367 | 1.03134 | -1003.025 |
| no_choice | 0.03857 | 0.03831 | 0.99339 | -1086.088 |
| CRP.PRM | 0.03841 | 0.03841 | 1 | -1025.739 |
| OLD | 0.0136 | 0.00876 | 0.64393 | -417.2616 |

## What drives the model

Per-SD effect sizes, comparable across covariates.

| cov | rms_per_sd | max_per_sd |
| --- | --- | --- |
| Slope_rad | 2.872 | 6.053 |
| intercept | 2.563 | 5.44 |
| GHM_HI | 2.54 | 5.503 |
| GHM_TI | 2.322 | 5.866 |
| focal_FOR.PRIM | 1.968 | 5.435 |
| focal_CRP.PRM | 1.705 | 4.304 |
| focal_OLD | 1.588 | 3.47 |
| focal_GRS | 1.429 | 3.776 |
| focal_ONV | 1.42 | 3.421 |
| focal_FOR.MAN | 1.178 | 2.497 |
| focal_CRP.ARA | 0.996 | 2.325 |
| focal_BUI | 0.864 | 1.595 |
| allPA_share | 0.745 | 1.53 |
| CISI | 0.742 | 1.5 |
| MDL_log1p_Pop | 0.536 | 1.187 |
| Aspect_cos_mean | 0.525 | 1.19 |
| yield_level | 0.406 | 0.848 |
| AWC_TOP_s1 | 0.383 | 0.941 |
| focal_NODATA | 0.356 | 0.611 |
| Growing_Degree_Days_gdd5 | 0.354 | 0.808 |

## Country effects (fixed + random)

RMS over classes of `b_g - mu`. Signed per-class values are in `beta_rotated`.

| country | pixels | re_rms | intercept_rms | intercept_share |
| --- | --- | --- | --- | --- |
| HRV | 976 | 0.1433 | 1.8104 | 0.9981 |
| LUX | 40 | 0.1073 | 1.3554 | 0.9975 |
| CZE | 1098 | 0.0635 | 0.7964 | 0.9816 |
| FRA | 7662 | 0.0372 | 0.4567 | 0.9395 |
| ROU | 3315 | 0.0303 | 0.3816 | 0.9883 |
| SVN | 349 | 0.0301 | 0.3614 | 0.9004 |
| BGR | 1647 | 0.0295 | 0.3713 | 0.9913 |
| SVK | 681 | 0.0294 | 0.3626 | 0.9499 |
| GBR | 4247 | 0.0293 | 0.3692 | 0.9925 |
| DEU | 7009 | 0.0277 | 0.2825 | 0.6517 |
| POL | 4597 | 0.0272 | 0.3375 | 0.9653 |
| BEL | 667 | 0.0267 | 0.3263 | 0.932 |
| SWE | 5372 | 0.0253 | 0.3156 | 0.9686 |
| DNK | 686 | 0.0242 | 0.3031 | 0.9786 |
| LVA | 850 | 0.0237 | 0.2855 | 0.9042 |
| FIN | 4216 | 0.0236 | 0.2837 | 0.9027 |
| GRC | 2330 | 0.0228 | 0.2712 | 0.8819 |
| IRL | 993 | 0.0228 | 0.275 | 0.9098 |
| AUT | 1344 | 0.0208 | 0.2527 | 0.922 |
| ITA | 4777 | 0.0205 | 0.2424 | 0.8734 |
| LTU | 908 | 0.0202 | 0.2372 | 0.8611 |
| NLD | 718 | 0.0191 | 0.2355 | 0.946 |
| ESP | 6487 | 0.0189 | 0.2268 | 0.895 |
| PRT | 1319 | 0.0186 | 0.2328 | 0.9749 |
| HUN | 1343 | 0.0171 | 0.2135 | 0.9708 |
| EST | 620 | 0.0099 | 0.1065 | 0.7199 |

Per-driver RE magnitude, top 12 drivers by country variation.

| country | intercept | allPA_share | GHM_TI | GHM_HI | log1p_GDP | CISI | log1p_Pop | Slope_rad | Elevation | Aspect_cos_mean | Aspect_sin_mean | Growing_Degree_Days_gdd5 |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| HRV | 1.8104 | 0.0211 | 0.016 | 0.0478 | 0.0573 | 0.0076 | 0 | 0 | 0 | 0 | 0 | 0 |
| LUX | 1.3554 | 0.0286 | 0.0172 | 0.0465 | 0.0348 | 0.0074 | 0 | 0 | 0 | 0 | 0 | 0 |
| CZE | 0.7964 | 0.0578 | 0.0659 | 0.0572 | 0.0288 | 0.0113 | 0 | 0 | 0 | 0 | 0 | 0 |
| FRA | 0.4567 | 0.0753 | 0.0796 | 0.0281 | 0.0202 | 0.0149 | 0 | 0 | 0 | 0 | 0 | 0 |
| ROU | 0.3816 | 0.0337 | 0.0073 | 0.0193 | 0.0095 | 0.0086 | 0 | 0 | 0 | 0 | 0 | 0 |
| BGR | 0.3713 | 0.0299 | 0.0081 | 0.0124 | 0.0048 | 0.0083 | 0 | 0 | 0 | 0 | 0 | 0 |
| GBR | 0.3692 | 0.016 | 0.0218 | 0.009 | 0.0126 | 0.0074 | 0 | 0 | 0 | 0 | 0 | 0 |
| SVK | 0.3626 | 0.0748 | 0.0132 | 0.0315 | 0.012 | 0.0067 | 0 | 0 | 0 | 0 | 0 | 0 |
| SVN | 0.3614 | 0.1131 | 0.0086 | 0.0368 | 0.0131 | 0.0074 | 0 | 0 | 0 | 0 | 0 | 0 |
| POL | 0.3375 | 0.0613 | 0.0086 | 0.0135 | 0.0063 | 0.0071 | 0 | 0 | 0 | 0 | 0 | 0 |
| BEL | 0.3263 | 0.0761 | 0.0316 | 0.0292 | 0.0091 | 0.007 | 0 | 0 | 0 | 0 | 0 | 0 |
| SWE | 0.3156 | 0.05 | 0.0073 | 0.0223 | 0.0113 | 0.007 | 0 | 0 | 0 | 0 | 0 | 0 |
| DNK | 0.3031 | 0.0204 | 0.0382 | 1e-04 | 0.0052 | 0.0103 | 0 | 0 | 0 | 0 | 0 | 0 |
| LVA | 0.2855 | 0.0907 | 0.0095 | 0.0138 | 0.0066 | 0.0088 | 0 | 0 | 0 | 0 | 0 | 0 |
| FIN | 0.2837 | 0.0677 | 0.0594 | 0.009 | 0.0159 | 0.0153 | 0 | 0 | 0 | 0 | 0 | 0 |
| DEU | 0.2825 | 0.2026 | 0.0345 | 0.0114 | 0.0133 | 0.0094 | 0 | 0 | 0 | 0 | 0 | 0 |
| IRL | 0.275 | 0.0823 | 0.01 | 0.0228 | 0.0059 | 0.0082 | 0 | 0 | 0 | 0 | 0 | 0 |
| GRC | 0.2712 | 0.0932 | 0.0199 | 0.0222 | 0.0114 | 0.0121 | 0 | 0 | 0 | 0 | 0 | 0 |
| AUT | 0.2527 | 0.0573 | 0.0377 | 0.0232 | 0.0096 | 0.0083 | 0 | 0 | 0 | 0 | 0 | 0 |
| ITA | 0.2424 | 0.0903 | 0.0049 | 0.0162 | 0.0051 | 0.0076 | 0 | 0 | 0 | 0 | 0 | 0 |
| LTU | 0.2372 | 0.0908 | 0.0152 | 0.0206 | 0.0082 | 0.0101 | 0 | 0 | 0 | 0 | 0 | 0 |
| NLD | 0.2355 | 0.051 | 0.0131 | 0.0169 | 0.0053 | 0.0089 | 0 | 0 | 0 | 0 | 0 | 0 |
| PRT | 0.2328 | 0.0321 | 0.0092 | 0.0124 | 0.0068 | 0.009 | 0 | 0 | 0 | 0 | 0 | 0 |
| ESP | 0.2268 | 0.0613 | 0.0452 | 0.0012 | 0.0102 | 0.0112 | 0 | 0 | 0 | 0 | 0 | 0 |
| HUN | 0.2135 | 0.0287 | 0.0174 | 0.008 | 0.0055 | 0.0121 | 0 | 0 | 0 | 0 | 0 | 0 |
| EST | 0.1065 | 0.0604 | 0.0162 | 3e-04 | 0.008 | 0.021 | 0 | 0 | 0 | 0 | 0 | 0 |

## Artifact for the downscaler

**Group keys are NOT CAPRI codes.** This fit is grouped on `ISO3C`. The downscaler keys on CAPRI country codes, which are not ISO (BL, IR, EL, CS, KO, MO) and are not translatable after the fact. Re-fit with `DRIVER_RE_GROUP_COL=CAPRI_NUTS` before using downstream.

`beta_rotated.rds` / `beta_rotated.csv.gz` - 299,520 rows: covariate x from_class x to_class x country, as `value_median` with a 95% interval. 0 of 26 countries are not in the fit and carry the pooled fixed-effect contrast, flagged `pooled = TRUE`.

