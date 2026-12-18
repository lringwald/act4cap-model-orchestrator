# =============================================================================
# mapping_region_harmonization.R -- make the region columns of the 1 km master mapping agree with NUTS
# =============================================================================
# Used by create_1km_to_lower_resolution_mappings.R (full build) and by
# build_mapping_region_consistent_vintage.R (derives a new vintage from an existing one).
#
# RULE (decisions 2026-11-26, lringwald):
#   1. NUTS3 comes from the NUTS geometry alone: the LEVEL-3 features of data/aux_files/NUTS_LAMASUS/
#      shp_nuts.shp, rasterised by cell centre. The file holds levels 0-3; rasterising all of them let
#      later level-2 polygons overwrite level-3 ones (BA11, HR04, TR21 ... in the 2026-08-12 vintage).
#      No other column may change NUTS3 (the old GLOB_country-driven reassignment moved e.g. the Isle
#      of Man, Andorra, Liechtenstein and San Marino into ME000 and Kosovo into Serbia).
#   2. A cell outside every level-3 polygon (coast, sea buffer, borders) takes its COUNTRY from the
#      giscoR ISO3C column; if that country is a NUTS0 of the shapefile it takes the NUTS3 of the
#      nearest inside cell of that NUTS0. If that country has no NUTS0 (Russia, Belarus, Ukraine, Moldova,
#      Morocco: border cells of the buffered grid), it takes the NUTS3 of the nearest cell with a NUTS3,
#      any country (user 2026-11-29: every 1 km cell belongs to a NUTS region; until 2026-11-27b these
#      cells had NUTS3 = NA). No distance threshold; the distances are reported.
#   3. Inside NUTS coverage the coarser columns are functions of NUTS0 through the tables below:
#      ISO3C 1:1; CAPRI country and GLOB_country via the NUTS0's host country (small territories are
#      merged into a host; every other NUTS0 is its own host). Inside the right CAPRI country the
#      CAPRI region is kept from the CAPRI geometry; a cell coded with another country takes the
#      region of the nearest correctly coded cell of its own CAPRI country.
#   4. Countries without a CAPRI region (CH, IS; LI via host CH) get CAPRI_NUTS = "<NUTS0>_noCAPRI" and
#      CAPRI_covered = FALSE. The code starts with the country so the 2-character slice gamble-core
#      uses for the RE group stays that country ("NONCAPRI_CH" would slice to Norway).
#      Territories in NUTS0_NO_CAPRI (GI, GG, JE; user 2026-11-27) keep their host for GLOB_country but
#      get their OWN "<NUTS0>_noCAPRI": the nearest region of the host was geographically meaningless
#      (Gibraltar -> UKK00000, about 1,500 km away; Jersey/Guernsey -> UKK00000, 94-151 km).
#   5. Outside NUTS coverage every coarser column keeps the value its own geometry gave. Since rule 2b
#      (2026-11-29) no cell is outside NUTS coverage; the branch stays for inputs where one would be.
#   The GLOB_country of rule 3 is the NUTS-IMPLIED one. The final GLOB_country of GLOBIOM fragments is
#   their SimU's (GLOBIOM section below, decision 2026-11-27); GLOB_NUTS3 links the two hierarchies.
# Every change is returned as a log (column, NUTS0, from, to, cells, km2).
# =============================================================================

suppressPackageStartupMessages({ library(data.table); library(FNN) })

# --- Lookup tables (checked against the data by check_region_tables()) --------------------------------

# NUTS0 -> ISO 3166-1 alpha-3. XK -> SRB: Kosovo is not reported separately by any AgMIP model
# (20260916_compr_scens_merge.csv has no Serbia/Kosovo region) and giscoR codes it SRB (user 2026-11-26).
# OO (OO111 "EL_region" in shp_nuts, 309 km2) lies in Greece in every geometry (giscoR, GLOBIOM).
NUTS0_TO_ISO3 <- c(
  AD = "AND", AL = "ALB", AT = "AUT", BA = "BIH", BE = "BEL", BG = "BGR", CH = "CHE", CY = "CYP",
  CZ = "CZE", DE = "DEU", DK = "DNK", EE = "EST", EL = "GRC", ES = "ESP", FI = "FIN", FR = "FRA",
  GG = "GGY", GI = "GIB", HR = "HRV", HU = "HUN", IE = "IRL", IM = "IMN", IS = "ISL", IT = "ITA",
  JE = "JEY", LI = "LIE", LT = "LTU", LU = "LUX", LV = "LVA", MC = "MCO", ME = "MNE", MK = "MKD",
  MT = "MLT", NL = "NLD", NO = "NOR", OO = "GRC", PL = "POL", PT = "PRT", RO = "ROU", RS = "SRB",
  SE = "SWE", SI = "SVN", SK = "SVK", SM = "SMR", TR = "TUR", UK = "GBR", VA = "VAT", XK = "SRB")

# Host NUTS0 for CAPRI_NUTS and GLOB_country of small territories (user 2026-11-26). NUTS0 not listed
# are their own host.
NUTS0_HOST <- c(IM = "UK", GG = "UK", JE = "UK", GI = "UK", MC = "FR", SM = "IT", VA = "IT",
                AD = "ES", LI = "CH", OO = "EL")

# Host NUTS0 -> CAPRI country prefix of NUTS2SUP in NUTS2SUP_NONuts2_TRNuts1_V5_2023.shp. CAPRI codes are
# not ISO: BL = BE + LU, IR = IE, CS = Serbia, MO = Montenegro, KO = Kosovo. NA = no CAPRI region in
# the shapefile (checked 2026-11-26: it has no CH and no IS).
NUTS0_TO_CAPRI <- c(
  AL = "AL", AT = "AT", BA = "BA", BE = "BL", BG = "BG", CH = NA, CY = "CY", CZ = "CZ", DE = "DE",
  DK = "DK", EE = "EE", EL = "EL", ES = "ES", FI = "FI", FR = "FR", HR = "HR", HU = "HU", IE = "IR",
  IS = NA, IT = "IT", LT = "LT", LU = "BL", LV = "LV", ME = "MO", MK = "MK", MT = "MT", NL = "NL",
  NO = "NO", PL = "PL", PT = "PT", RO = "RO", RS = "CS", SE = "SE", SI = "SI", SK = "SK", TR = "TR",
  UK = "UK", XK = "KO")

# Host NUTS0 -> GLOBIOM country (Field2 of LUID_CTY.shp): the area majority over the NUTS0's level-3
# polygons (shares 0.915-1.000 on the 2026-08-12 GLOB_country column), except ME. Montenegro is not
# covered by any LUID_CTY polygon (NotAccounted); GLOBIOM's country "Serbia-Monte" is Serbia and
# Montenegro, so ME -> Serbia-Monte (user 2026-11-26).
NUTS0_TO_GLOB <- c(
  AL = "Albania", AT = "Austria", BA = "BosniaHerzg", BE = "Belgium", BG = "Bulgaria",
  CH = "Switzerland", CY = "Cyprus", CZ = "CzechRep", DE = "Germany", DK = "Denmark", EE = "Estonia",
  EL = "Greece", ES = "Spain", FI = "Finland", FR = "France", HR = "Croatia", HU = "Hungary",
  IE = "Ireland", IS = "Iceland", IT = "Italy", LT = "Lithuania", LU = "Luxembourg", LV = "Latvia",
  ME = "Serbia-Monte", MK = "Macedonia", MT = "Malta", NL = "Netherlands", NO = "Norway",
  PL = "Poland", PT = "Portugal", RO = "Romania", RS = "Serbia-Monte", SE = "Sweden", SI = "Slovenia",
  SK = "Slovakia", TR = "Turkey", UK = "UK", XK = "Serbia-Monte")
GLOB_DECLARED_OVERRIDES <- c("ME")   # NUTS0 whose GLOB_country is not the area majority

NO_CAPRI_SUFFIX <- "_noCAPRI"

# Hosted territories without a CAPRI region of their own (rule 4): CAPRI_NUTS = "<NUTS0>_noCAPRI",
# CAPRI_covered = FALSE. Their GLOB_country still follows the host.
NUTS0_NO_CAPRI <- c("GI", "GG", "JE")
stopifnot(all(NUTS0_NO_CAPRI %in% names(NUTS0_HOST)))

host_of <- function(n0) { h <- unname(NUTS0_HOST[n0]); ifelse(is.na(h), n0, h) }

# --- Raw NUTS3 / CAPRI from the geometries ------------------------------------------------------------
# xy: two-column matrix of cell centres (EPSG:3035). Returns codes by cell centre, NA outside.
rasterize_nuts3_raw <- function(nuts_shp, template, xy) {
  v <- terra::vect(nuts_shp)
  if (!terra::same.crs(v, template)) stop("NUTS shapefile CRS differs from the template: ", nuts_shp)
  if (!"LEVL_CODE" %in% names(v)) stop("NUTS shapefile has no LEVL_CODE field: ", nuts_shp)
  v3 <- v[v$LEVL_CODE == 3, ]
  if (anyDuplicated(v3$NUTS_ID)) stop("duplicate level-3 NUTS_ID in ", nuts_shp)
  cat(sprintf("NUTS level 3: %d of %d features\n", nrow(v3), nrow(v)))
  as.character(terra::extract(terra::rasterize(v3, template, field = "NUTS_ID"), xy)[[1]])
}
rasterize_capri_raw <- function(capri_shp, template, xy) {
  v <- terra::vect(capri_shp)
  if (!terra::same.crs(v, template)) stop("CAPRI shapefile CRS differs from the template: ", capri_shp)
  as.character(terra::extract(terra::rasterize(v, template, field = "NUTS2SUP"), xy)[[1]])
}

# --- Table checks against the data -------------------------------------------------------------------
# cell: one row per 1 km cell with NUTS3_raw, ISO3C, GLOB_country, CAPRI_raw, km2.
check_region_tables <- function(cell) {
  ins <- cell[!is.na(NUTS3_raw), .(N0 = substr(NUTS3_raw, 1, 2), ISO3C, GLOB_country, CAPRI_raw, km2)]
  n0s <- sort(unique(ins$N0))
  miss <- c(setdiff(n0s, names(NUTS0_TO_ISO3)),
            setdiff(unique(host_of(n0s)), names(NUTS0_TO_CAPRI)),
            setdiff(unique(host_of(n0s)), names(NUTS0_TO_GLOB)))
  if (length(miss)) stop("NUTS0 without a lookup entry: ", paste(unique(miss), collapse = ", "))
  majority <- function(v, w) { a <- tapply(w, v, sum); names(a)[which.max(a)] }
  own <- setdiff(n0s, names(NUTS0_HOST))   # countries that are their own host
  chk <- ins[N0 %in% own, .(iso_maj = majority(ISO3C, km2),
                            glob_maj = majority(GLOB_country, km2),
                            cap_maj = { cc <- substr(CAPRI_raw, 1, 2); cc[is.na(cc)] <- "<none>"; majority(cc, km2) }),
             by = N0]
  chk[, `:=`(iso_tab = NUTS0_TO_ISO3[N0], glob_tab = NUTS0_TO_GLOB[N0],
             cap_tab = fifelse(is.na(NUTS0_TO_CAPRI[N0]), "<none>", NUTS0_TO_CAPRI[N0]))]
  bad_iso  <- chk[iso_maj != iso_tab]
  bad_glob <- chk[glob_maj != glob_tab & !N0 %in% GLOB_DECLARED_OVERRIDES]
  bad_cap  <- chk[cap_maj != cap_tab]
  if (nrow(bad_iso) || nrow(bad_glob) || nrow(bad_cap)) {
    print(rbind(bad_iso, bad_glob, bad_cap))
    stop("lookup table disagrees with the area majority of the data (see above)")
  }
  cat(sprintf("Lookup tables agree with the data for %d own-host NUTS0 (declared GLOB overrides: %s)\n",
              nrow(chk), paste(GLOB_DECLARED_OVERRIDES, collapse = ", ")))
  invisible(chk)
}

# --- Harmonization -----------------------------------------------------------------------------------
# cell: one row per cell with x, y, km2, NUTS3_raw, CAPRI_raw, and the geometry-derived (gap-filled)
# CAPRI_NUTS, GLOB_country, ISO3C. Returns list(cell = new region columns, log = recode table).
harmonize_region_columns <- function(cell) {
  stopifnot(!anyDuplicated(cell$INSPIRE_Europe_buffer_1kmID))
  check_region_tables(cell)
  out <- cell[, .(INSPIRE_Europe_buffer_1kmID, x, y, km2,
                  CAPRI_old = CAPRI_NUTS, GLOB_old = GLOB_country, ISO_old = ISO3C, CAPRI_raw)]

  # 1-2. NUTS3: inside polygons from the geometry; outside, nearest inside cell of the giscoR country.
  out[, NUTS3 := cell$NUTS3_raw]
  out[, inside_poly := !is.na(NUTS3)]
  iso_to_n0 <- split(names(NUTS0_TO_ISO3), NUTS0_TO_ISO3)          # e.g. GRC -> EL, OO; SRB -> RS, XK
  inside_n0 <- substr(out$NUTS3, 1, 2)
  for (iso in intersect(unique(out$ISO_old[!out$inside_poly]), names(iso_to_n0))) {
    q <- which(!out$inside_poly & out$ISO_old == iso)
    r <- which(out$inside_poly & inside_n0 %in% iso_to_n0[[iso]])
    if (!length(r)) next
    nn <- FNN::get.knnx(as.matrix(out[r, .(x, y)]), as.matrix(out[q, .(x, y)]), k = 1)
    set(out, q, "NUTS3", out$NUTS3[r][nn$nn.index])
  }
  out[, same_cty := !inside_poly & !is.na(NUTS3)]
  # 2b. Cells whose giscoR country has no NUTS0 (RUS, BLR, UKR, MDA, MAR along the border): nearest cell
  #     with a NUTS3, any country (user 2026-11-29: every 1 km cell of the grid belongs to a NUTS region).
  out[, nearest_any := FALSE]; out[, fill_km := NA_real_]
  q <- which(is.na(out$NUTS3)); r <- which(!is.na(out$NUTS3))
  if (length(q)) {
    nn <- FNN::get.knnx(as.matrix(out[r, .(x, y)]), as.matrix(out[q, .(x, y)]), k = 1)
    set(out, q, "NUTS3", out$NUTS3[r][nn$nn.index[, 1]])
    set(out, q, "nearest_any", TRUE); set(out, q, "fill_km", nn$nn.dist[, 1] / 1000)
  }
  out[, NUTS0 := substr(NUTS3, 1, 2)]
  out[, in_nuts := !is.na(NUTS3)]
  if (!all(out$in_nuts)) stop("cells left without NUTS3 after the fill")
  cat(sprintf("NUTS3: %s cells inside level-3 polygons, %s filled from the nearest cell of their giscoR country, %s from the nearest cell of any country (giscoR country outside NUTS; max %.1f km)\n",
              format(sum(out$inside_poly), big.mark = ","), format(sum(out$same_cty), big.mark = ","),
              format(sum(out$nearest_any), big.mark = ","), if (any(out$nearest_any)) max(out$fill_km, na.rm = TRUE) else 0))

  # 3. ISO3C and GLOB_country from NUTS0 (via host); outside NUTS unchanged.
  out[, host := host_of(NUTS0)]
  out[, ISO3C := fifelse(in_nuts, unname(NUTS0_TO_ISO3[NUTS0]), ISO_old)]
  out[, GLOB_country := fifelse(in_nuts, unname(NUTS0_TO_GLOB[host]), GLOB_old)]

  # 3-4. CAPRI: expected country from the host; keep the geometry's region when its country is right.
  out[, cap_exp := fifelse(NUTS0 %in% NUTS0_NO_CAPRI, NA_character_, unname(NUTS0_TO_CAPRI[host]))]
  out[, CAPRI_NUTS := CAPRI_old]
  out[in_nuts & is.na(cap_exp),
      CAPRI_NUTS := paste0(fifelse(NUTS0 %in% NUTS0_NO_CAPRI, NUTS0, host), NO_CAPRI_SUFFIX)]
  out[, cap_ok := in_nuts & !is.na(cap_exp) & !is.na(CAPRI_old) & substr(CAPRI_old, 1, 2) == cap_exp]
  out[is.na(cap_ok), cap_ok := FALSE]
  for (cc in unique(out[in_nuts & !is.na(cap_exp) & !cap_ok, cap_exp])) {
    q <- which(out$in_nuts & out$cap_exp %in% cc & !out$cap_ok)
    r <- which(out$cap_ok & out$cap_exp == cc)
    if (!length(r)) stop("CAPRI country ", cc, ": no correctly coded cell to take a region from")
    nn <- FNN::get.knnx(as.matrix(out[r, .(x, y)]), as.matrix(out[q, .(x, y)]), k = 1)
    set(out, q, "CAPRI_NUTS", out$CAPRI_NUTS[r][nn$nn.index])
  }
  out[, CAPRI_covered := fifelse(in_nuts, !is.na(cap_exp), !is.na(CAPRI_raw))]

  # Recode log: one row per (column, NUTS0, from, to).
  lg <- rbindlist(list(
    out[, .(column = "ISO3C",        NUTS0, from = ISO_old,   to = ISO3C,        km2)],
    out[, .(column = "GLOB_country", NUTS0, from = GLOB_old,  to = GLOB_country, km2)],
    out[, .(column = "CAPRI_NUTS",   NUTS0, from = CAPRI_old, to = CAPRI_NUTS,   km2)]))
  lg <- lg[!(from == to) | is.na(from) != is.na(to)]
  lg <- lg[, .(cells = .N, km2 = round(sum(km2), 2)), by = .(column, NUTS0, from, to)][order(column, NUTS0, -cells)]

  res <- out[, .(INSPIRE_Europe_buffer_1kmID, NUTS3, NUTS0, NUTS1 = substr(NUTS3, 1, 3),
                 NUTS2 = substr(NUTS3, 1, 4), CAPRI_NUTS, CAPRI_covered, GLOB_country, ISO3C)]
  q <- out[nearest_any == TRUE]
  stats <- list(cells_inside_polygon = sum(out$inside_poly), cells_filled_same_country = sum(out$same_cty),
                cells_filled_nearest_any = nrow(q), km2_filled_nearest_any = round(sum(q$km2), 2),
                nearest_any_km = if (nrow(q)) as.list(setNames(round(quantile(q$fill_km, c(0, .5, .9, .99, 1)), 2),
                                                               c("min", "p50", "p90", "p99", "max"))) else NULL,
                nearest_any_by_iso3c_to_nuts0 = if (nrow(q)) q[, .(cells = .N, km2 = round(sum(km2), 2)), by = .(ISO3C_giscoR = ISO_old, NUTS0)][order(-cells)] else NULL)
  list(cell = res, log = lg, stats = stats)
}

# --- GLOBIOM columns: exact GLOBIOM geometry, plus GLOB_NUTS3 -----------------------------------------
# RULE (decisions 2026-11-27, lringwald):
#   G1. GLOBIOM's country border follows its SimUs, i.e. 5-arcmin cells; NUTS draws it at 1 km. On the
#       strips between the two borders a fragment cannot satisfy both, so the two hierarchies are kept
#       separate and each is exact:
#         NUTS side    : NUTS0-3, CAPRI_NUTS, ISO3C (harmonize_region_columns(), per 1 km cell)
#         GLOBIOM side : GLOB_SimUID and its attributes, GLOB_country, GLOB_LUID, GLOB_REGION59/37 and
#                        the new GLOB_NUTS3 (here, per fragment = 1 km cell x 5-arcmin cell)
#   G2. Every GLOBIOM fragment (TERRA_GLOBIOM) keeps its SimU (the SimU of its 5-arcmin cell, as built).
#       GLOB_country and GLOB_LUID become that SimU's country and LUID (ALLCOUNTRY, ALLCOLROW of
#       data/aux_files/GLOBIOM_full_mapping.rds); ColRow30, altitude, slope, soil and AEZ already are the
#       SimU's (checked). So every SimU and every (country, LUID, AEZ) zone holds exactly its own 5-arcmin
#       cells: no overfill (an earlier draft reassigned border SimUs and overfilled 1,158 SimUs).
#       SimUs coded "NotAccounted" (Montenegro, microstates, slivers) get GLOB_country "NotAccounted" and
#       stay unmodelled, as in GLOBIOM. GLOB_country therefore can vary within a 1 km cell.
#   G3. Fragments outside GLOBIOM (no SimU) take the GLOB_country implied by their NUTS0
#       (harmonize_region_columns()); outside NUTS they keep it.
#   G4. GLOB_NUTS3 is NUTS3 relabelled to follow GLOB_country: NUTS3 where NUTS3's own GLOBIOM country
#       (NUTS0_TO_GLOB of its host NUTS0) equals the fragment's GLOB_country; otherwise the NUTS3 of the
#       nearest 1 km cell whose NUTS3 belongs to that GLOB_country; NA where GLOB_country has no NUTS3
#       (NotAccounted, RussianFed, Morocco, ...). Every GLOB_NUTS3 lies in exactly one GLOB_country.
#       A relabelling farther than GLOB_NUTS3_MAX_M stops the build for review.
GLOB_SIMU_COLS <- c(GLOB_SimUID = "SimUID", GLOB_LUID = "ALLCOLROW", GLOB_ColRow30 = "ColRow30",
                    GLOB_altitude = "AltiClass", GLOB_slope = "SlpClass", GLOB_soil = "SoilClass",
                    GLOB_AEZ = "AezClass")
GLOB_NUTS3_MAX_M <- 25000   # a stop check, not a fallback (border strips are at most one 5-arcmin cell wide)

read_simu_table <- function(f) {
  g <- as.data.table(readRDS(f))
  need <- c(unname(GLOB_SIMU_COLS), "ALLCOUNTRY")
  miss <- setdiff(need, names(g)); if (length(miss)) stop("SimU table ", f, " lacks: ", paste(miss, collapse = ", "))
  g <- g[, need, with = FALSE]
  for (v in need) set(g, j = v, value = as.character(g[[v]]))
  if (anyNA(g$SimUID) || anyDuplicated(g$SimUID)) stop("SimUID missing or duplicated in ", f)
  g
}

# GLOBIOM country implied by a NUTS3 code (NA for NA).
nuts3_glob_country <- function(nuts3) {
  n0 <- substr(nuts3, 1, 2); out <- unname(NUTS0_TO_GLOB[host_of(n0)]); out[is.na(nuts3)] <- NA_character_; out
}

# frag: one row per fragment with INSPIRE_Europe_buffer_1kmID, x, y, km2, NUTS3 (new), GLOB_country
# (NUTS-implied, from harmonize_region_columns()), TERRA_GLOBIOM and names(GLOB_SIMU_COLS). Returns
# list(frag = GLOB_country, GLOB_LUID, GLOB_NUTS3 in the input row order, log, stats).
harmonize_globiom_columns <- function(frag, simu) {
  need <- c("INSPIRE_Europe_buffer_1kmID", "x", "y", "km2", "NUTS3", "GLOB_country", "TERRA_GLOBIOM", names(GLOB_SIMU_COLS))
  stopifnot(all(need %in% names(frag)))
  f <- frag[, need, with = FALSE]
  for (v in c("NUTS3", "GLOB_country", names(GLOB_SIMU_COLS))) set(f, j = v, value = as.character(f[[v]]))
  f[, .r := .I]
  attr_cols <- setdiff(names(GLOB_SIMU_COLS), c("GLOB_SimUID", "GLOB_LUID"))
  st <- simu[, c("SimUID", "ALLCOUNTRY", "ALLCOLROW", unname(GLOB_SIMU_COLS[attr_cols])), with = FALSE]
  setnames(st, c("GLOB_SimUID", "s_cty", "s_luid", paste0("s_", attr_cols)))
  t <- st[f[TERRA_GLOBIOM %in% TRUE], on = "GLOB_SimUID"]
  if (anyNA(t$s_cty)) stop(sum(is.na(t$s_cty)), " GLOBIOM fragments carry a SimUID missing from the SimU table")
  for (v in attr_cols) {   # joined by SimUID when the mapping was built; anything else is a defect
    n <- sum(t[[v]] != t[[paste0("s_", v)]])
    if (n) stop(n, " GLOBIOM fragments: ", v, " differs from the SimU table for their own SimU")
  }
  # G2 / G3
  out <- f[, .(.r, x, y, km2, NUTS3, GLOB_country_nuts = GLOB_country, GLOB_country, GLOB_LUID)]
  set(out, i = t$.r, j = "GLOB_country", value = t$s_cty)
  set(out, i = t$.r, j = "GLOB_LUID", value = t$s_luid)
  out[, terra := f$TERRA_GLOBIOM %in% TRUE]
  # G4
  out[, n3_cty := nuts3_glob_country(NUTS3)]
  out[, GLOB_NUTS3 := fifelse(!is.na(n3_cty) & n3_cty == GLOB_country, NUTS3, NA_character_)]
  out[, dist_m := NA_real_]
  cell_n3 <- unique(out[!is.na(NUTS3), .(x, y, NUTS3, n3_cty)])
  for (cc in intersect(unique(out[is.na(GLOB_NUTS3), GLOB_country]), unique(cell_n3$n3_cty))) {
    q <- which(is.na(out$GLOB_NUTS3) & out$GLOB_country == cc)
    don <- cell_n3[n3_cty == cc]
    nn <- FNN::get.knnx(as.matrix(don[, .(x, y)]), as.matrix(out[q, .(x, y)]), k = 1)
    set(out, q, "dist_m", nn$nn.dist[, 1])
    set(out, q, "GLOB_NUTS3", don$NUTS3[nn$nn.index[, 1]])
  }
  far <- out[dist_m > GLOB_NUTS3_MAX_M]
  if (nrow(far)) {
    print(far[, .(fragments = .N, km2 = round(sum(km2), 2), max_km = round(max(dist_m) / 1000, 1)), by = .(NUTS3, GLOB_country)])
    stop("GLOB_NUTS3 relabelled farther than ", GLOB_NUTS3_MAX_M, " m (see above): review before building")
  }
  # Log and stats
  n0 <- substr(out$NUTS3, 1, 2)
  lg <- rbindlist(list(
    out[GLOB_country != GLOB_country_nuts, .(column = "GLOB_country (GLOBIOM vs NUTS-implied)", NUTS0 = substr(NUTS3, 1, 2),
                                             from = GLOB_country_nuts, to = GLOB_country, id = .r, km2)],
    out[terra == TRUE & GLOB_LUID != f$GLOB_LUID[.r], .(column = "GLOB_LUID (SimU LUID vs LUID_CTY)", NUTS0 = substr(NUTS3, 1, 2),
                                                       from = f$GLOB_LUID[.r], to = GLOB_LUID, id = .r, km2)],
    out[!is.na(NUTS3) & (is.na(GLOB_NUTS3) | GLOB_NUTS3 != NUTS3), .(column = "GLOB_NUTS3 (vs NUTS3)", NUTS0 = substr(NUTS3, 1, 2),
                                                                    from = NUTS3, to = fifelse(is.na(GLOB_NUTS3), "<none>", GLOB_NUTS3), id = .r, km2)]))
  lg <- lg[, .(cells = .N, km2 = round(sum(km2), 2)), by = .(column, NUTS0, from, to)][order(column, NUTS0, -km2)]
  setnames(lg, "cells", "fragments")
  strips <- out[GLOB_country != GLOB_country_nuts, .(km2 = round(sum(km2), 2)), by = .(NUTS_country = GLOB_country_nuts, GLOBIOM_country = GLOB_country)][order(-km2)]
  cm <- unique(data.table(f = frag$INSPIRE_Europe_buffer_1kmID[out$.r], g = out$GLOB_country))   # vectorised: no per-group uniqueN
  cells_multi <- uniqueN(cm$f[duplicated(cm$f)])
  relab <- out[!is.na(dist_m)]
  stats <- list(globiom_fragments = sum(out$terra), globiom_km2 = round(out[terra == TRUE, sum(km2)], 2),
                strip_km2 = round(sum(strips$km2), 2), strips_by_country_pair = strips,
                luid_changed_km2 = round(out[terra == TRUE & GLOB_LUID != f$GLOB_LUID[.r], sum(km2)], 2),
                glob_nuts3_relabelled_km2 = round(sum(relab$km2), 2),
                glob_nuts3_relabel_max_km = if (nrow(relab)) round(max(relab$dist_m) / 1000, 2) else 0,
                glob_nuts3_none_km2 = round(out[is.na(GLOB_NUTS3) & !is.na(NUTS3), sum(km2)], 2),
                cells_with_several_glob_country = cells_multi, stop_bound_m = GLOB_NUTS3_MAX_M)
  cat(sprintf("GLOBIOM: %s fragments keep their SimU; GLOB_country differs from the NUTS-implied country on %s km2 (border strips); GLOB_LUID set to the SimU's LUID on %s km2; GLOB_NUTS3 relabelled on %s km2 (max %.1f km), none on %s km2; %s cells have more than one GLOB_country\n",
              format(stats$globiom_fragments, big.mark = ","), format(round(stats$strip_km2), big.mark = ","),
              format(round(stats$luid_changed_km2), big.mark = ","), format(round(stats$glob_nuts3_relabelled_km2), big.mark = ","),
              stats$glob_nuts3_relabel_max_km, format(round(stats$glob_nuts3_none_km2), big.mark = ","), format(cells_multi, big.mark = ",")))
  setorder(out, .r)
  list(frag = out[, .(GLOB_country, GLOB_LUID, GLOB_NUTS3)], log = lg, stats = stats)
}

# Area report against GLOBIOM's own 5-arcmin SimU raster (gross ellipsoidal cell area per SimU, an upper
# bound of GLOBIOM's land area). frag: fragments with GLOB_country, GLOB_SimUID, GLOB_LUID, GLOB_AEZ,
# TERRA_GLOBIOM and area_km2 (GLOB_5arcminID_area_km2, NA as 0).
globiom_area_report <- function(frag, simu, simu_raster) {
  r <- terra::rast(simu_raster)
  if (!terra::is.lonlat(r)) stop("SimU raster is not in geographic coordinates: ", simu_raster)
  z <- as.data.table(terra::zonal(terra::cellSize(r, unit = "km"), r, fun = "sum"))
  setnames(z, c("GLOB_SimUID", "raster_km2")); z[, GLOB_SimUID := as.character(GLOB_SimUID)]
  g <- frag[TERRA_GLOBIOM %in% TRUE]
  sm <- z[g[, .(mapped_km2 = sum(area_km2)), by = .(GLOB_SimUID = as.character(GLOB_SimUID))], on = "GLOB_SimUID"]
  if (anyNA(sm$raster_km2)) stop(sum(is.na(sm$raster_km2)), " mapped SimUs are not in the SimU raster")
  sm[, ratio := mapped_km2 / raster_km2]
  st <- simu[, .(GLOB_SimUID = SimUID, GLOB_country = ALLCOUNTRY, GLOB_LUID = ALLCOLROW, GLOB_AEZ = AezClass)][z, on = "GLOB_SimUID", nomatch = 0]
  zt <- st[, .(raster_km2 = sum(raster_km2)), by = .(GLOB_country, GLOB_LUID, GLOB_AEZ)]
  zm <- zt[g[, .(mapped_km2 = sum(area_km2)), by = .(GLOB_country = as.character(GLOB_country), GLOB_LUID = as.character(GLOB_LUID),
                                                     GLOB_AEZ = as.character(GLOB_AEZ))], on = .(GLOB_country, GLOB_LUID, GLOB_AEZ)]
  zm[, ratio := mapped_km2 / raster_km2]
  smry <- function(x) list(n = nrow(x), n_over_0.1pct = x[ratio > 1.001, .N],
                           excess_km2 = round(x[, sum(pmax(0, mapped_km2 - raster_km2), na.rm = TRUE)], 1),
                           not_in_globiom = x[is.na(raster_km2), .N], max_ratio = round(max(x$ratio, na.rm = TRUE), 4))
  out <- list(simu = sm[order(-ratio)], zone = zm[order(-ratio)], summary = list(simu = smry(sm), zone = smry(zm)))
  cat(sprintf("GLOBIOM area vs SimU raster: %d of %d SimUs and %d of %d (country, LUID, AEZ) zones above their raster area (max ratio %.4f / %.4f); zones not in GLOBIOM: %d\n",
              out$summary$simu$n_over_0.1pct, nrow(sm), out$summary$zone$n_over_0.1pct, nrow(zm),
              out$summary$simu$max_ratio, out$summary$zone$max_ratio, out$summary$zone$not_in_globiom))
  out
}

# frag: fragments after harmonization with GLOB_country, GLOB_NUTS3, TERRA_GLOBIOM, GLOB_SimUID, GLOB_LUID.
check_globiom_consistency <- function(frag, simu) {
  st <- simu[, .(GLOB_SimUID = SimUID, s_cty = ALLCOUNTRY, s_luid = ALLCOLROW)]
  t <- st[frag[TERRA_GLOBIOM %in% TRUE, .(GLOB_SimUID = as.character(GLOB_SimUID), GLOB_LUID = as.character(GLOB_LUID),
                                          GLOB_country = as.character(GLOB_country))], on = "GLOB_SimUID"]
  if (anyNA(t$s_cty)) stop("GLOBIOM fragments with a SimUID missing from the SimU table")
  n <- t[GLOB_LUID != s_luid, .N]; if (n) stop(n, " GLOBIOM fragments: GLOB_LUID is not their SimU's LUID")
  n <- t[GLOB_country != s_cty, .N]; if (n) stop(n, " GLOBIOM fragments: GLOB_country is not their SimU's country")
  g <- frag[!is.na(GLOB_NUTS3) & GLOB_NUTS3 != "GLOB_NA", .(GLOB_NUTS3 = as.character(GLOB_NUTS3), GLOB_country = as.character(GLOB_country))]
  n <- g[, uniqueN(GLOB_country), by = GLOB_NUTS3][V1 > 1, .N]; if (n) stop(n, " GLOB_NUTS3 regions span more than one GLOB_country")
  n <- g[nuts3_glob_country(GLOB_NUTS3) != GLOB_country, .N]; if (n) stop(n, " fragments: GLOB_NUTS3 belongs to another GLOB_country")
  cat("GLOBIOM checks passed: GLOB_country and GLOB_LUID are their SimU's; every GLOB_NUTS3 lies in one GLOB_country, its own\n")
  invisible(TRUE)
}

# --- Acceptance checks -------------------------------------------------------------------------------
# rc: result$cell joined with km2. Stops on any violation; returns the per-NUTS3 table.
check_region_consistency <- function(rc) {
  per <- rc[!is.na(NUTS3), .(nCAP = uniqueN(substr(CAPRI_NUTS, 1, 2)), nGLOB = uniqueN(GLOB_country),
                             nISO = uniqueN(ISO3C)), by = NUTS3]
  bad <- per[nCAP != 1 | nGLOB != 1 | nISO != 1]
  cat(sprintf("NUTS3 regions inside NUTS coverage: %d; with more than one CAPRI country / GLOB_country / ISO3C: %d / %d / %d\n",
              nrow(per), sum(per$nCAP != 1), sum(per$nGLOB != 1), sum(per$nISO != 1)))
  if (nrow(bad)) { print(bad); stop("region columns are not unique within NUTS3") }
  non_nuts_glob <- c("RussianFed", "Ukraine", "Belarus", "MoldovaRep", "Morocco", "NotAccounted")
  x <- rc[!is.na(NUTS3) & GLOB_country %in% non_nuts_glob, .N]
  if (x) stop(x, " NUTS cells carry a non-NUTS GLOB_country")
  uk_hosts <- c("UK", names(NUTS0_HOST)[NUTS0_HOST == "UK"])
  x <- rc[!is.na(NUTS3) & substr(CAPRI_NUTS, 1, 2) == "UK" & !NUTS0 %in% uk_hosts, .N]
  if (x) stop(x, " NUTS cells outside the UK carry a CAPRI UK code")
  x <- rc[!is.na(NUTS3) & NUTS0 %in% NUTS0_NO_CAPRI &
            (CAPRI_NUTS != paste0(NUTS0, NO_CAPRI_SUFFIX) | CAPRI_covered %in% TRUE), .N]
  if (x) stop(x, " cells of ", paste(NUTS0_NO_CAPRI, collapse = "/"), " without their own <NUTS0>_noCAPRI code")
  cat("Checks passed: one CAPRI country, GLOB_country and ISO3C per NUTS3; no non-NUTS GLOB_country and no stray CAPRI UK inside NUTS coverage;",
      paste(NUTS0_NO_CAPRI, collapse = "/"), "coded <NUTS0>_noCAPRI\n")
  invisible(per)
}
