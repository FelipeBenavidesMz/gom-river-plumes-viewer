# ==============================================================================
# GoM Plumes Viewer - daily river plumes (distal and proximal), Gulf of Maine 2002-2023
# Reads the NetCDF in 03_Plumes_fvcom directly (variable plume_class: -1 no data / outside domain, 0 no plume, 1 distal, 2 proximal; distal extent = class >= 1)
# Optional: tables/domain_discharge_daily.csv (from 05_caudal_indice_dominio.py) adds river discharge on a right axis of the area plot
# Optional: 04_Shapefiles/07_Precipitation/total_precipitation.csv (from 05_Codes_Precipitation/01)
#           adds basin precipitation as a hyetograph hanging from the top of the series plot
# Requires: shiny, bslib, leaflet (>= 2.2.0), terra, ncdf4, sf, htmlwidgets
#
# PATHS: this file contains no machine-specific path. The app folder is derived from
#        app.R itself (not from getwd()), and the mother folder (GoM_LOBSTER_PLUMES) is
#        resolved in 5 steps: GOM_MOTHER -> climb from the app -> MOTHER_HINTS ->
#        bounded search under ~ and /Volumes -> data/ only (deployed). It works the same
#        on any Mac, with OneDrive mounted under any name, or on shinyapps.io.
# Run:   shiny::runApp("<wherever>/GoM_LOBSTER_PLUMES/02_Apps/APP_GoM_Plumes_Viewer")
#        or open APP_GoM_Plumes_Viewer.Rproj and press "Run App".
#        Fastest per machine: set GOM_MOTHER in ~/.Renviron.
#
# DATA FILE NAMES: the English names below are the current ones. pick_file() still accepts
#        the previous Spanish names, so the app keeps working while the rename is rolled
#        out across the pipeline scripts. Column names inside the CSVs are unchanged.
#
# Layout: sidebar = scene controls only | Layers = dropdown on the map (top right) | under the map: VALIDATION section with
#         (1) model salinity vs NERACOOS buoys, (2) plume area vs river discharge (series + correlation strip) and
#         (3) model salinity vs OLCI turbidity without thresholds, read from 08_Validation_TSM/ | "About" = top bar
# ==============================================================================
library(shiny); library(bslib); library(leaflet); library(terra); library(ncdf4); library(sf)
invisible(try(Sys.setlocale("LC_TIME", "C"), silent = TRUE))      # English month/day names

# ---- CONTROL PANEL (edit here) ----------------------------------------------------------
LOGO_HEIGHT_PX <- 74     # height of the two institutional logos at the top of the sidebar (px); width follows the image
LOGO_GAP_PX    <- 14     # horizontal space between the two logos (px)
PREFER_BUNDLE  <- TRUE   # TRUE: if data/plumes_light.nc exists, use it (light, does not load the full NetCDF)
# FALSE: always use the full NetCDF from the mother folder
PRECIP_UNIT    <- "mm"   # precipitation unit: "mm" (mm/day) | "hm3" (hm3/day) | "m3s" (equivalent m3/s)
PRECIP_BAND    <- 0.28   # fraction of the plot height reserved at the top for the hyetograph

# --- Locating the mother folder (GoM_LOBSTER_PLUMES) ---
MOTHER_MARK   <- "03_Plumes_fvcom"        # folder that identifies the mother (if it exists, that is it)
MOTHER_NAME   <- "GoM_LOBSTER_PLUMES"     # name of the mother folder (only for the step 4 search)
MOTHER_UP     <- 6                        # levels to climb from the app folder (2 is enough; 6 is generous)
MOTHER_SEARCH <- TRUE                     # if climbing fails, search under MOTHER_ROOTS (OneDrive mounted under another name)
MOTHER_ROOTS  <- c("~", "~/Documents", "~/Desktop", "~/Library/CloudStorage", "/Volumes")
MOTHER_DEPTH  <- 5                        # wildcard levels under each root (bounded search, not recursive)
MOTHER_HINTS  <- character(0)             # explicit absolute paths, tried before searching. LEAVE EMPTY in the repo.
#
# Emergency exit (takes priority over everything): the GOM_MOTHER environment variable.
# Easiest is to set it once per machine in ~/.Renviron:
#     GOM_MOTHER=/Users/<user>/.../GoM_LOBSTER_PLUMES
# Start-up is then immediate and no search is needed.

# ---- Paths: automatic detection (do not edit) -------------------------------------------
# APP FOLDER:    (1) app.R itself (source / srcref / Rscript)
#                (2) getwd() (set by shiny::runApp and the RStudio "Run App" button)
#   A candidate is accepted only if it contains app.R / ui.R / server.R: a wrong getwd() no longer wins.
# MOTHER FOLDER: (1) GOM_MOTHER · (2) climb from the app folder · (3) MOTHER_HINTS ·
#                (4) bounded search under MOTHER_ROOTS · (5) nothing -> deployed, data/ only
# Two data modes:
#  (A) PORTABLE / DEPLOYED: "data/" next to app.R with the light NetCDF, the area table and the shapefiles
#      (built by 06_make_viewer_bundle.py). This is what shinyapps.io or any other machine uses.
#  (B) FULL LOCAL: no data/ (or PREFER_BUNDLE = FALSE) -> full NetCDF from the mother folder.

app_dir_guess <- function() {
  cand <- character(0)
  for (i in rev(seq_len(sys.nframe()))) {                 # (1a) file executed with source()
    of <- sys.frame(i)$ofile
    if (!is.null(of) && nzchar(of)) { cand <- c(cand, dirname(of)); break }
  }
  sd <- tryCatch(utils::getSrcDirectory(app_dir_guess), error = function(e) character(0))   # (1b) srcref
  if (length(sd) && !is.na(sd[1]) && nzchar(sd[1])) cand <- c(cand, sd[1])
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)                   # (1c) Rscript
  if (length(fa)) cand <- c(cand, dirname(sub("^--file=", "", fa[1])))
  cand <- c(cand, getwd())                                                                  # (2) wd
  cand <- unique(normalizePath(path.expand(cand), mustWork = FALSE))
  cand <- cand[nzchar(cand) & !is.na(cand)]
  looks_app <- vapply(cand, function(d) any(file.exists(file.path(d, c("app.R", "ui.R", "server.R")))), logical(1))
  if (any(looks_app)) cand[which(looks_app)[1]] else cand[length(cand)]
}

valid_mother <- function(d) {
  if (is.null(d) || !length(d) || is.na(d[1]) || !nzchar(d[1])) return(FALSE)
  dir.exists(file.path(path.expand(d[1]), MOTHER_MARK))
}

mother_up <- function(start, up) {                        # climb looking for MOTHER_MARK
  d <- normalizePath(path.expand(start), mustWork = FALSE)
  for (i in seq_len(up)) {
    if (valid_mother(d)) return(d)
    p <- dirname(d); if (identical(p, d)) break
    d <- p
  }
  NA_character_
}

mother_search <- function() {                             # bounded search: root/*/*/.../MOTHER_NAME
  pats <- unlist(lapply(path.expand(MOTHER_ROOTS), function(r)
    vapply(0:MOTHER_DEPTH, function(k) file.path(r, paste0(strrep("*/", k), MOTHER_NAME)), "")))
  hits <- unique(unlist(lapply(pats, Sys.glob)))
  hits <- hits[dir.exists(hits)]
  hits <- hits[vapply(hits, valid_mother, logical(1))]
  if (length(hits)) normalizePath(hits[1], mustWork = FALSE) else NA_character_
}

# Returns the English file name when it exists, otherwise the previous Spanish one.
# This keeps the app working while the rename is rolled out across the pipeline;
# once every script writes the English name, the second argument can be dropped.
pick_file <- function(dir, new_name, old_name) {
  a <- file.path(dir, new_name); if (file.exists(a)) return(a)
  b <- file.path(dir, old_name); if (file.exists(b)) return(b)
  a                                                       # neither: return the new name (used in messages)
}

APP_DIR  <- app_dir_guess()
DATA_DIR <- file.path(APP_DIR, "data")
if (!any(file.exists(file.path(APP_DIR, c("app.R", "ui.R", "server.R")))))
  message("[paths] WARNING: ", APP_DIR, " does not look like the app folder (no app.R). ",
    "Launch it with shiny::runApp('<path>/02_Apps/APP_GoM_Plumes_Viewer').")

MOTHER <- NA_character_
tried  <- character(0)

env_mother <- path.expand(Sys.getenv("GOM_MOTHER", unset = ""))          # (1)
if (nzchar(env_mother)) {
  tried <- c(tried, paste0("GOM_MOTHER = ", env_mother))
  if (valid_mother(env_mother)) MOTHER <- normalizePath(env_mother, mustWork = FALSE)
  else message("[paths] GOM_MOTHER ignored (it does not contain ", MOTHER_MARK, "): ", env_mother)
}
if (is.na(MOTHER)) {                                                     # (2)
  tried  <- c(tried, paste0("climbing ", MOTHER_UP, " levels from ", APP_DIR))
  MOTHER <- mother_up(APP_DIR, MOTHER_UP)
}
if (is.na(MOTHER) && length(MOTHER_HINTS)) {                             # (3)
  tried <- c(tried, paste0("MOTHER_HINTS: ", paste(MOTHER_HINTS, collapse = " | ")))
  ok <- vapply(MOTHER_HINTS, valid_mother, logical(1))
  if (any(ok)) MOTHER <- normalizePath(path.expand(MOTHER_HINTS[which(ok)[1]]), mustWork = FALSE)
}
if (is.na(MOTHER) && isTRUE(MOTHER_SEARCH)) {                            # (4)
  tried  <- c(tried, paste0("searching for '", MOTHER_NAME, "' up to ", MOTHER_DEPTH,
    " levels under: ", paste(MOTHER_ROOTS, collapse = ", ")))
  MOTHER <- mother_search()
  if (!is.na(MOTHER)) {
    Sys.setenv(GOM_MOTHER = MOTHER)
    message("[paths] mother folder found by search. For an immediate start on this machine, add to ~/.Renviron:\n",
      "        GOM_MOTHER=", MOTHER)
  }
}

HAS_BUNDLE <- file.exists(file.path(DATA_DIR, "plumes_light.nc"))
if (HAS_BUNDLE && (PREFER_BUNDLE || is.na(MOTHER))) {
  NC_FILE   <- file.path(DATA_DIR, "plumes_light.nc")
  AREAS_CSV <- pick_file(DATA_DIR, "common_domain_summary.csv", "resumen_dominio_comun.csv")
  Q_CSV     <- pick_file(DATA_DIR, "domain_discharge_daily.csv", "caudal_dominio_diario.csv")
  P_CSV     <- file.path(DATA_DIR, "total_precipitation.csv")
  SHP       <- file.path(DATA_DIR, "shp")
} else {
  if (is.na(MOTHER)) stop(
    "Cannot find the mother folder (the one containing ", MOTHER_MARK, "), and there is no bundle at:\n  ",
    file.path(DATA_DIR, "plumes_light.nc"), "\nTried:\n  - ", paste(tried, collapse = "\n  - "),
    "\nOptions:\n",
    "  1) Launch with shiny::runApp('<path>/02_Apps/APP_GoM_Plumes_Viewer').\n",
    "  2) Set GOM_MOTHER in ~/.Renviron to the path of ", MOTHER_NAME, " and restart R.\n",
    "  3) Fill MOTHER_HINTS in the CONTROL PANEL.\n",
    "  4) Build the bundle with 06_make_viewer_bundle.py and leave it in ", DATA_DIR, ".",
    call. = FALSE)
  PLUMES  <- file.path(MOTHER, MOTHER_MARK)
  SHP     <- file.path(MOTHER, "04_Shapefiles")
  NC_FILE <- sort(list.files(PLUMES, pattern = "^GoM_river_plumes_daily_.*\\.nc$", full.names = TRUE), decreasing = TRUE)[1]
  if (is.na(NC_FILE)) stop("No GoM_river_plumes_daily_*.nc in ", PLUMES, call. = FALSE)
  AREAS_CSV <- pick_file(file.path(PLUMES, "tables"), "common_domain_summary.csv", "resumen_dominio_comun.csv")
  Q_CSV     <- pick_file(file.path(PLUMES, "tables"), "domain_discharge_daily.csv", "caudal_dominio_diario.csv")
  P_CSV     <- file.path(MOTHER, "04_Shapefiles", "07_Precipitation", "total_precipitation.csv")
}
# Precipitation is recent: if the bundle does not carry it yet, take it from the mother
# folder and copy it into data/ so the deployment has it (same as the validation tables).
if (!file.exists(P_CSV) && !is.na(MOTHER)) {
  p_mother <- file.path(MOTHER, "04_Shapefiles", "07_Precipitation", "total_precipitation.csv")
  if (file.exists(p_mother)) {
    if (dir.exists(DATA_DIR)) try(file.copy(p_mother, file.path(DATA_DIR, "total_precipitation.csv"), overwrite = TRUE), silent = TRUE)
    P_CSV <- if (file.exists(file.path(DATA_DIR, "total_precipitation.csv"))) file.path(DATA_DIR, "total_precipitation.csv") else p_mother
  }
}
message("[paths] app     = ", APP_DIR)
message("[paths] mother  = ", if (is.na(MOTHER)) "(not found: deployed mode / data/ only)" else MOTHER)
message("[paths] NetCDF  = ", NC_FILE,
  if (file.exists(NC_FILE)) paste0("  (", format(round(file.size(NC_FILE) / 1e6), big.mark = ","), " MB)") else "  (DOES NOT EXIST)")
message("[paths] rainfall = ", if (file.exists(P_CSV)) P_CSV else paste0("(not found) ", P_CSV))

# ---- Institutional logos (shown at the top of the sidebar, above DATE) --------------------------------------------
# 06_Logo (mother folder) is the source of truth: the app looks there FIRST, so replacing a file in 06_Logo is enough.
# Order: 06_Logo (mother folder) -> data/logo (deployed bundle) -> www/logo.
# Each logo is found by name ("gmri", "northeastern"; png/jpg/svg/webp, any case).
# When the app runs from a data/ bundle with the mother folder available, data/logo is kept in sync with 06_Logo
# (a changed file is copied again and old copies of the same logo are removed), so shinyapps.io always gets the current images.
LOGO_DIRS <- unique(c(if (!is.na(MOTHER)) file.path(MOTHER, "06_Logo"),
  file.path(DATA_DIR, "logo"),
  file.path(APP_DIR, "www", "logo")))
logo_files <- function(d, key) {
  f <- list.files(d, pattern = "\\.(png|jpe?g|svg|webp)$", ignore.case = TRUE, full.names = TRUE)
  f[grepl(key, basename(f), ignore.case = TRUE)]
}
find_logo <- function(key) {
  for (d in LOGO_DIRS[dir.exists(LOGO_DIRS)]) { f <- logo_files(d, key); if (length(f)) return(normalizePath(f[1])) }
  NA_character_
}
LOGO_KEYS  <- c(GMRI = "gmri", Northeastern = "northeastern")
LOGO_PATHS <- vapply(LOGO_KEYS, find_logo, "")
BUNDLE_LOGO <- normalizePath(file.path(DATA_DIR, "logo"), mustWork = FALSE)
if (dir.exists(DATA_DIR)) for (k in names(LOGO_PATHS)) {          # keep data/logo in sync with 06_Logo (for deployment)
  p <- LOGO_PATHS[[k]]
  if (is.na(p) || dirname(p) == BUNDLE_LOGO) next
  try({
    dir.create(BUNDLE_LOGO, showWarnings = FALSE)
    old <- logo_files(BUNDLE_LOGO, LOGO_KEYS[[k]]); dst <- file.path(BUNDLE_LOGO, basename(p))
    same <- file.exists(dst) && identical(unname(tools::md5sum(dst)), unname(tools::md5sum(p)))
    if (!same) { file.remove(old[file.exists(old)]); file.copy(p, dst, overwrite = TRUE); message("[logo] ", k, ": data/logo updated from ", p) }
  }, silent = TRUE)
}
png_size <- function(p) {                                        # width x height from the PNG header (no extra package)
  b <- tryCatch(readBin(p, "raw", 24), error = function(e) raw(0))
  if (length(b) < 24 || !identical(b[2:4], charToRaw("PNG"))) return(NULL)
  c(sum(as.integer(b[17:20]) * 256^(3:0)), sum(as.integer(b[21:24]) * 256^(3:0)))
}
for (k in names(LOGO_PATHS)) if (!is.na(LOGO_PATHS[[k]])) {
  sz <- png_size(LOGO_PATHS[[k]])
  if (!is.null(sz)) message(sprintf("[logo] %s: %d x %d px%s", k, sz[1], sz[2],
    if (sz[1] < 500 && sz[2] < 200) "  -> low resolution: it will look small/blurry; use a version >= 600 px wide (or an SVG)" else ""))
}
LOGO_SRC <- character(0)                                          # one URL prefix per logo (they may live in different folders)
for (k in names(LOGO_PATHS)) if (!is.na(LOGO_PATHS[[k]])) {
  addResourcePath(paste0("logo_", tolower(k)), dirname(LOGO_PATHS[[k]]))
  ver <- substr(unname(tools::md5sum(LOGO_PATHS[[k]])), 1, 8)      # "?v=" changes when the image changes -> the browser never shows a cached old logo
  LOGO_SRC[k] <- paste0("logo_", tolower(k), "/", URLencode(basename(LOGO_PATHS[[k]])), "?v=", ver)
  message("[logo] ", k, " served from: ", LOGO_PATHS[[k]])
}

# ---- NetCDF: axes and dates ---------------------------------------------------------------
nc     <- nc_open(NC_FILE)
LON    <- ncvar_get(nc, "lon"); LAT <- ncvar_get(nc, "lat")
TIME   <- ncvar_get(nc, "time")
ORIGIN <- as.Date(sub(" .*", "", sub("days since ", "", ncatt_get(nc, "time", "units")$value)))
DATES  <- as.Date(format(ORIGIN + TIME))                       # whole days (safe to compare with the calendar)
NX <- length(LON); NY <- length(LAT); DX <- abs(diff(LON[1:2])); DY <- abs(diff(LAT[1:2]))
EXT <- ext(min(LON) - DX/2, max(LON) + DX/2, min(LAT) - DY/2, max(LAT) + DY/2)
CELL_KM2 <- DX * 111.32 * cos(pi * mean(LAT) / 180) * DY * 110.57       # approximate cell area (only used if the area table is missing)
YEARS  <- sort(unique(as.integer(format(DATES, "%Y"))))
MONTHS <- setNames(sprintf("%02d", 1:12), month.name)
fmt_date <- function(d) sprintf("%d %s %d", as.integer(format(d, "%d")), month.abb[as.integer(format(d, "%m"))], as.integer(format(d, "%Y")))
fmt_month <- function(d) sprintf("%s %d", month.name[as.integer(format(d, "%m"))], as.integer(format(d, "%Y")))
START <- max(DATES[format(DATES, "%m-%d") == "12-01"])            # the app opens on 1 December of the last year
NO_DATA <- setdiff(seq(min(DATES), max(DATES), by = "day"), DATES)   # days missing in the NetCDF (greyed out in the calendar)
NO_DATA <- if (length(NO_DATA)) as.Date(NO_DATA, origin = "1970-01-01") else NULL

AREAS <- if (file.exists(AREAS_CSV)) { a <- read.csv(AREAS_CSV); a$fecha <- as.Date(a$fecha); a } else NULL

# ---- River discharge (optional) -------------------------------------------------------------------------
# domain_discharge_daily.csv comes from 05_caudal_indice_dominio.py (daily, same UTC day as the plume product):
#   q_total_m3s = sum of the core gauges that drain to the study area (m3/s);  q_rel = mean of Q / station mean (dimensionless)
# Everything is aligned to DATES, so a day without discharge is simply NA.
QD <- if (file.exists(Q_CSV)) {
  q <- read.csv(Q_CSV); q$fecha <- as.Date(q$fecha); i <- match(DATES, q$fecha)
  data.frame(date = DATES, q_total = q$q_total_m3s[i], q_rel = q$q_rel[i])
} else NULL
HAS_Q <- !is.null(QD) && !is.null(AREAS) && any(is.finite(QD$q_total))
Q_NAME <- c(q_total = "Sum of core gauges (m³/s)", q_rel = "Relative index (× station mean)")
# Discharge series used everywhere (plot, value box, correlation):
#   smooth_d = trailing mean over the day and the previous (smooth_d - 1) days (a plume integrates recent discharge)
#   lag_d    = the value shown at day t is the discharge of day t - lag_d (river leads the plume)
q_series <- function(metric, smooth_d = 1, lag_d = 0) {
  x <- QD[[metric]]
  if (smooth_d > 1) x <- as.numeric(stats::filter(x, rep(1 / smooth_d, smooth_d), sides = 1))
  if (lag_d > 0) x <- c(rep(NA_real_, lag_d), head(x, -lag_d))
  x
}
# ---- Basin precipitation (optional) ----------------------------------------------------------------------
# total_precipitation.csv comes from 01_Codes/05_Codes_Precipitation/01_precipitacion_total_dominio.R:
# areal mean over the drainage basin of the study coast, from a FIXED GHCNd network (Thiessen weights),
# so the series carries no trend coming from the station network changing over time.
#   p_mm_ghcnd = mm/day   p_hm3_ghcnd = volume hm3/day   p_m3s_ghcnd = the same volume as m3/s
# Not a sum of station totals: that sum grows with the number of stations and is not a physical quantity.
PD <- if (file.exists(P_CSV)) {
  p <- read.csv(P_CSV); p$fecha <- as.Date(p$fecha); i <- match(DATES, p$fecha)
  g <- function(n) if (n %in% names(p)) suppressWarnings(as.numeric(p[[n]]))[i] else rep(NA_real_, length(DATES))
  data.frame(date = DATES, p_mm = g("p_mm_ghcnd"), p_hm3 = g("p_hm3_ghcnd"), p_m3s = g("p_m3s_ghcnd"), n_stations = g("n_estaciones"))
} else NULL
P_COL   <- c(mm = "p_mm",   hm3 = "p_hm3",   m3s = "p_m3s")[[PRECIP_UNIT]]
P_SHORT <- c(mm = "mm/day", hm3 = "hm³/day", m3s = "m³/s")[[PRECIP_UNIT]]
HAS_P   <- !is.null(PD) && any(is.finite(PD[[P_COL]]))
p_series <- function(smooth_d = 1, lag_d = 0) {
  x <- PD[[P_COL]]
  if (smooth_d > 1) x <- as.numeric(stats::filter(x, rep(1 / smooth_d, smooth_d), sides = 1))
  if (lag_d > 0) x <- c(rep(NA_real_, lag_d), head(x, -lag_d))
  x
}

HAS_CORR <- !is.null(AREAS) && (HAS_Q || HAS_P)
if (HAS_CORR) {
  A_D <- AREAS$area_distal_km2[match(DATES, AREAS$fecha)]
  PER <- list(GOM3 = DATES <= as.Date("2016-12-31"), NECOFS = DATES >= as.Date("2017-01-01"))   # the two FVCOM meshes are not mixed
}
rho <- function(x, a, per) {                       # Spearman rank correlation and n (NA if fewer than 30 pairs)
  ok <- per & is.finite(x) & is.finite(a)
  if (sum(ok) < 30) return(c(NA_real_, sum(ok)))
  c(suppressWarnings(cor(x[ok], a[ok], method = "spearman")), sum(ok))
}

# ---- Validation of salinity with NERACOOS buoys (optional) ----------------------------------------------
# Tables written by 01_Codes/01_Codes_Plumes_Viewer/03_validar_boyas.ipynb in 03_Plumes_fvcom/validation_buoys/:
#   buoy_validation_by_period.csv (metrics per buoy and mesh period) and buoy_validation_pairs.csv (daily FVCOM vs buoy pairs).
# Mother folder first; when the app runs from a data/ bundle with the mother folder available they are copied
# into data/validation_buoys (kept in sync). Each entry is c(english_name, previous_spanish_name).
BUOY_FILES <- list(c("buoy_validation_by_period.csv", "validacion_boyas_por_periodo.csv"),
                   c("buoy_validation_pairs.csv",     "validacion_boyas_pares.csv"))
BUOY_SRC <- NA_character_
if (!is.na(MOTHER)) {
  bdir <- file.path(MOTHER, "03_Plumes_fvcom", "validation_buoys")
  if (file.exists(pick_file(bdir, BUOY_FILES[[1]][1], BUOY_FILES[[1]][2]))) BUOY_SRC <- bdir
}
BUOY_BUNDLE <- file.path(DATA_DIR, "validation_buoys")
if (!is.na(BUOY_SRC) && dir.exists(DATA_DIR)) try({
  dir.create(BUOY_BUNDLE, showWarnings = FALSE)
  for (f in BUOY_FILES) {
    a <- pick_file(BUOY_SRC, f[1], f[2]); b <- file.path(BUOY_BUNDLE, basename(a))
    if (file.exists(a) && (!file.exists(b) || !identical(unname(tools::md5sum(a)), unname(tools::md5sum(b))))) file.copy(a, b, overwrite = TRUE)
  }
}, silent = TRUE)
BUOY_DIR <- if (!is.na(BUOY_SRC)) BUOY_SRC else BUOY_BUNDLE
BV_FILE <- pick_file(BUOY_DIR, BUOY_FILES[[1]][1], BUOY_FILES[[1]][2])
BP_FILE <- pick_file(BUOY_DIR, BUOY_FILES[[2]][1], BUOY_FILES[[2]][2])
BUOYS <- data.frame(boya = c("A01", "B01", "E01", "F01", "I01", "M01"),
  zone = c("Massachusetts Bay", "Western Maine shelf", "Central Maine shelf", "Penobscot Bay", "Jordan Basin", "Eastern Maine shelf"),
  lon = c(-70.566, -70.427, -69.355, -68.998, -68.109, -67.879), lat = c(42.523, 43.180, 43.715, 44.055, 44.106, 43.491))
BV <- if (file.exists(BV_FILE)) {
  v <- read.csv(BV_FILE, stringsAsFactors = FALSE); v[v$boya %in% BUOYS$boya & is.finite(v$r), ]
} else NULL
BP <- if (file.exists(BP_FILE)) {
  p <- read.csv(BP_FILE, stringsAsFactors = FALSE); p$fecha <- as.Date(p$fecha); p
} else NULL
HAS_BV <- !is.null(BV) && nrow(BV) > 0
# the daily series needs the pairs table; without it (older run of notebook 03) the plot is not shown at all (no empty space)
HAS_BP <- !is.null(BP) && all(c("boya", "fecha", "fv_media", "ob_media") %in% names(BP)) &&
  any(is.finite(BP$fv_media) & is.finite(BP$ob_media))
if (HAS_BV && !HAS_BP) message("[buoys] ", basename(BP_FILE), " missing or empty in ", BUOY_DIR,
  ": run 03_validar_boyas with REHACER = True to get the daily series")
rate_buoy <- function(r, b) ifelse(r >= 0.85 & abs(b) <= 0.3, "GOOD", ifelse(r >= 0.65 & abs(b) <= 0.5, "ACCEPTABLE", "WEAK"))   # convention of notebook 03
COL_RATE <- c(GOOD = "#9BD8A4", ACCEPTABLE = "#FFE08A", WEAK = "#F3A6A0")
if (HAS_BV) {
  BV$rating <- rate_buoy(BV$r, BV$sesgo)
  worst <- tapply(BV$rating, BV$boya, function(x) if (any(x == "WEAK")) "WEAK" else if (any(x == "ACCEPTABLE")) "ACCEPTABLE" else "GOOD")
  BUOYS$rating <- unname(worst[BUOYS$boya]); BUOYS <- BUOYS[!is.na(BUOYS$rating), ]
}

# ---- Validation of salinity with OLCI turbidity, no thresholds (optional) ----------------------------------
# Tables written by 01_Codes/04_Codes_Validation_TSM/01_validar_salinidad_vs_TSM.py in 08_Validation_TSM/:
#   tsm_validation_daily.csv (one row per OLCI day: TSM inside / outside the salinity plume at the same distance from the coast)
#   tsm_validation_classes.csv (one row per day x class of "how much fresher than water at the same distance").
# Mother folder first; from a data/ bundle with the mother folder available they are copied into data/validation_tsm (kept in sync).
TSM_FILES <- list(c("tsm_validation_daily.csv",   "validacion_TSM_diaria.csv"),
                  c("tsm_validation_classes.csv", "validacion_TSM_clases.csv"))
VS_SRC <- NA_character_
if (!is.na(MOTHER)) {
  vdir <- file.path(MOTHER, "08_Validation_TSM")
  if (file.exists(pick_file(vdir, TSM_FILES[[1]][1], TSM_FILES[[1]][2]))) VS_SRC <- vdir
}
VS_BUNDLE <- file.path(DATA_DIR, "validation_tsm")
if (!is.na(VS_SRC) && dir.exists(DATA_DIR)) try({
  dir.create(VS_BUNDLE, showWarnings = FALSE)
  for (f in TSM_FILES) {
    a <- pick_file(VS_SRC, f[1], f[2]); b <- file.path(VS_BUNDLE, basename(a))
    if (file.exists(a) && (!file.exists(b) || !identical(unname(tools::md5sum(a)), unname(tools::md5sum(b))))) file.copy(a, b, overwrite = TRUE)
  }
}, silent = TRUE)
VS_DIR  <- if (!is.na(VS_SRC)) VS_SRC else VS_BUNDLE
VS_FILE <- pick_file(VS_DIR, TSM_FILES[[1]][1], TSM_FILES[[1]][2])
VC_FILE <- pick_file(VS_DIR, TSM_FILES[[2]][1], TSM_FILES[[2]][2])
VS <- if (file.exists(VS_FILE)) {
  v <- read.csv(VS_FILE, stringsAsFactors = FALSE); v$fecha <- as.Date(v$fecha)
  v$month_n <- as.integer(format(v$fecha, "%m")); v <- v[is.finite(v$tsm_dentro) & is.finite(v$tsm_fuera), ]; if (nrow(v)) v else NULL
} else NULL
VSC <- if (file.exists(VC_FILE)) {
  v <- read.csv(VC_FILE, stringsAsFactors = FALSE); v$fecha <- as.Date(v$fecha)
  v$month_n <- as.integer(format(v$fecha, "%m")); v
} else NULL
# a table from the previous script version has dif_tsm_misma_dist and its tsm_dentro / tsm_fuera are NOT at the same distance: not used
VS_OLD <- !is.null(VS) && ("dif_tsm_misma_dist" %in% names(VS) || is.null(VSC))
HAS_VS <- !is.null(VS) && all(c("tsm_dentro", "tsm_fuera") %in% names(VS)) && !VS_OLD
CLASS_LAB <- c("saltier" = "saltier", "0-0.5" = "0–0.5", "0.5-1" = "0.5–1", "1-2" = "1–2", "2-4" = "2–4", ">4" = "> 4")
# class colours: blue = saltier than its band (sea water), sand -> brown = fresher (more river water)
CLASS_COL <- c("saltier" = "#2B6CB0", "0-0.5" = "#E9C46A", "0.5-1" = "#DDA23C", "1-2" = "#C27C2C", "2-4" = "#97561C", ">4" = "#6B3A0E")
SEASONS <- list(DJF = c(12, 1, 2), MAM = 3:5, JJA = 6:8, SON = 9:11)
COL_NEG <- "#2166AC"; COL_POS <- "#B2182B"                       # blue = as expected (plume more turbid)

# ---- Vector layers ----------------------------------------------------------------------------
BB <- st_bbox(c(xmin = min(LON), ymin = min(LAT), xmax = max(LON), ymax = max(LAT)), crs = st_crs(4326))
read_shp <- function(folder, preferred = NULL) {
  f <- list.files(file.path(SHP, folder), pattern = "\\.shp$", full.names = TRUE)
  if (!is.null(preferred)) { p <- file.path(SHP, folder, preferred); f <- c(p[file.exists(p)], setdiff(f, p)) }
  if (!length(f)) return(NULL)
  x <- tryCatch(st_read(f[1], quiet = TRUE), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  x <- x[!st_is_empty(x), ]
  st_transform(x, 4326)
}
MOUTHS <- read_shp("01_Mouths", c("study_river_mouths.shp", "total_mouths.shp", "total_mouths_estudio.shp"))
if (!is.null(MOUTHS)) {
  atr <- st_drop_geometry(MOUTHS); atr <- atr[, seq_len(min(5, ncol(atr))), drop = FALSE]
  MOUTH_POPUP <- apply(atr, 1, function(r) paste0("<b>River mouth</b><br>", paste(names(atr), r, sep = ": ", collapse = "<br>")))
  MOUTHS <- suppressWarnings(st_point_on_surface(st_geometry(MOUTHS)))
  ok <- as.logical(st_intersects(MOUTHS, st_as_sfc(BB), sparse = FALSE)); MOUTHS <- MOUTHS[ok]; MOUTH_POPUP <- MOUTH_POPUP[ok]
}
RIVERS <- read_shp("04_Rivers")
if (!is.null(RIVERS)) RIVERS <- suppressWarnings(st_crop(st_geometry(RIVERS), BB))

# Initial map view = study area (lon_min, lat_min, lon_max, lat_max)
ZONE <- c(-71.10, 41.70, -66.90, 44.85)

# ---- Design: one palette -------------------------------------------------------------------
INK <- "#0F2A43"; MUTED <- "#5B6B7C"; LINE <- "#E2E8F0"; BG <- "#F4F6F9"; ACCENT <- "#0E7C86"
COL_D <- "#F2A900"      # distal plume
COL_P <- "#C1121F"      # proximal plume
COL_R <- "#2B6CB0"      # rivers
COL_M <- "#7B2D26"      # river mouths
COL_Q <- "#6A4C93"      # river discharge
COL_PP <- "#2A6F97"     # basin precipitation (hyetograph)
COL_G3 <- ACCENT        # GOM3 mesh period (correlation tiles)
COL_NE <- INK           # NECOFS mesh period (correlation tiles)

theme <- bs_theme(version = 5, bg = "#FFFFFF", fg = INK, primary = ACCENT, secondary = MUTED,
  base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"), "border-radius" = "0.6rem")

css <- sprintf("
  body{background:%s}
  .bslib-page-sidebar{background:%s}
  .sec{font-size:11px;font-weight:700;letter-spacing:.08em;color:%s;margin:2px 0 8px}
  .btn-ctl{width:100%%}
  .btn-pair{display:grid;grid-template-columns:1fr 1fr;gap:8px}
  .btn-pair .btn{width:100%%;white-space:nowrap;padding-left:0;padding-right:0}
  .shiny-input-container{margin-bottom:8px}
  .chip{width:12px;height:12px;border-radius:3px;display:inline-block;margin-right:6px;vertical-align:-1px}
  .card{background:#fff;border:1px solid %s;border-radius:12px;box-shadow:none}
  .card-header{background:#fff;color:%s;font-weight:600;border-bottom:1px solid %s}
  .vb{background:#fff!important;color:%s!important;border:1px solid %s;border-left-width:5px;border-radius:12px;box-shadow:none}
  .vb .value-box-title{color:%s!important;font-size:12px;font-weight:600;text-transform:uppercase;letter-spacing:.06em}
  .vb .value-box-value{color:%s!important;font-weight:700}
  .vb-d{border-left-color:%s} .vb-p{border-left-color:%s} .vb-x{border-left-color:%s} .vb-f{border-left-color:%s}
  .popover{border:1px solid %s;box-shadow:0 6px 18px rgba(15,42,67,.12)}
  .popover-header{background:#fff;font-weight:600;border-bottom:1px solid %s}
", BG, BG, MUTED, LINE, INK, LINE, INK, LINE, MUTED, INK, COL_D, COL_P, ACCENT, INK, LINE, LINE)

css <- paste0(css, "
  .vb-q{border-left-color:", COL_Q, "}
  .vb-pp{border-left-color:", COL_PP, "}
  /* top bar: title on the left, About on the right */
  .app-head{display:flex;align-items:center;justify-content:space-between;gap:12px;width:100%}
  .app-head .ttl{font-weight:700;color:", INK, "} .app-head .sub{font-weight:400;color:", MUTED, "}
  .btn-about{border-radius:999px;padding:3px 14px;font-size:13px}
  /* map + Layers dropdown floating at the top right of the map */
  .map-body{position:relative;padding:0!important}
  .map-layers{position:absolute;top:10px;right:10px;z-index:1001}
  .map-btn{background:#fff;border:1px solid ", LINE, ";color:", INK, ";font-size:13px;font-weight:600;padding:5px 12px;border-radius:8px;box-shadow:0 2px 8px rgba(15,42,67,.15)}
  .map-btn:hover,.map-btn:focus{background:#fff;color:", ACCENT, ";border-color:", ACCENT, "}
  /* series card: header + toolbar (zoom on the left, river discharge on the right) */
  .s-head{display:flex;flex-wrap:wrap;align-items:baseline;gap:4px 12px}
  .s-hint{font-weight:400;font-size:12px;color:", MUTED, "}
  .tb{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:8px 20px;padding:8px 14px;border-bottom:1px solid ", LINE, ";font-size:12px;color:", MUTED, "}
  .tb-grp{display:flex;flex-wrap:wrap;align-items:center;gap:8px}
  .tb-lab{font-size:11px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:", MUTED, "}
  .tb-q{background:#F7F5FB;border:1px solid #E6E0F0;border-radius:10px;padding:4px 10px}
  .tb-q .tb-lab{color:", COL_Q, "}
  .tb-p{background:#EFF5FA;border:1px solid #D7E6F1;border-radius:10px;padding:4px 10px}
  .tb-p .tb-lab{color:", COL_PP, "}
  .tb .shiny-input-container{display:flex;align-items:center;gap:6px;margin:0;width:auto!important}
  .tb .shiny-input-container > label{margin:0;font-size:12px;color:", MUTED, ";white-space:nowrap}
  .tb select.form-select,.tb select.form-control{height:30px;padding:2px 28px 2px 8px;font-size:13px;width:auto}
  .tb .checkbox{margin:0} .tb .checkbox label{font-size:12px;color:", INK, "}
  .info-i{cursor:help;color:", MUTED, ";font-size:14px;line-height:1}
  /* correlation strip: method on the left, one tile per mesh period */
  .corr-grid{display:grid;grid-template-columns:1.35fr 1fr 1fr;gap:14px;align-items:stretch}
  @media (max-width: 992px){.corr-grid{grid-template-columns:1fr}}
  .cmeth-t{font-weight:700;color:", INK, ";font-size:14px}
  .cmeth-s{font-weight:600;font-size:12px;margin:2px 0 6px}
  .cmeth-d{font-size:12px;color:", MUTED, ";line-height:1.45}
  .cmeth-n{font-size:11px;color:", MUTED, ";opacity:.85;line-height:1.4;margin-top:6px}
  .ctile{border:1px solid ", LINE, ";border-left:5px solid ", INK, ";border-radius:12px;padding:10px 14px}
  .ctile-h{font-size:11px;font-weight:700;letter-spacing:.06em;text-transform:uppercase;color:", MUTED, "}
  .ctile-v{font-size:26px;font-weight:700;color:", INK, ";line-height:1.15;margin-top:2px}
  .ctile-s{font-size:11px;color:", MUTED, "}
  .meter{position:relative;height:6px;background:#EEF2F6;border-radius:3px;margin:8px 0 6px}
  .meter-0{position:absolute;left:50%;top:-3px;width:1px;height:12px;background:", MUTED, "}
  .meter-f{position:absolute;top:0;height:6px;border-radius:3px}
  .ctile-r{font-size:12px;color:", INK, "} .ctile-r .dot{color:", MUTED, ";margin:0 6px}
  .about h6{font-weight:700;color:", INK, ";margin:14px 0 4px}
  .about p,.about li{font-size:14px;color:", INK, ";line-height:1.5} .about ul{padding-left:18px;margin-bottom:4px}
  .about .muted{color:", MUTED, ";font-size:12px}
  /* sidebar: credits */
  .credits{font-size:12px;line-height:1.45;color:", INK, "}
  .credits .lbl{font-size:11px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:", MUTED, ";margin-bottom:6px}
  .credits .who{margin-bottom:8px} .credits .nm{font-weight:600}
  .credits a{color:", ACCENT, ";text-decoration:none;word-break:break-all} .credits a:hover{text-decoration:underline}
  /* footer under the main panel: logos left, text right, copyright centred */
  .inst-foot{flex:none;margin-top:6px}
  .inst-row{border-top:2px solid ", ACCENT, ";padding:16px 6px 12px;display:flex;align-items:center;justify-content:center;flex-wrap:wrap;gap:18px}
  .inst-logos{display:flex;align-items:center;flex-wrap:wrap;gap:36px}
  .inst-logo{display:block;height:auto;width:auto;max-height:80px;max-width:300px}   /* never stretched beyond the image's own pixels */
  .inst-name{font-weight:700;color:", INK, "}
  .inst-right{text-align:center}
  .inst-text{color:", MUTED, ";font-size:13px;line-height:1.4;margin:0 0 4px}
  .inst-url{color:", ACCENT, ";font-size:14px;font-weight:700;letter-spacing:.04em;margin:0}
  .inst-copy{text-align:center;font-size:12px;color:", MUTED, ";padding:4px 0 12px}
  /* validation section */
  .val-head{flex:none;display:flex;align-items:baseline;gap:12px;margin:10px 2px 0;padding-top:10px;border-top:2px solid ", ACCENT, "}
  .val-head .t{font-size:13px;font-weight:800;letter-spacing:.12em;color:", ACCENT, "}
  .val-head .s{font-size:12px;color:", MUTED, "}
  .val-num{display:inline-flex;align-items:center;justify-content:center;width:22px;height:22px;border-radius:50%;background:", ACCENT, ";color:#fff;font-size:12px;font-weight:700;margin-right:8px}
  .vs-tiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(230px,1fr));gap:10px;padding:10px 14px 2px}
  .vs-tile{border:1px solid ", LINE, ";border-radius:10px;padding:8px 12px;background:#fff}
  .vs-tile .k{font-size:11.5px;color:", MUTED, ";line-height:1.3} .vs-tile .v{font-size:20px;font-weight:800;color:", INK, ";margin-top:2px}
  .vs-tile .v small{font-size:12px;font-weight:600;color:", MUTED, "} .vs-tile.ok .v{color:#2166AC}
  .tb select#vs_mesh,.tb select#vs_season{max-width:200px}
  .bv-tab{width:100%;border-collapse:collapse;font-size:12.5px}
  .bv-tab th{background:#F1F4F8;color:", INK, ";font-weight:700;padding:5px 6px;white-space:nowrap;text-align:center;border-bottom:1px solid ", LINE, "}
  .bv-tab td{padding:3px 6px;white-space:nowrap;text-align:center;border-bottom:1px solid ", LINE, "} .bv-tab td.l{text-align:left}
  .bv-tab tr.sel td{outline:2px solid ", ACCENT, ";outline-offset:-2px}
  .bv-rate{border-radius:6px;padding:2px 8px;font-weight:700;font-size:11.5px;color:", INK, "}
  .bv-note{font-size:11.5px;color:", MUTED, ";margin-top:6px;line-height:1.4}
  .vt-empty{padding:18px;color:", MUTED, ";font-size:13px;line-height:1.5}
  /* sidebar: date picker and animation */
  .hint{font-size:11.5px;color:", MUTED, ";line-height:1.4;margin-top:6px}
  .anim-st{font-size:12px;line-height:1.4;color:", MUTED, ";border-left:3px solid ", LINE, ";padding:2px 8px;margin:2px 0 6px}
  .anim-st.on{color:", INK, ";border-left-color:", ACCENT, "}
  .anim-st b{color:", INK, "}
  #date input{font-weight:600;text-align:center}
  /* sidebar: institutional logos side by side, above DATE */
  .side-logos{display:flex;flex-wrap:wrap;align-items:center;justify-content:flex-start;column-gap:", LOGO_GAP_PX, "px;row-gap:8px;padding:2px 2px 12px;margin-bottom:10px;border-bottom:1px solid ", LINE, "}
  .side-logo{display:block;min-width:0;width:auto;height:", LOGO_HEIGHT_PX, "px;max-width:100%;object-fit:contain}   /* size and spacing: CONTROL PANEL at the top */
  .side-logos .inst-name{font-size:12px;line-height:1.35}
")

# ---- UI -----------------------------------------------------------------------------------------------
layers_ui <- popover(
  actionButton("btn_layers", HTML("&#9776;&nbsp; Layers &#9662;"), class = "map-btn"),
  checkboxGroupInput("layers", NULL,
    choiceNames = list(
      HTML(paste0('<span class="chip" style="background:', COL_D, '"></span>Distal plume')),
      HTML(paste0('<span class="chip" style="background:', COL_P, '"></span>Proximal plume')),
      HTML(paste0('<span class="chip" style="background:', COL_R, ';height:4px;vertical-align:2px"></span>Rivers')),
      HTML(paste0('<span class="chip" style="background:', COL_M, ';border-radius:50%"></span>River mouths'))),
    choiceValues = c("distal", "proximal", "rivers", "mouths"),
    selected = c("distal", "proximal", if (!is.null(RIVERS)) "rivers", if (!is.null(MOUTHS)) "mouths")),
  uiOutput("layer_notice"),
  title = "Map layers", placement = "bottom")

q_controls <- if (HAS_Q) {
  div(class = "tb-grp tb-q",
    tags$span(class = "tb-lab", "River discharge"),
    checkboxInput("show_q", "Show", value = TRUE),
    selectInput("q_smooth", "Average", choices = c("Daily" = 1, "3 days" = 3, "7 days" = 7), selected = 3, selectize = FALSE),
    selectInput("q_lag", "Lag (d)", choices = 0:7, selected = 0, selectize = FALSE),
    tooltip(tags$span(class = "info-i", HTML("&#9432;")),
      "Discharge = sum of the main USGS gauges that drain to the study area (right axis). Average = mean of the day and the days before. Lag = the discharge of day t − lag is drawn on day t (the river leads the plume). The same settings are used for the correlation below.",
      placement = "left"))
} else {
  div(class = "tb-grp tb-q", tags$span(class = "tb-lab", "River discharge"), tags$span("not loaded"),
    tooltip(tags$span(class = "info-i", HTML("&#9432;")),
      paste0("The app looked for: ", Q_CSV, if (file.exists(Q_CSV)) " (found, but it has no valid values or the area table is missing)" else " (file not found)",
        ". Run 05_caudal_indice_dominio.py and, if the app uses a data/ folder, 06_make_viewer_bundle.py again."), placement = "left"))
}

p_controls <- if (HAS_P) {
  div(class = "tb-grp tb-p",
    tags$span(class = "tb-lab", "Precipitation"),
    checkboxInput("show_p", "Show", value = TRUE),
    selectInput("p_smooth", "Average", choices = c("Daily" = 1, "3 days" = 3, "7 days" = 7), selected = 1, selectize = FALSE),
    selectInput("p_lag", "Lag (d)", choices = 0:7, selected = 0, selectize = FALSE),
    tooltip(tags$span(class = "info-i", HTML("&#9432;")),
      paste0("Areal mean rainfall over the drainage basin of the study coast (", P_SHORT, "), drawn hanging from the top of the plot. ",
        "It comes from a FIXED GHCNd network with Thiessen weights, so it carries no trend from the station network changing over time. ",
        "It is not a sum of station totals: that sum grows with the number of stations and is not a physical quantity. ",
        "Average = mean of the day and the days before. Lag = the rainfall of day t − lag is drawn on day t (rain leads the river)."),
      placement = "left"))
} else {
  div(class = "tb-grp tb-p", tags$span(class = "tb-lab", "Precipitation"), tags$span("not loaded"),
    tooltip(tags$span(class = "info-i", HTML("&#9432;")),
      paste0("The app looked for: ", P_CSV, if (file.exists(P_CSV)) " (found, but it has no valid values)" else " (file not found)",
        ". Run 01_Codes/05_Codes_Precipitation/01_precipitacion_total_dominio.R and, if the app uses a data/ folder, 06_make_viewer_bundle.py again."),
      placement = "left"))
}

ui <- page_sidebar(
  title = div(class = "app-head",
    tags$span(class = "ttl", "GoM River Plumes", tags$span(class = "sub", " · daily distal and proximal plumes, 2002–2023")),
    actionButton("about", HTML("&#9432;&nbsp; About"), class = "btn-sm btn-outline-secondary btn-about")),
  window_title = "GoM River Plumes Viewer", theme = theme, fillable = TRUE,
  tags$head(tags$style(HTML(css))),
  sidebar = sidebar(
    width = 290, bg = "#FFFFFF",
    # --- institutional logos, side by side, at the top of the sidebar ---
    div(class = "side-logos",
      if (length(LOGO_SRC)) lapply(names(LOGO_SRC), function(k) tags$img(src = LOGO_SRC[[k]], alt = k, title = k, class = "side-logo"))
      else tags$span(class = "inst-name", "Gulf of Maine Research Institute · Northeastern University"),
      if (length(LOGO_SRC) && length(LOGO_SRC) < 2) tags$small(style = paste0("color:", MUTED),
        paste0("Logo not found: ", paste(setdiff(c("GMRI", "Northeastern"), names(LOGO_SRC)), collapse = ", ")))),
    # --- DATE: any day, on its own (only that day is read from the NetCDF) ---
    div(class = "sec", "DATE"),
    dateInput("date", NULL, value = START, min = min(DATES), max = max(DATES), format = "d M yyyy",
      startview = "month", weekstart = 1, language = "en", autoclose = TRUE, datesdisabled = NO_DATA),
    div(class = "btn-pair",
      actionButton("prev", "◀ Previous", class = "btn-outline-secondary"),
      actionButton("next_", "Next ▶", class = "btn-outline-secondary")),
    div(class = "hint", "Pick any day in the calendar (click the month/year title to jump faster). Only that day is loaded."),
    hr(class = "my-2"),
    # --- ANIMATION: optional, independent of the date picker ---
    div(class = "sec", "ANIMATION (OPTIONAL)"),
    div(class = "btn-pair",
      actionButton("play", "▶ Play month", class = "btn-primary"),
      actionButton("stop", "■ Stop", class = "btn-outline-secondary")),
    layout_columns(col_widths = c(7, 5), class = "mt-2",
      selectInput("speed", "Speed", choices = c("Slow" = 2000, "Medium" = 1000, "Fast" = 500), selected = 1000),
      checkboxInput("loop", "Loop", value = FALSE)),
    uiOutput("anim_status"),
    hr(class = "my-1"),
    div(class = "credits",
      div(class = "lbl", "Developed by"),
      div(class = "who", div(class = "nm", "Iván Felipe Benavides-Martinez"),
        tags$a(href = "mailto:ivanbenavides@udd.cl", "ivanbenavides@udd.cl")),
      div(class = "who", div(class = "nm", "Cristiam Victoriano Portilla-Cabrera"),
        tags$a(href = "mailto:cvportillac@unal.edu.co", "cvportillac@unal.edu.co")))
  ),
  layout_columns(col_widths = c(3, 2, 3, 2, 2), fill = FALSE,
    value_box("Plume area (distal + proximal)", textOutput("v_ad"), class = "vb vb-d"),
    value_box("Discharge", textOutput("v_q"), class = "vb vb-q"),
    value_box("Precipitation (basin)", textOutput("v_p"), class = "vb vb-pp"),
    value_box("Cells (D / P)", textOutput("v_px"), class = "vb vb-x"),
    value_box("Date", textOutput("v_date"), class = "vb vb-f")),
  # map, with the Layers dropdown floating at its top-right corner
  card(full_screen = TRUE, fill = FALSE, style = "height:470px",
    card_body(class = "map-body", fillable = TRUE,
      leafletOutput("map", height = "100%"),
      div(class = "map-layers", layers_ui))),
  # ===================== VALIDATION section (under the map) =====================
  div(class = "val-head", tags$span(class = "t", "VALIDATION"),
    tags$span(class = "s", "(1) model salinity vs buoys · (2) plume area vs discharge and precipitation · (3) model salinity vs OLCI turbidity")),
  # (1) FVCOM surface salinity vs NERACOOS buoys
  card(full_screen = TRUE, fill = FALSE,
    card_header(div(class = "s-head",
      tags$span(tags$span(class = "val-num", "1"), "Model salinity vs NERACOOS buoys (daily mean surface salinity)"),
      tags$span(class = "s-hint", if (HAS_BP) "click a buoy on the map or in the table to see its series · the vertical bar is the date on the map"
        else "metrics per buoy and mesh period"))),
    if (HAS_BV) tagList(
      layout_columns(col_widths = c(5, 7), fill = FALSE,
        div(style = "padding:10px 4px 0 12px", leafletOutput("buoy_map", height = "380px")),
        div(style = "padding:10px 14px 0 4px", uiOutput("buoy_table"),
          div(class = "bv-note", "r = correlation, bias = FVCOM − buoy (psu), RMSE in psu. Rating (project convention): ",
            tags$b("GOOD"), " r ≥ 0.85 and |bias| ≤ 0.3 · ", tags$b("ACCEPTABLE"), " r ≥ 0.65 and |bias| ≤ 0.5 · ", tags$b("WEAK"), " otherwise. ",
            "Each buoy is paired with the nearest FVCOM node (≤ 5 km). Map colour = worst rating of its two periods."))),
      if (HAS_BP) div(style = "padding:4px 8px 2px", plotOutput("buoy_series", height = "270px", click = "buoy_series_click"))
      else div(class = "bv-note", style = "padding:0 14px 12px",
        "Daily buoy-vs-model series not available: the buoy pairs table is missing. Run 03_validar_boyas with REHACER = True to create it.")
    ) else div(class = "vt-empty",
      "No buoy validation found. Run 01_Codes/01_Codes_Plumes_Viewer/02_descargar_boyas.ipynb and 03_validar_boyas.ipynb; ",
      "they write the buoy validation tables into 03_Plumes_fvcom/validation_buoys/, which this section reads.")),
  # (1) full series (taller), with its own toolbar: zoom on the left, river discharge controls on the right
  card(full_screen = TRUE, fill = FALSE, style = "height:720px",        # fixed height: the card never collapses (avoids "figure margins too large")
    card_header(div(class = "s-head",
      tags$span(tags$span(class = "val-num", "2"),
        paste0("Plume area", if (HAS_Q) ", river discharge" else "", if (HAS_P) " and basin precipitation" else "", ", 2002–2023")),
      tags$span(class = "s-hint", "Vertical bar = date on the map · click to jump to a date · drag to zoom · double-click = full series"))),
    div(class = "tb",
      div(class = "tb-grp", tags$span(class = "tb-lab", "Zoom"),
        actionButton("z_all", "Full series", class = "btn-sm btn-outline-secondary"),
        actionButton("z_year", "Year shown", class = "btn-sm btn-outline-secondary"),
        actionButton("z_month", "Month shown", class = "btn-sm btn-outline-secondary")),
      q_controls, p_controls),
    card_body(fillable = TRUE, padding = c(4, 8, 4, 8),
      plotOutput("series", height = "100%", click = "series_click", dblclick = "series_dbl",
        brush = brushOpts("series_brush", direction = "x", resetOnNew = FALSE, fill = "#0E7C86", opacity = 0.15)))),
  # correlation strip right under the series
  if (HAS_CORR) card(fill = FALSE, card_body(
    div(class = "tb", style = "border:none;padding:0 0 6px;justify-content:flex-start;gap:8px 18px",
      if (HAS_Q && HAS_P) div(class = "tb-grp",
        tags$span(class = "tb-lab", "Driver"),
        selectInput("corr_var", NULL, choices = c("River discharge" = "q", "Precipitation" = "p"), selected = "q", selectize = FALSE)),
      checkboxInput("detrend", "Also remove the year-to-year trend (365-day running mean of the anomaly)", value = FALSE)),
    uiOutput("corr"))),
  # (3) model salinity vs OLCI turbidity, no thresholds (no TSM plume is segmented)
  card(full_screen = TRUE, fill = FALSE,
    card_header(div(class = "s-head",
      tags$span(tags$span(class = "val-num", "3"), "Model salinity vs OLCI turbidity (TSM), same day, no thresholds"),
      tags$span(class = "s-hint", "always comparing water at the same distance from the coast · click a point to show that day on the map"))),
    if (HAS_VS) tagList(
      div(class = "tb",
        div(class = "tb-grp",
          tags$span(class = "tb-lab", "Mesh"),
          selectInput("vs_mesh", NULL, choices = c("Both" = "__all__", "GOM3 (≤2016)" = "GOM3", "NECOFS (≥2017)" = "NECOFS"), selected = "__all__", selectize = FALSE),
          tags$span(class = "tb-lab", "Season"),
          selectInput("vs_season", NULL, choices = c("All year" = "__all__", "Dec–Feb" = "DJF", "Mar–May" = "MAM", "Jun–Aug" = "JJA", "Sep–Nov" = "SON"),
            selected = "__all__", selectize = FALSE)),
        tooltip(tags$span(class = "info-i", HTML("&#9432;")),
          "River water is fresh and turbid: if the model puts fresh water in the right place, OLCI should see more turbid water there. ",
          "No TSM plume is segmented (no thresholds). Model salinity and OLCI TSM are compared on the 0.005° grid of the plume product within 40 km of the coast, ",
          "and always between pixels at the same distance from the coast (1 km bands), because coastal water is turbid even without a plume.",
          placement = "left")),
      div(class = "bv-note", style = "padding:8px 14px 0;font-size:12.5px",
        "Question: does the fresh (river) water of the salinity model coincide with turbid water seen by OLCI on the same day? ",
        "Pixels (0.005°) within 40 km of the coast are compared only with pixels in the same 1-km distance band, because coastal water is turbid even without a plume."),
      uiOutput("vs_tiles"),
      layout_columns(col_widths = c(6, 6), fill = FALSE,
        div(plotOutput("vs_11", height = "430px", click = "vs_11_click"),
          div(class = "bv-note", style = "padding:0 14px 10px",
            "Each point = one day. ", tags$b("Above the 1:1 line"), " = water inside the model plume was more turbid than water outside it ",
            "at the same distance from the coast. Red point = date on the map.")),
        div(plotOutput("vs_class", height = "430px"),
          div(class = "bv-note", style = "padding:0 14px 10px",
            tags$b("Read left to right as LESS salt, more river water"), " (x is not salinity itself: it is how many psu fresher a pixel is than ",
            "the typical water in its 1-km distance band that day). y = how many times more turbid the pixel is than that same water (×1 = equally turbid). ",
            "Saltier water stays at ×1; the fresher the model water, the more turbid OLCI sees it: the model's fresh water is turbid river water.")))
    ) else if (VS_OLD) div(class = "vt-empty",
      "The tables in 08_Validation_TSM/ come from the previous version of the script (TSM inside/outside not compared at the same distance from the coast). ",
      "Run the new 01_Codes/04_Codes_Validation_TSM/01_validar_salinidad_vs_TSM.py again; it rewrites the daily TSM validation table and writes the class table.")
    else div(class = "vt-empty",
      "No satellite validation found. Run 01_Codes/04_Codes_Validation_TSM/01_validar_salinidad_vs_TSM.py; it writes the TSM validation tables into ",
      "08_Validation_TSM/, which this section reads.")),
  # footer: institutional text centred, copyright below (the logos are at the top of the sidebar)
  tags$footer(class = "inst-foot",
              div(class = "inst-row",
                  div(class = "inst-right",
                      tags$p(class = "inst-text", "Developed with the Gulf of Maine Research Institute (GMRI) and Northeastern University."),
                      tags$p(class = "inst-url", "gmri.org · northeastern.edu"))),
              div(class = "inst-copy",
                  HTML(paste0(
                    "&copy; ", format(Sys.Date(), "%Y"),
                    " GoM River Plumes Viewer &mdash; released under the MIT License<br>",
                    "Cite as: Benavides-Mart&iacute;nez, Mills &amp; Portilla-Cabrera (2026). ",
                    "<a href='https://doi.org/10.5281/zenodo.24664335' target='_blank' rel='noopener'>doi.org/10.5281/zenodo.24664335</a>",
                    " &middot; ",
                    "<a href='https://github.com/FelipeBenavidesMz/gom-river-plumes-viewer' target='_blank' rel='noopener'>source code</a>"))))
)

# ---- About (English, short) ------------------------------------------------------------------------------
about_ui <- div(class = "about",
  p("This viewer shows daily river plumes in the Gulf of Maine (2002–2023) identified from modelled surface salinity, together with river discharge and basin precipitation. ",
    "It is an exploratory tool: plume extents are model-based estimates, not observations."),
  h6("What you see"),
  tags$ul(
    tags$li(HTML("<b>Distal plume</b>: lower-salinity water connected to a river mouth (total plume extent, includes the proximal core).")),
    tags$li(HTML("<b>Proximal plume</b>: the core of the plume, where the salinity deficit is strongest.")),
    tags$li(HTML("<b>Series</b>: daily plume area (distal + proximal), the discharge of the main rivers, and the rainfall over the basin hanging from the top of the plot."))),
  h6("Data sources"),
  tags$ul(
    tags$li("Surface salinity: FVCOM / NECOFS hindcast (UMass Dartmouth) — GOM3 mesh for 2002–2016 and a finer mesh from 2017 onward."),
    tags$li("River discharge: daily USGS streamflow, summed over the main gauges that drain to the study area."),
    tags$li("Precipitation: daily GHCNd, areal mean over the drainage basin of the study coast (Thiessen weights on a fixed station network)."),
    tags$li("River network and river-mouth locations: project shapefiles. Basemap: Esri Ocean.")),
  h6("General method"),
  tags$ul(
    tags$li("Daily mean surface salinity is compared with a local coastal background, estimated from nearby water."),
    tags$li("A plume starts at a river mouth when the water there is clearly fresher than that background, and grows over connected water that is also clearly fresher (PLUMES approach of Tavora et al., 2023, adapted to salinity)."),
    tags$li("The proximal core is the fresher part of each plume. Results are gridded and limited to the water area shared by both meshes, so the two periods cover the same area.")),
  h6("Reading the precipitation"),
  p("Rainfall is shown as an areal mean over the basin, not as a sum of station totals: such a sum grows with the number of reporting stations and is not a physical quantity. ",
    "The station network is fixed over the whole period, so the series carries no trend coming from stations opening or closing. ",
    "Gauges undercatch snow, so winter values are biased low."),
  h6("Validation of the model salinity"),
  p("Section 1 compares the daily mean surface salinity of FVCOM with NERACOOS buoys (nearest model node within 5 km), separately for the coarse ",
    "GOM3 mesh (2002–2016) and the finer mesh (2017–2023): correlation, bias and RMSE, with a simple rating."),
  h6("Validation with satellite turbidity"),
  p("Section 3 compares the model salinity with OLCI total suspended matter (TSM) on the same day, without segmenting a TSM plume (no thresholds). ",
    "River water is fresh and turbid, so the model plume should be more turbid than water at the same distance from the coast outside it (plot 1), ",
    "and turbidity should rise the fresher the model water is (plot 2). Turbidity also comes from resuspension and blooms, so the agreement is expected to be partial."),
  h6("Reading the correlation"),
  p("Spearman ρ measures whether the chosen driver and plume area rise and fall together (−1 to 1). The main value removes the seasonal cycle, so it reflects day-to-day and year-to-year co-variation rather than the shared spring/autumn pattern. ",
    "It is computed separately for each mesh period; consecutive days are not independent, so ρ is useful for comparison, not as a significance test."),
  h6("Keep in mind"),
  tags$ul(
    tags$li("The change of mesh in 2017 can shift plume areas; compare within each period."),
    tags$li("Discharge comes from gauges upstream of the river mouths, so it can lead the plume by a few days (see the Lag setting)."),
    tags$li("Rain leads discharge by more: the basin is a low-pass filter, so expect a weaker same-day link between rainfall and plume area than between discharge and plume area."),
    tags$li("Plumes are defined by salinity; they may differ from turbid plumes seen in satellite images.")),
  p(class = "muted", "Data file in use: ", basename(NC_FILE)))

# ---- Server ----------------------------------------------------------------------------------------------
server <- function(input, output, session) {
  cur <- reactiveVal(START)            # current date: the single source of truth (map, value boxes, series bar)
  playing <- reactiveVal(FALSE)        # animation running?
  play_from <- reactiveVal(NULL)       # date where the current animation started (for "Stop" = go back there)
  sent <- as.Date(character(0))        # dates the app itself wrote into the calendar (their echoes are not user picks)
  
  observeEvent(input$about, showModal(modalDialog(about_ui, title = "About this viewer", size = "l", easyClose = TRUE, footer = modalButton("Close"))))
  
  days_in <- function(y, m) DATES[format(DATES, "%Y-%m") == sprintf("%d-%s", as.integer(y), m)]
  int_or <- function(v, d) { v <- suppressWarnings(as.integer(v)); if (length(v) != 1 || is.na(v)) d else v }
  `%||%` <- function(a, b) if (is.null(a) || !length(a) || !is.finite(a[1])) b else a[1]
  
  # ---- calendar <-> current date ----
  # The calendar is NOT updated while the animation runs (only the value box and the map change). So any change of the
  # calendar during the animation is a real user pick, and it stops the animation. When the animation stops, the
  # calendar is set to the date on the map.
  push_date <- function(d) {
    now <- isolate(input$date)
    if (length(now) == 1 && !is.na(now) && as.numeric(as.Date(now)) == as.numeric(d)) return(invisible())   # already shown
    sent <<- c(sent, d)
    updateDateInput(session, "date", value = d)
  }
  set_play <- function(on, sync = TRUE) {
    playing(on)
    updateActionButton(session, "play", label = if (on) "⏸ Pause" else "▶ Play month")
    if (!on && sync) push_date(isolate(cur()))               # calendar = date on the map once the animation stops
  }
  stop_anim <- function() { if (isolate(playing())) set_play(FALSE, sync = FALSE); play_from(NULL) }   # any manual navigation ends the animation
  go_to <- function(d) {                                    # nearest day with data
    if (!length(d) || is.na(d)) return(invisible())
    stop_anim()
    new <- DATES[which.min(abs(as.numeric(DATES - d)))]
    if (new != isolate(cur())) cur(new) else push_date(new)
  }
  
  observeEvent(cur(), { if (!playing()) push_date(cur()) })
  
  observeEvent(input$date, {
    d <- as.Date(input$date); req(length(d) == 1, !is.na(d))
    if (d %in% sent) { sent <<- as.Date(character(0)); return() }   # echo of an update made by the app
    go_to(d)
  }, ignoreInit = TRUE)
  
  step <- function(k) { i <- match(isolate(cur()), DATES) + k; if (i >= 1 && i <= length(DATES)) go_to(DATES[i]) }
  observeEvent(input$prev,  step(-1))
  observeEvent(input$next_, step(1))
  
  # ---- animation (optional): plays the month of the date on the map, from that day ----
  observeEvent(input$play, {
    if (playing()) { set_play(FALSE); return() }            # Pause: stays on the current frame
    d <- cur(); dm <- days_in(format(d, "%Y"), format(d, "%m"))
    if (is.null(play_from())) play_from(d)
    if (match(d, dm) == length(dm)) cur(dm[1])              # on the last day of the month: start again from day 1
    set_play(TRUE)
  })
  observeEvent(input$stop, {                                # Stop: end the animation and go back to where it started
    back <- play_from(); stop_anim()
    if (!is.null(back) && back != cur()) cur(back) else push_date(cur())
  })
  observe({
    req(playing()); invalidateLater(as.numeric(input$speed), session)
    isolate({
      dm <- days_in(format(cur(), "%Y"), format(cur(), "%m")); i <- match(cur(), dm)
      if (i < length(dm)) cur(dm[i + 1])
      else if (isTRUE(input$loop)) cur(dm[1])
      else { set_play(FALSE); play_from(NULL) }             # end of the month: stop on the last day
    })
  })
  
  output$anim_status <- renderUI({
    d <- cur(); pf <- play_from()
    if (playing()) div(class = "anim-st on", HTML(paste0("Playing <b>", fmt_month(d), "</b> · day ", as.integer(format(d, "%d")),
      ". Pause, Stop or pick a date to end it.")))
    else if (!is.null(pf)) div(class = "anim-st", HTML(paste0("Paused on <b>", fmt_date(d), "</b>. ▶ resumes · ■ goes back to ", fmt_date(pf), ".")))
    else div(class = "anim-st", "Plays the month of the date shown, from that day. Not needed to view a date.")
  })
  
  # ---- plume classes of the date shown ----
  # Single date: only that day is read (cached per date). Animation: the whole month is read once and kept in memory.
  read_day <- function(d) ncvar_get(nc, "plume_class", start = c(1, 1, match(d, DATES)), count = c(-1, -1, 1), collapse_degen = FALSE)[, , 1]
  one_day <- reactive(read_day(cur())) |> bindCache(cur())
  month_key <- reactive(format(cur(), "%Y-%m"))
  block <- reactive({
    dm <- DATES[format(DATES, "%Y-%m") == month_key()]
    i0 <- match(dm[1], DATES)
    list(dates = dm, a = ncvar_get(nc, "plume_class", start = c(1, 1, i0), count = c(-1, -1, length(dm)), collapse_degen = FALSE))
  }) |> bindCache(month_key())
  
  day_raster <- reactive({
    m <- if (playing()) { b <- block(); b$a[, , match(cur(), b$dates)] } else one_day()   # [lon, lat]
    m <- t(m)[NY:1, , drop = FALSE]                                      # rows from north to south
    cls <- rast(m, extent = EXT, crs = "EPSG:4326")
    rd <- cls; rd[] <- ifelse(is.na(m) | m < 1, NA, 1)                   # distal = class >= 1
    rp <- cls; rp[] <- ifelse(is.na(m) | m < 2, NA, 1)                   # proximal = class 2
    list(d = rd, p = rp, nd = sum(m >= 1, na.rm = TRUE), np = sum(m >= 2, na.rm = TRUE))
  })
  
  # ---- map ----
  output$map <- renderLeaflet({
    mp <- leaflet(options = leafletOptions(zoomControl = TRUE, zoomSnap = 0.1, zoomDelta = 0.5)) |>
      addProviderTiles(providers$Esri.OceanBasemap) |>
      addScaleBar(position = "bottomleft") |> addMiniMap(toggleDisplay = TRUE, minimized = TRUE) |>
      fitBounds(ZONE[1], ZONE[2], ZONE[3], ZONE[4])
    if (!is.null(RIVERS)) mp <- mp |> addPolylines(data = RIVERS, group = "Rivers", color = COL_R, weight = 1.1, opacity = 0.85)
    mp |> htmlwidgets::onRender("function(el, x, z){ var map = this; var b = [[z[1], z[0]], [z[3], z[2]]];
        function fit(){ map.invalidateSize(); map.fitBounds(b, {animate: false, padding: [0, 0]}); }
        setTimeout(fit, 250); setTimeout(fit, 900);
        if (window.ResizeObserver) { var t; new ResizeObserver(function(){ clearTimeout(t); t = setTimeout(fit, 150); }).observe(el); } }", data = ZONE)
  })
  
  observe({
    r <- day_raster(); px <- leafletProxy("map")
    px |> clearGroup("Distal plume") |> clearGroup("Proximal plume")
    pal_d <- colorNumeric(c(COL_D, COL_D), domain = c(0, 2), na.color = "transparent")
    pal_p <- colorNumeric(c(COL_P, COL_P), domain = c(0, 2), na.color = "transparent")
    if ("distal" %in% input$layers && r$nd > 0) px |> addRasterImage(r$d, colors = pal_d, opacity = 0.60, project = TRUE, method = "ngb", group = "Distal plume")
    if ("proximal" %in% input$layers && r$np > 0) px |> addRasterImage(r$p, colors = pal_p, opacity = 0.85, project = TRUE, method = "ngb", group = "Proximal plume")
  })
  
  observe({
    px <- leafletProxy("map")
    if (!is.null(RIVERS)) { if ("rivers" %in% input$layers) px |> showGroup("Rivers") else px |> hideGroup("Rivers") }
    px |> clearGroup("River mouths")
    if (!is.null(MOUTHS) && "mouths" %in% input$layers)
      px |> addCircleMarkers(data = MOUTHS, group = "River mouths", radius = 4, weight = 1.2, color = "#FFFFFF",
        fillColor = COL_M, fillOpacity = 0.9, popup = MOUTH_POPUP)
  })
  
  output$layer_notice <- renderUI({
    f <- c(if (is.null(RIVERS)) "Rivers: folder 04_Shapefiles/04_Rivers is empty", if (is.null(MOUTHS)) "River mouths: shapefile missing in 04_Shapefiles/01_Mouths")
    if (length(f)) tags$small(style = paste0("color:", MUTED), paste(f, collapse = " · "))
  })
  
  # ---- statistics ----
  area_row <- reactive(if (is.null(AREAS)) NULL else AREAS[AREAS$fecha == cur(), ][1, ])
  km2 <- function(x, approx = FALSE) paste0(format(round(x), big.mark = ","), " km²", if (approx) " (approx.)" else "")
  output$v_ad <- renderText({ a <- area_row(); if (!is.null(a) && !is.na(a$fecha)) km2(a$area_distal_km2) else km2(day_raster()$nd * CELL_KM2, TRUE) })
  output$v_px <- renderText({ r <- day_raster(); paste(format(r$nd, big.mark = ","), "/", format(r$np, big.mark = ",")) })
  output$v_date <- renderText(fmt_date(cur()))
  
  # ---- driver series: discharge and precipitation (plot, value boxes and correlation) ----
  Qx <- reactive({ req(HAS_Q); q_series("q_total", int_or(input$q_smooth, 1), int_or(input$q_lag, 0)) })
  Px <- reactive({ req(HAS_P); p_series(int_or(input$p_smooth, 1), int_or(input$p_lag, 0)) })
  output$v_q <- renderText({
    if (!HAS_Q) return("n/a")
    q <- Qx()[match(cur(), DATES)]
    if (!is.finite(q)) "no data"
    else sprintf("%s m³/s", formatC(q, format = "f", digits = if (q < 10) 2 else 1, big.mark = ","))
  })
  output$v_p <- renderText({
    if (!HAS_P) return("n/a")
    v <- Px()[match(cur(), DATES)]
    if (!is.finite(v)) "no data"
    else sprintf("%s %s", formatC(v, format = "f", digits = if (abs(v) < 10) 2 else 0, big.mark = ","), P_SHORT)
  })
  
  # anomaly = value minus the mean of that day of the year (15-day circular smoothing), computed inside each mesh period
  anom <- function(x, per) {
    doy <- as.integer(format(DATES, "%j"))
    cl <- as.numeric(tapply(x[per], factor(doy[per], levels = 1:366), mean, na.rm = TRUE))
    cl[!is.finite(cl)] <- mean(cl[is.finite(cl)])
    k <- 7; ex <- c(tail(cl, k), cl, head(cl, k))
    sm <- as.numeric(stats::filter(ex, rep(1 / (2 * k + 1), 2 * k + 1), sides = 2))[(k + 1):(k + 366)]
    x - sm[doy]
  }
  # year-to-year trend = centred 365-day running mean of the anomaly (NA-aware, inside each mesh period); removing it leaves
  # only the day-to-week response of the plume to discharge events
  run365 <- function(a) {
    v <- ifelse(is.finite(a), a, 0); n <- as.numeric(is.finite(a))
    cs <- c(0, cumsum(v)); cn <- c(0, cumsum(n)); i <- seq_along(a)
    lo <- pmax(1, i - 182); hi <- pmin(length(a), i + 182)
    s <- cs[hi + 1] - cs[lo]; k <- cn[hi + 1] - cn[lo]
    ifelse(k >= 180, s / pmax(k, 1), NA_real_)
  }
  anom_dt <- function(x, per) { a <- anom(x, per); a[!per] <- NA_real_; a - run365(a) }
  use_p <- reactive({                                  # which driver is correlated against the plume area
    v <- if (is.null(input$corr_var)) !HAS_Q else identical(input$corr_var, "p")
    if (v && !HAS_P) v <- FALSE
    if (!v && !HAS_Q) v <- TRUE
    v
  })
  corr_info <- reactive({
    req(HAS_CORR)
    up <- use_p()
    x <- if (up) p_series(int_or(input$p_smooth, 1), int_or(input$p_lag, 0))
    else     q_series("q_total", int_or(input$q_smooth, 1), int_or(input$q_lag, 0))
    list(use_p = up,
      raw = lapply(PER, function(p) rho(x, A_D, p)),
      an  = lapply(PER, function(p) rho(anom(x, p), anom(A_D, p), p)),
      dt  = lapply(PER, function(p) rho(anom_dt(x, p), anom_dt(A_D, p), p)))
  }) |> bindCache(paste(c(input$corr_var, input$q_smooth, input$q_lag, input$p_smooth, input$p_lag), collapse = "|"))
  
  # horizontal strip: [method] [GOM3 tile] [NECOFS tile]; big number = seasonal cycle removed, small line = raw series
  output$corr <- renderUI({
    ci <- corr_info(); f <- function(v) if (is.na(v)) "–" else sprintf("%.2f", v)
    dt_on <- isTRUE(input$detrend); up <- ci$use_p
    tile <- function(nm, lab, col) {
      a <- if (dt_on) ci$dt[[nm]] else ci$an[[nm]]; o <- if (dt_on) ci$an[[nm]] else ci$dt[[nm]]; r <- ci$raw[[nm]]; v <- a[1]
      w <- if (is.na(v)) 0 else min(abs(v), 1) * 50                       # meter: 0 in the middle, −1 left, +1 right
      left <- if (is.na(v) || v >= 0) 50 else 50 - w
      div(class = "ctile", style = paste0("border-left-color:", col),
        div(class = "ctile-h", lab),
        div(class = "ctile-v", paste0("ρ = ", f(v))),
        div(class = "ctile-s", if (dt_on) "seasonal cycle and year-to-year trend removed" else "seasonal cycle removed (main value)"),
        div(class = "meter", div(class = "meter-0"), div(class = "meter-f", style = sprintf("left:%.1f%%;width:%.1f%%;background:%s", left, w, col))),
        div(class = "ctile-r", paste0(if (dt_on) "Trend kept: ρ = " else "Trend removed: ρ = ", f(o[1])), tags$span(class = "dot", "·"),
          paste0("Raw series: ρ = ", f(r[1])), tags$span(class = "dot", "·"), paste0("n = ", format(a[2], big.mark = ","), " days")))
    }
    sm <- if (up) int_or(input$p_smooth, 1) else int_or(input$q_smooth, 1)
    lg <- if (up) int_or(input$p_lag, 0)    else int_or(input$q_lag, 0)
    avg <- if (sm == 1) "daily values" else paste0(sm, "-day average")
    nm  <- if (up) "Basin precipitation" else "River discharge"
    col <- if (up) COL_PP else COL_Q
    div(class = "corr-grid",
      div(
        div(class = "cmeth-t", paste0(nm, " vs plume area")),
        div(class = "cmeth-s", style = paste0("color:", col), paste0("Spearman ρ · ", avg, " · lag ", lg, " d")),
        div(class = "cmeth-d", paste0("ρ runs from −1 to 1; closer to 1 means ", tolower(nm),
          " and plume area (distal + proximal) rise and fall together. Each mesh period is computed separately.")),
        div(class = "cmeth-n", paste0("Seasonal cycle removed = each series minus the mean of that day of the year, per mesh. ",
          "Year-to-year trend = the 365-day running mean of that anomaly; removing it keeps only the day-to-week response to events. ",
          "Consecutive days are not independent, so use ρ to compare, not to claim significance.",
          if (up) " The basin is a low-pass filter, so rainfall is expected to correlate less than discharge at lag 0: raise the lag and the averaging window to see it." else ""))
      ),
      tile("GOM3", "GOM3 · 2002–2016", COL_G3),
      tile("NECOFS", "NECOFS · 2017–2023", COL_NE))
  })
  
  # ---- zoom of the series plot: xr = NULL (full series) or c(from, to) as Dates ----
  xr <- reactiveVal(NULL)
  as_d <- function(x) as.Date(round(x), origin = "1970-01-01")
  observeEvent(input$series_brush, {
    b <- input$series_brush; req(b)
    a <- as_d(b$xmin); z <- as_d(b$xmax)
    if (as.numeric(z - a) >= 3) xr(c(max(a, min(DATES)), min(z, max(DATES))))
    session$resetBrush("series_brush")
  })
  observeEvent(input$series_dbl, xr(NULL))
  observeEvent(input$z_all, xr(NULL))
  observeEvent(input$z_year, { y <- format(cur(), "%Y"); xr(c(as.Date(paste0(y, "-01-01")), as.Date(paste0(y, "-12-31")))) })
  observeEvent(input$z_month, { dm <- days_in(format(cur(), "%Y"), format(cur(), "%m")); xr(c(min(dm), max(dm))) })
  
  output$series <- renderPlot({
    h <- session$clientData$output_series_height; w <- session$clientData$output_series_width
    req(h, w, h > 170, w > 240)          # wait until the card has a real size (otherwise: "figure margins too large")
    req(AREAS)
    # whole series, aligned to DATES (a day without data is NA and leaves a gap)
    ii <- match(DATES, AREAS$fecha)
    aw <- AREAS$area_distal_km2[ii]                       # combined plume = distal extent (class >= 1, already includes the proximal core)
    q  <- if (HAS_Q && isTRUE(input$show_q)) Qx() else NULL
    pp <- if (HAS_P && isTRUE(input$show_p)) Px() else NULL
    z <- xr(); xl <- if (is.null(z)) range(DATES) else z
    vis <- DATES >= xl[1] & DATES <= xl[2]                 # y scales follow what is visible
    showq <- !is.null(q)  && any(is.finite(q[vis]))
    showp <- !is.null(pp) && any(is.finite(pp[vis]))
    # the rainfall hangs from the top (hyetograph): area and discharge keep the lower part of the panel
    ytop <- max(aw[vis], 1, na.rm = TRUE) * 1.08           # top of the area / discharge region
    ymax <- if (showp) ytop / (1 - PRECIP_BAND) else ytop  # top of the whole panel
    hband <- ymax - ytop
    qmax <- if (showq) max(q[vis],  na.rm = TRUE) * 1.08 + 1e-9 else NA_real_
    pcap <- if (showp) max(pp[vis], na.rm = TRUE) * 1.05 + 1e-9 else NA_real_
    lw <- if (is.null(z)) 1.1 else 2
    d0 <- cur(); k <- match(d0, DATES)
    par(mar = c(3, 4.6, 2.2, if (showq || showp) 4.8 else 0.8), bg = NA, col.axis = MUTED, col.lab = MUTED, fg = MUTED)
    plot(DATES, aw, type = "n", xlim = xl, ylim = c(0, ymax), xlab = "", ylab = "Area (km²)",
      las = 1, bty = "n", xaxt = "n", yaxt = "n", xaxs = "i")
    axis.Date(1, x = xl)
    ytk <- pretty(c(0, ytop), n = 5); ytk <- ytk[ytk <= ytop]
    axis(2, at = ytk, las = 1)
    abline(v = pretty(xl, n = 8), col = LINE)
    abline(h = ytk, col = LINE)
    # mesh change: GOM3 (to 2016) | NECOFS (from 2017)
    if (as.Date("2017-01-01") > xl[1] && as.Date("2017-01-01") < xl[2]) {
      abline(v = as.Date("2017-01-01"), lty = 3, col = MUTED)
      text(as.Date("2017-01-01"), ymax, "GOM3 | NECOFS", adj = c(0.5, -0.4), cex = 0.75, col = MUTED, xpd = NA)
    }
    # month shown on the map (light band)
    dm <- days_in(format(d0, "%Y"), format(d0, "%m"))
    rect(min(dm) - 0.5, 0, max(dm) + 0.5, ymax, col = adjustcolor(ACCENT, 0.16), border = NA)
    lines(DATES, aw, lwd = lw, col = COL_D)
    if (showq) {                                                          # discharge on its own (right) axis, same dates
      # No second plot() / par(new = TRUE): Shiny replays the recorded plot when the card is resized and that fails ("invalid graphics state").
      # The discharge is rescaled to the left axis and the right axis is drawn with the real values as labels.
      lines(DATES, q / qmax * ytop, lwd = lw, col = COL_Q, lty = 1)
      tk <- pretty(c(0, qmax), n = 5); tk <- tk[tk <= qmax]
      axis(4, at = tk / qmax * ytop, labels = tk, col = COL_Q, col.axis = COL_Q, col.ticks = COL_Q, las = 1)
      mtext("Discharge (m³/s)", side = 4, line = 3.3, col = COL_Q)
    }
    if (showp) {                                                          # rainfall: bars hanging from the top of the panel
      # One bar per day is unreadable over the full series: ~8,000 days in ~1,400 px means several
      # days land on the same pixel column and the band turns into a solid block. When that happens
      # the days are grouped into pixel-wide blocks and only the WETTEST day of each block is drawn,
      # at its own date. Max (not sum or mean) keeps the bar height in real mm/day, so the axis means
      # the same at every zoom level. Zoom in past one day per pixel and every day is drawn again.
      iv <- which(vis & is.finite(pp))
      npx <- max(50, floor((w %||% 1400) * 0.80))                         # usable plot width in pixels
      if (length(iv) > npx) {                                             # more days than pixels: thin them out
        blk <- as.integer(cut(as.numeric(DATES[iv]), breaks = npx, labels = FALSE))
        best <- tapply(seq_along(iv), blk, function(j) iv[j][which.max(pp[iv[j]])])
        iv <- sort(unlist(best, use.names = FALSE))
      }
      segments(DATES[iv], ymax, DATES[iv], ymax - pmin(pp[iv], pcap) / pcap * hband,
        col = COL_PP, lwd = if (is.null(z)) 1 else 1.6)
      abline(h = ytop, col = LINE)
      ptk <- pretty(c(0, pcap), n = 3); ptk <- ptk[ptk <= pcap]
      axis(4, at = ymax - ptk / pcap * hband, labels = ptk, col = COL_PP, col.axis = COL_PP, col.ticks = COL_PP, las = 1, cex.axis = 0.85)
      text(xl[1], ymax, paste0(" ", P_SHORT), adj = c(0, 1.5), cex = 0.78, col = COL_PP, font = 2)
    }
    # moving bar = date shown on the map, with a dot on each series
    abline(v = d0, lwd = 2, col = INK)
    pts <- list(list(aw[k], COL_D),
      list(if (showq) q[k] / qmax * ytop else NA_real_, COL_Q),
      list(if (showp) ymax - pmin(pp[k], pcap) / pcap * hband else NA_real_, COL_PP))
    for (p in pts) if (is.finite(p[[1]])) points(d0, p[[1]], pch = 21, bg = p[[2]], col = "#FFFFFF", cex = 1.3)
    if (d0 >= xl[1] && d0 <= xl[2]) {                      # label on the bar at ~4,000 km2 (kept inside the area region)
      yl <- min(4000, ytop * 0.93); lab <- fmt_date(d0); right <- d0 > mean(xl)
      wd <- strwidth(lab, cex = 0.85, font = 2); hh <- strheight(lab, cex = 0.85, font = 2); dx <- as.numeric(diff(xl)) * 0.008
      x0 <- if (right) d0 - dx - wd else d0 + dx
      rect(x0 - dx * 0.6, yl - hh * 0.9, x0 + wd + dx * 0.6, yl + hh * 0.9, col = adjustcolor("#FFFFFF", 0.85), border = NA)
      text(x0, yl, lab, adj = c(0, 0.5), cex = 0.85, col = INK, font = 2)
    }
    legend("top", inset = c(0, -1.6 * par("csi") / par("pin")[2]), xpd = NA, cex = 0.9,
      legend = c("Plume area (distal + proximal)", if (showq) "Discharge (right axis)", if (showp) paste0("Precipitation (top, ", P_SHORT, ")")),
      col = c(COL_D, if (showq) COL_Q, if (showp) COL_PP), lwd = 3, lty = 1, bty = "n", horiz = TRUE, text.col = INK)
  }, res = 96, execOnResize = TRUE)       # re-run the code on resize instead of replaying the recorded plot (replayPlot fails: "invalid graphics state")
  
  # ---- (1) salinity vs buoys ----
  buoy_sel <- reactiveVal(if (HAS_BV) BUOYS$boya[1] else NULL)
  output$buoy_map <- renderLeaflet({
    req(HAS_BV)
    leaflet(BUOYS, options = leafletOptions(zoomControl = TRUE)) |>
      addProviderTiles(providers$Esri.OceanBasemap) |>
      fitBounds(min(BUOYS$lon) - 0.6, min(BUOYS$lat) - 0.4, max(BUOYS$lon) + 0.6, max(BUOYS$lat) + 0.4) |>
      addCircleMarkers(~lon, ~lat, layerId = ~boya, radius = 11, weight = 2, color = INK, fillColor = ~unname(COL_RATE[rating]), fillOpacity = 0.95,
        label = ~paste0(boya, " · ", zone, " · ", rating), labelOptions = labelOptions(textsize = "12px")) |>
      addLabelOnlyMarkers(~lon, ~lat, label = ~boya, labelOptions = labelOptions(noHide = TRUE, direction = "right", textOnly = TRUE,
        offset = c(10, 0), style = list("font-weight" = "700", "font-size" = "13px", "color" = INK)))
  })
  observeEvent(input$buoy_map_marker_click, { id <- input$buoy_map_marker_click$id; if (!is.null(id)) buoy_sel(id) })
  observeEvent(input$buoy_pick, buoy_sel(input$buoy_pick))
  observe({                                                   # highlight the selected buoy on the map
    req(HAS_BV, buoy_sel()); b <- BUOYS[BUOYS$boya == buoy_sel(), ]
    leafletProxy("buoy_map") |> clearGroup("sel") |>
      addCircleMarkers(b$lon, b$lat, radius = 17, weight = 3, color = ACCENT, fill = FALSE, group = "sel")
  })
  output$buoy_table <- renderUI({
    req(HAS_BV)
    t <- merge(BV, BUOYS[, c("boya", "zone")], by = "boya"); t <- t[order(t$boya, t$periodo), ]
    rows <- lapply(seq_len(nrow(t)), function(i) {
      x <- t[i, ]
      tags$tr(class = if (identical(x$boya, buoy_sel())) "sel" else NULL, style = "cursor:pointer",
        onclick = sprintf("Shiny.setInputValue('buoy_pick', '%s', {priority: 'event'})", x$boya),
        tags$td(tags$b(x$boya)), tags$td(class = "l", x$zone), tags$td(x$periodo), tags$td(format(x$n, big.mark = ",")),
        tags$td(sprintf("%.2f", x$r)), tags$td(sprintf("%+.2f", x$sesgo)), tags$td(sprintf("%.2f", x$rmse)),
        tags$td(tags$span(class = "bv-rate", style = paste0("background:", COL_RATE[x$rating]), x$rating)))
    })
    tags$table(class = "bv-tab", tags$thead(tags$tr(lapply(c("Buoy", "Zone", "Period", "Days", "r", "Bias (psu)", "RMSE (psu)", "Rating"), tags$th))),
      tags$tbody(rows))
  })
  output$buoy_series <- renderPlot({
    req(HAS_BV, HAS_BP, buoy_sel())
    p <- BP[BP$boya == buoy_sel() & (is.finite(BP$fv_media) | is.finite(BP$ob_media)), ]; req(nrow(p) > 0)
    p <- p[order(p$fecha), ]
    full <- data.frame(fecha = seq(min(p$fecha), max(p$fecha), by = "day")); p <- merge(full, p, all.x = TRUE)   # gaps stay gaps
    yl <- range(c(p$fv_media, p$ob_media), na.rm = TRUE); yl <- yl + c(-0.05, 0.05) * diff(yl)
    par(mar = c(2.2, 4.6, 3.4, 1), bg = NA, col.axis = MUTED, col.lab = MUTED, fg = MUTED)
    plot(p$fecha, p$ob_media, type = "n", ylim = yl, xlab = "", ylab = "Surface salinity (psu)", las = 1, bty = "n", xaxt = "n")
    axis.Date(1, x = range(p$fecha)); grid(nx = NA, ny = NULL, col = LINE, lty = 1); abline(v = pretty(range(p$fecha), n = 10), col = LINE)
    if (as.Date("2017-01-01") > min(p$fecha) && as.Date("2017-01-01") < max(p$fecha)) abline(v = as.Date("2017-01-01"), lty = 3, col = MUTED)
    lines(p$fecha, p$fv_media, col = adjustcolor(ACCENT, 0.85), lwd = 1.1)   # model below, buoy on top
    lines(p$fecha, p$ob_media, col = INK, lwd = 1)
    if (cur() >= min(p$fecha) && cur() <= max(p$fecha)) abline(v = cur(), lwd = 1.6, col = COL_P)
    b <- BUOYS[BUOYS$boya == buoy_sel(), ]; m <- BV[BV$boya == buoy_sel(), ]
    title(paste0(b$boya, " · ", b$zone, "   ", paste(sprintf("%s: r %.2f, bias %+.2f psu", m$periodo, m$r, m$sesgo), collapse = "  |  ")),
      adj = 0, cex.main = 0.95, font.main = 2, col.main = INK, line = 2.2)
    legend("top", c("Buoy (NERACOOS, daily mean)", "FVCOM (nearest node, daily mean)"), col = c(INK, ACCENT), lwd = 2.5, bty = "n", horiz = TRUE,
      cex = 0.85, text.col = INK, inset = c(0, -1.25 * par("csi") / par("pin")[2]), xpd = NA)
  }, res = 96, execOnResize = TRUE)
  observeEvent(input$buoy_series_click, {                    # click the series -> that date on the map
    x <- input$buoy_series_click$x; req(is.finite(x))
    go_to(as.Date(round(x), origin = "1970-01-01"))
  })
  
  # ---- (3) model salinity vs OLCI turbidity, no thresholds ----
  vs_keep <- function(v) {
    if (!is.null(input$vs_mesh) && input$vs_mesh != "__all__") v <- v[v$malla == input$vs_mesh, ]
    if (!is.null(input$vs_season) && input$vs_season != "__all__") v <- v[v$month_n %in% SEASONS[[input$vs_season]], ]
    v
  }
  vs_data <- reactive({ req(HAS_VS); v <- vs_keep(VS); v$tsm_diff <- v$tsm_dentro - v$tsm_fuera; v })
  vs_cls <- reactive({
    req(!is.null(VSC)); v <- vs_keep(VSC); req(nrow(v) > 0)
    k <- intersect(names(CLASS_LAB), unique(v$clase))
    data.frame(class_bin = k, med = sapply(k, function(x) median(v$tsm_res[v$clase == x])),
      q1 = sapply(k, function(x) quantile(v$tsm_res[v$clase == x], 0.25)), q3 = sapply(k, function(x) quantile(v$tsm_res[v$clase == x], 0.75)),
      n = sapply(k, function(x) sum(v$clase == x)))
  })
  output$vs_tiles <- renderUI({
    v <- vs_data(); d <- v$tsm_diff
    tile <- function(k, val, sub, ok) div(class = paste("vs-tile", if (isTRUE(ok)) "ok"), div(class = "k", k), div(class = "v", val, " ", tags$small(sub)))
    cl <- if (!is.null(VSC)) tryCatch(vs_cls(), error = function(e) NULL) else NULL
    fr <- if (!is.null(cl) && any(cl$class_bin %in% c("1-2", "2-4", ">4"))) {         # pixels >= 1 psu fresher than water at the same distance
      x <- vs_keep(VSC); x <- x[x$clase %in% c("1-2", "2-4", ">4"), ]; 10^median(x$tsm_res) } else NA
    div(class = "vs-tiles",
      tile("Days with OLCI and model salinity", format(nrow(v), big.mark = ","), paste0(sum(v$malla == "GOM3"), " GOM3 · ", sum(v$malla == "NECOFS"), " NECOFS"), FALSE),
      tile("Days when the plume water is more turbid than water outside it (above the 1:1 line)",
        if (length(d)) sprintf("%.0f%%", 100 * mean(d > 0)) else "–", if (length(d)) sprintf("of %d days", length(d)) else "", length(d) && mean(d > 0) > 0.5),
      tile("TSM inside / outside the plume (median day)", if (length(d)) sprintf("×%.2f", 10^median(d)) else "–", "", length(d) && median(d) > 0),
      tile("TSM where the model water is ≥ 1 psu fresher", if (is.finite(fr)) sprintf("×%.2f", fr) else "–", "vs water at the same distance", is.finite(fr) && fr > 1))
  })
  output$vs_11 <- renderPlot({
    v <- vs_data(); req(nrow(v) > 0)
    x <- 10^v$tsm_fuera; y <- 10^v$tsm_dentro; lim <- range(c(x, y)) * c(0.85, 1.15)
    par(mar = c(4.4, 4.8, 2.6, 1), bg = NA, col.axis = MUTED, col.lab = MUTED, fg = MUTED)
    par(mgp = c(3.2, 0.8, 0))
    plot(x, y, type = "n", log = "xy", xlim = lim, ylim = lim, las = 1, bty = "n", asp = 1, xaxt = "n", yaxt = "n",
      xlab = "TSM outside the plume, same distance from the coast (g/m³)", ylab = "TSM inside the model plume (g/m³)")
    tk <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50, 100, 200); tk <- tk[tk >= lim[1] / 1.5 & tk <= lim[2] * 1.5]
    lb <- format(tk, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
    axis(1, at = tk, labels = lb); axis(2, at = tk, labels = lb, las = 1)
    polygon(c(lim[1], lim[1], lim[2]), c(lim[1], lim[2], lim[2]), col = adjustcolor(COL_NEG, 0.06), border = NA)   # plume more turbid
    abline(v = tk, h = tk, col = LINE); abline(0, 1, col = INK, lwd = 1.5)
    text(lim[2], lim[1], "below the line: plume less turbid", adj = c(1, 0), cex = 0.8, col = MUTED)
    points(x, y, pch = 21, bg = adjustcolor(ifelse(y > x, COL_NEG, "#9AA7B5"), 0.6), col = "#FFFFFF", cex = 1.15)
    k <- which(v$fecha == cur()); if (length(k)) points(x[k], y[k], pch = 21, bg = COL_P, col = INK, cex = 2, lwd = 1.5)
    text(lim[1], lim[2], sprintf("above the line (plume more turbid): %.0f%% of days", 100 * mean(y > x)), adj = c(0, 1), cex = 0.85, col = COL_NEG, font = 2)
    title("1. TSM inside vs outside the model plume (one point = one day)", adj = 0, line = 1, cex.main = 0.95, font.main = 2, col.main = INK)
  }, res = 96, execOnResize = TRUE)
  output$vs_class <- renderPlot({
    cl <- vs_cls(); r <- 10^cl$med; a <- 10^cl$q1; b <- 10^cl$q3; xx <- seq_len(nrow(cl)); nx <- nrow(cl)
    colc <- unname(CLASS_COL[cl$class_bin]); yl <- range(c(a, b, 1)) * c(0.80, 1.12)   # extra room at the bottom for the ×1 label
    par(mar = c(6.4, 4.8, 2.6, 1), bg = NA, col.axis = MUTED, col.lab = MUTED, fg = MUTED, mgp = c(3.2, 1, 0))
    plot(xx, r, type = "n", xlim = c(0.5, nx + 0.5), ylim = yl, log = "y", las = 1, bty = "n", xaxt = "n",
      xlab = "", ylab = "TSM ÷ TSM of water at the same distance (×)")
    ks <- which(cl$class_bin == "saltier"); kf <- which(cl$class_bin != "saltier")      # background: sea side vs river side
    if (length(ks)) rect(min(ks) - 0.5, yl[1], max(ks) + 0.5, yl[2], col = adjustcolor(CLASS_COL[["saltier"]], 0.08), border = NA)
    if (length(kf)) rect(min(kf) - 0.5, yl[1], max(kf) + 0.5, yl[2], col = adjustcolor(CLASS_COL[["1-2"]], 0.07), border = NA)
    grid(nx = NA, ny = NULL, col = LINE, lty = 1); abline(h = 1, col = INK, lwd = 1.2, lty = 2)
    text(0.55, yl[1] * 1.015, "dashed line ×1 = as turbid as water at the same distance", adj = c(0, 0), cex = 0.78, col = MUTED)   # bottom-left corner, clear of points and band
    polygon(c(xx, rev(xx)), c(a, rev(b)), col = adjustcolor("#9C8B70", 0.18), border = NA)
    lines(xx, r, col = "#7A6A55", lwd = 2.2)
    points(xx, r, pch = 21, bg = colc, col = "#FFFFFF", cex = 2, lwd = 1.5)
    text(xx, r, sprintf("×%.2f", r), pos = 3, offset = 0.9, cex = 0.85, col = INK, font = 2)
    axis(1, at = xx, labels = CLASS_LAB[cl$class_bin])
    mtext("How much fresher than water at the same distance from the coast (psu)", side = 1, line = 2.6, col = MUTED)
    mtext("← saltier (sea water)", side = 1, line = 4.4, at = 0.5, adj = 0, col = CLASS_COL[["saltier"]], font = 2, cex = 0.9)
    mtext("fresher = more river water →", side = 1, line = 4.4, at = nx + 0.5, adj = 1, col = CLASS_COL[[">4"]], font = 2, cex = 0.9)
    title("2. The fresher the model water, the more turbid (median day; band = IQR)", adj = 0, line = 1, cex.main = 0.95, font.main = 2, col.main = INK)
  }, res = 96, execOnResize = TRUE)
  observeEvent(input$vs_11_click, {
    v <- vs_data(); v$lx <- log10(10^v$tsm_fuera); v$ly <- log10(10^v$tsm_dentro)
    cl <- input$vs_11_click; cl$x <- log10(cl$x); cl$y <- log10(cl$y)
    d <- (v$lx - cl$x)^2 + (v$ly - cl$y)^2; if (length(d) && min(d) < 0.01) jump_to(v$fecha[which.min(d)])
  })
  
  # click on a validation point -> show that day on the map (and in the series)
  jump_to <- function(d) go_to(d)
  
  # click on the series -> jump to that date (the bar and the map follow)
  observeEvent(input$series_click, {
    x <- input$series_click$x; req(is.finite(x))
    go_to(as.Date(round(x), origin = "1970-01-01"))
  })
  
  session$onSessionEnded(function() try(nc_close(nc), silent = TRUE))
}

shinyApp(ui, server)
