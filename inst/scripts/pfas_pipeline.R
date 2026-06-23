#!/usr/bin/env Rscript
# =============================================================================
# PFAS Screening Pipeline
# =============================================================================
# Loads a marker table, converts drift time to CCS via the UNIFI / Waters
# Connect API, runs the full PFAS screening analysis, and saves the results.
#
# Usage:
#   1. Fill in the CONFIGURATION section below.
#   2. Source this script or run it from the command line:
#        Rscript inst/scripts/pfas_pipeline.R
#
# Requirements:
#   - msmarkr package installed
#   - arcMS package installed (for DT→CCS conversion)
#   - An active UNIFI / Waters Connect API connection (or SSH tunnel running)
# =============================================================================

library(msmarkr)
library(data.table)

`%||%` <- function(a, b) if (!is.null(a)) a else b

# =============================================================================
# CONFIGURATION — edit this section
# =============================================================================

## -- Marker table -----------------------------------------------------------
MT_FILE <- "/media/julien/Data/SynologyDrive/markertables/NORMAN-EIL-PFAS/NORMAN_PFAS_NEG_markertable.csv"   # .csv (UNIFI), .csv (MZmine), or .rds

## -- UNIFI / Waters Connect connection --------------------------------------
## Use load_unifi_connections() to see available profiles, or fill manually.
## Example:
   profiles <- load_unifi_connections()
#   print(sapply(profiles, `[[`, "name"))

CONNECTION_PROFILE <- 1   # index into load_unifi_connections(), or set URLs below

# Override individual fields if needed (leave NULL to use profile values):
UNIFI_API_URL   <- NULL   # e.g. "http://localhost:50034/unifi/v1"
UNIFI_AUTH_URL  <- NULL   # e.g. "http://localhost:50333/identity/connect/token"
UNIFI_USER      <- "administrator"
UNIFI_PASSWORD  <- "administrator"

## -- UNIFI analysis / sample ------------------------------------------------
## The sample used to calibrate CCS values. Find it by running the discovery
## helpers below (set DISCOVER_MODE <- TRUE on first run to print options).
DISCOVER_MODE    <- FALSE     # set TRUE to browse folders/analyses and exit
FOLDER_SEARCH    <- NULL      # filter folders by name fragment, e.g. "PFAS"
ANALYSIS_NAME    <- NULL      # filter analyses by name fragment
SAMPLE_INDEX     <- 1L        # which sample to use from the matched analysis

## -- PFAS analysis parameters -----------------------------------------------
MZ_TOLERANCE_PPM     <- 10
CCS_PERCENT          <- 2
PREDICTED_CCS_EXTRA  <- 10
EXPERIMENTAL_CCS_EXTRA <- 0
KMD_TOLERANCE        <- 0.001
MD_LOWER             <- -0.11
MD_UPPER             <-  0.12
POLARITY             <- "negative"
REPEATING_UNITS_PATH <- pfas_default_repeating_units()   # NULL = use bundled
CCS_LIBRARY_PATH     <- pfas_default_ccs_library()       # NULL = use bundled

## -- Output -----------------------------------------------------------------
OUTPUT_CSV <- sub("\\.[^.]+$", "_pfas_results.csv", basename(MT_FILE))
OUTPUT_RDS <- sub("\\.[^.]+$", "_pfas_results.rds", basename(MT_FILE))

# =============================================================================
# STEP 1: Load marker table
# =============================================================================

message("\n[1/4] Loading marker table: ", MT_FILE)

ext <- tolower(tools::file_ext(MT_FILE))
mt  <- if (ext == "rds") {
  markertable_prep_rds(readRDS(MT_FILE), basename(MT_FILE))
} else {
  # Auto-detect UNIFI vs MZmine CSV by column names
  header <- names(data.table::fread(MT_FILE, nrows = 0))
  if ("row ID" %in% header || "row m/z" %in% header) {
    markertable_prep_mzmine(data.table::fread(MT_FILE), basename(MT_FILE))
  } else {
    markertable_prep(data.table::fread(MT_FILE), basename(MT_FILE))
  }
}

message("  Loaded: ", nrow(mt[[2]]), " markers, ", ncol(mt[[1]]), " samples")

# =============================================================================
# STEP 2: Connect to UNIFI
# =============================================================================

if (!requireNamespace("arcMS", quietly = TRUE))
  stop("Package 'arcMS' is required for DT-to-CCS conversion.\n",
       "Install it or skip to Step 4 if CCS values are already present.")

message("\n[2/4] Connecting to UNIFI...")

profiles <- load_unifi_connections()
profile  <- profiles[[CONNECTION_PROFILE]]

api_url  <- UNIFI_API_URL  %||% profile$api_url
auth_url <- UNIFI_AUTH_URL %||% profile$auth_url

if (is.null(api_url) || is.null(auth_url))
  stop("No API URL found. Set CONNECTION_PROFILE to a profile with api_url, ",
       "or set UNIFI_API_URL / UNIFI_AUTH_URL manually.")

message("  API:  ", api_url)
message("  Auth: ", auth_url)

con <- arcMS::create_connection_params(
  apihosturl = api_url,
  identityurl = auth_url,
  username    = UNIFI_USER,
  password    = UNIFI_PASSWORD
)
message("  Connected.")

# =============================================================================
# DISCOVER MODE: print available folders / analyses and exit
# =============================================================================

if (DISCOVER_MODE) {
  message("\n--- DISCOVER MODE ---")

  message("\nFolders:")
  folders <- arcMS::folders_search(con)
  folders_dt <- data.table::as.data.table(folders)
  if (!is.null(FOLDER_SEARCH))
    folders_dt <- folders_dt[grepl(FOLDER_SEARCH, path, ignore.case = TRUE)]
  print(folders_dt[, .(id, name, path)])

  if (nrow(folders_dt) > 0) {
    folder_id <- folders_dt$id[1]
    message("\nAnalyses in first matching folder (id: ", folder_id, "):")
    analyses <- data.table::as.data.table(arcMS::analysis_search(folder_id, con))
    print(analyses)

    if (nrow(analyses) > 0) {
      analysis_id <- analyses[[grep("^[Ii]d$", names(analyses))[1]]][1]
      message("\nSamples in first analysis (id: ", analysis_id, "):")
      samples <- data.table::as.data.table(arcMS::get_samples_list(analysis_id, con))
      print(samples)
    }
  }

  message("\nSet DISCOVER_MODE <- FALSE, then fill in FOLDER_SEARCH, ",
          "ANALYSIS_NAME and SAMPLE_INDEX based on the above and re-run.")
  quit(save = "no", status = 0)
}

# =============================================================================
# STEP 3: Find sample and convert DT to CCS
# =============================================================================

if ("ccs" %in% names(mt[[2]])) {
  message("\n[3/4] CCS column already present — skipping conversion.")
} else {
  message("\n[3/4] Finding UNIFI analysis and converting DT to CCS...")

  # Find folder
  folders    <- data.table::as.data.table(arcMS::folders_search(con))
  if (!is.null(FOLDER_SEARCH))
    folders  <- folders[grepl(FOLDER_SEARCH, path, ignore.case = TRUE)]
  if (nrow(folders) == 0)
    stop("No folders found matching FOLDER_SEARCH = '", FOLDER_SEARCH, "'. ",
         "Run with DISCOVER_MODE <- TRUE to browse available folders.")
  folder_id  <- folders$id[1]
  message("  Folder: ", folders$path[1])

  # Find analysis
  analyses   <- data.table::as.data.table(arcMS::analysis_search(folder_id, con))
  if (!is.null(ANALYSIS_NAME))
    analyses <- analyses[grepl(ANALYSIS_NAME, get(grep("name|Name", names(analyses), value = TRUE)[1]),
                               ignore.case = TRUE)]
  if (nrow(analyses) == 0)
    stop("No analyses found matching ANALYSIS_NAME = '", ANALYSIS_NAME, "'.")
  id_col     <- grep("^[Ii]d$", names(analyses), value = TRUE)[1]
  analysis_id <- analyses[[id_col]][1]
  message("  Analysis: ", analyses[[grep("name|Name", names(analyses), value = TRUE)[1]]][1])

  # Get sample
  samples    <- data.table::as.data.table(arcMS::get_samples_list(analysis_id, con))
  if (SAMPLE_INDEX > nrow(samples))
    stop("SAMPLE_INDEX (", SAMPLE_INDEX, ") exceeds number of samples (",
         nrow(samples), ").")
  sample_id_col <- grep("^[Ii]d$|^ID$", names(samples), value = TRUE)[1]
  sample_id  <- samples[[sample_id_col]][SAMPLE_INDEX]
  name_col   <- grep("name|Name", names(samples), value = TRUE)
  if (length(name_col) > 0)
    message("  Sample: ", samples[[name_col[1]]][SAMPLE_INDEX], " (id: ", sample_id, ")")

  # Convert
  mt <- convert_dt_to_ccs(mt, sample_id = sample_id, connection_params = con)
  message("  CCS conversion complete.")
}

# =============================================================================
# STEP 4: Run PFAS screening
# =============================================================================

message("\n[4/4] Running PFAS screening...")

results <- pfas_analyze_markertable(
  mt                      = mt,
  repeating_units_path    = REPEATING_UNITS_PATH,
  ccs_library_path        = CCS_LIBRARY_PATH,
  mz_tolerance_ppm        = MZ_TOLERANCE_PPM,
  ccs_percent             = CCS_PERCENT,
  predicted_ccs_extra     = PREDICTED_CCS_EXTRA,
  experimental_ccs_extra  = EXPERIMENTAL_CCS_EXTRA,
  kmd_tolerance           = KMD_TOLERANCE,
  md_lower                = MD_LOWER,
  md_upper                = MD_UPPER,
  polarity                = POLARITY
)

# Summary
score_summary <- results[, .N, by = Score][order(Score)]
message("\nResults summary:")
print(score_summary)
message("\nTotal features screened: ", nrow(results))
message("Features with A/C/D score (PFAS candidates): ",
        results[!Score %in% c("E"), .N])

# =============================================================================
# SAVE RESULTS
# =============================================================================

data.table::fwrite(results, OUTPUT_CSV)
saveRDS(results, OUTPUT_RDS)
message("\nResults saved to:\n  ", OUTPUT_CSV, "\n  ", OUTPUT_RDS)


pl = msmarkr::pfas_3d_plot(results)

pl <- pl %>%
  layout(
    scene = list(
      camera = list(
        eye = list(x = 2, y = -2, z = 0.1),
        up  = list(x = 0, y = 0, z = 1)
      )
    )
  )

pl

plotly::save_image(pl, "plot.pdf", 
                   #width = 3000,
                   #height = 3000,
                   scale = 3
                   )
