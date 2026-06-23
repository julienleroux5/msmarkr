# ============================================================================
# PFAS Screening Analysis
#
# Workflow: prepare features -> library matching -> Kendrick series -> scoring
# ============================================================================

# ---- Internal helpers (not exported) ----------------------------------------

#' Default Path for PFAS Repeating Units CSV
#'
#' Returns the path to the bundled or external repeating units file.
#'
#' @return A file path, or \code{NULL} if not found.
#' @export
pfas_default_repeating_units <- function() {
  # Check bundled data first, then external path
  pkg <- system.file("extdata", "REPEATING_UNITS_INPUT.csv", package = "msmarkr")
  if (nzchar(pkg)) return(pkg)
  path <- file.path("..", "FlouroMatch_IM_V2", "Scripts&Libs", "REPEATING_UNITS_INPUT.csv")
  if (file.exists(path)) path else NULL
}

#' Default Path for PFAS CCS Library CSV
#'
#' Returns the path to the bundled or external CCS library file.
#'
#' @return A file path, or \code{NULL} if not found.
#' @export
pfas_default_ccs_library <- function() {
  pkg <- system.file("extdata", "2025_PFAS_CCS_Libs_Updated.csv", package = "msmarkr")
  if (nzchar(pkg)) return(pkg)
  path <- file.path("..", "FlouroMatch_IM_V2", "Scripts&Libs", "2025_PFAS_CCS_Libs_Updated.csv")
  if (file.exists(path)) path else NULL
}

#' @noRd
pfas_first_col <- function(data, candidates) {
  hits <- candidates[candidates %in% names(data)]
  if (length(hits) == 0) NA_character_ else hits[1]
}

#' @noRd
pfas_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

#' @noRd
pfas_mass_from_formula <- function(formula) {
  mol <- Rdisop::getMolecule(formula, maxisotopes = 1)
  as.numeric(as.data.frame(mol)$exactmass[1])
}

# ---- Data loading helpers ---------------------------------------------------

#' Load All PFAS Repeating Units
#'
#' Reads the repeating units CSV (including disabled entries) for UI display.
#'
#' @param path Path to the repeating units CSV file. Defaults to the bundled
#'   package data or the external FlouroMatch directory.
#'
#' @return A \code{data.table} with columns \code{Name}, \code{Formula}, and
#'   \code{Enabled}.
#'
#' @export
pfas_all_repeating_units <- function(path = pfas_default_repeating_units()) {
  if (is.null(path) || !file.exists(path)) {
    return(data.table::data.table(Name = "[CF2]n", Formula = "CF2", Enabled = TRUE))
  }
  units <- data.table::fread(path, encoding = "UTF-8")
  data.table::setnames(units, names(units), trimws(names(units)))
  units[, Enabled := toupper(trimws(as.character(Enabled))) %in% c("TRUE", "T", "1", "YES")]
  units[!is.na(Formula) & Formula != ""]
}

#' Load Enabled PFAS Repeating Units
#'
#' Returns only the enabled repeating units, with optional override via
#' \code{selected_names}.
#'
#' @inheritParams pfas_all_repeating_units
#' @param selected_names Character vector of unit names to select. If
#'   \code{NULL}, the \code{Enabled} column in the CSV is used.
#'
#' @return A \code{data.table} of selected repeating units.
#'
#' @export
pfas_load_repeating_units <- function(path = pfas_default_repeating_units(),
                                      selected_names = NULL) {
  all_units <- pfas_all_repeating_units(path)
  if (!is.null(selected_names)) {
    return(all_units[Name %in% selected_names])
  }
  all_units[Enabled == TRUE]
}

# ---- Core analysis functions ------------------------------------------------

#' Prepare Features from a Marker Table for PFAS Screening
#'
#' Extracts m/z, RT, DT, CCS, C13 isotope intensity, and maximum abundance
#' from a marker table list. Column names are auto-detected.
#'
#' @param mt A marker table list (with elements \code{[[1]]} = data matrix,
#'   \code{[[2]]} = variable metadata).
#' @param selected_samples Character vector of sample names to use for
#'   computing maximum abundance. If \code{NULL}, all samples are used.
#'
#' @return A \code{data.table} with columns \code{PrimaryId}, \code{mz},
#'   \code{RT}, \code{DT}, \code{CCS}, \code{C13}, \code{Max_Abundance}.
#'
#' @export
pfas_prepare_features <- function(mt, selected_samples = NULL) {
  variablemetadata <- data.table::copy(mt[[2]])
  datamatrix <- data.table::copy(mt[[1]])
  data <- cbind(variablemetadata, datamatrix)
  mz_col  <- pfas_first_col(data, c("mz", "m.z", "Mass", "MassToCharge", "PrecursorMz"))
  rt_col  <- pfas_first_col(data, c("RetentionTime", "RT", "rt"))
  dt_col  <- pfas_first_col(data, c("DriftTime", "DT", "dt"))
  ccs_col <- pfas_first_col(data, c("CCS", "ccs", "CollisionCrossSection"))
  id_col  <- pfas_first_col(data, c("PrimaryId", "row.ID", "FeatureID", "id"))
  c13_col <- pfas_first_col(data, c("C13", "c13", "M.1", "M1", "Isotope_M1", "isotope"))
  if (is.na(mz_col)) stop("No m/z column found in the selected marker table.", call. = FALSE)
  if (is.na(id_col)) stop("No marker id column found in the selected marker table.", call. = FALSE)

  all_sample_cols <- setdiff(names(datamatrix), names(variablemetadata))
  if (length(all_sample_cols) == 0) all_sample_cols <- names(datamatrix)
  if (!is.null(selected_samples) && length(selected_samples) > 0) {
    sample_cols <- intersect(selected_samples, all_sample_cols)
    if (length(sample_cols) == 0) sample_cols <- all_sample_cols
  } else {
    sample_cols <- all_sample_cols
  }

  max_abundance <- if (length(sample_cols) > 0) {
    apply(datamatrix[, ..sample_cols], 1, function(x) max(pfas_numeric(x), na.rm = TRUE))
  } else {
    rep(NA_real_, nrow(data))
  }
  max_abundance[is.infinite(max_abundance)] <- NA_real_

  features <- data.table::data.table(
    PrimaryId     = as.character(data[[id_col]]),
    mz            = pfas_numeric(data[[mz_col]]),
    RT            = if (!is.na(rt_col))  pfas_numeric(data[[rt_col]])  else NA_real_,
    DT            = if (!is.na(dt_col))  pfas_numeric(data[[dt_col]])  else NA_real_,
    CCS           = if (!is.na(ccs_col)) pfas_numeric(data[[ccs_col]]) else NA_real_,
    C13           = if (!is.na(c13_col)) pfas_numeric(data[[c13_col]]) else NA_real_,
    Max_Abundance = max_abundance
  )
  features[!is.na(mz)]
}

#' Apply PFAS Library Matches
#'
#' Matches experimental features against a CCS library using m/z and CCS
#' tolerance. Assigns confidence ranks (1_ for m/z + CCS match, 4_ for
#' m/z-only match, 5_ for no match).
#'
#' @param features A \code{data.table} as returned by
#'   \code{\link{pfas_prepare_features}}.
#' @param library_path Path to the CCS library CSV file.
#' @param mz_tolerance_ppm Numeric. m/z tolerance in ppm.
#' @param ccs_percent Numeric. Total CCS tolerance window as a percentage.
#' @param predicted_ccs_extra Numeric. Additional CCS tolerance for predicted
#'   values.
#' @param experimental_ccs_extra Numeric. Additional CCS tolerance for
#'   experimental values.
#' @param polarity Character. Ionization polarity (\code{"negative"} or
#'   \code{"positive"}).
#'
#' @return The input \code{features} table with added columns for library
#'   match information.
#'
#' @export
pfas_apply_library_matches <- function(features,
                                       library_path = pfas_default_ccs_library(),
                                       mz_tolerance_ppm = 10,
                                       ccs_percent = 2,
                                       predicted_ccs_extra = 10,
                                       experimental_ccs_extra = 0,
                                       polarity = "negative") {
  features[, `:=`(
    ID_Ranked = "5_NoID",
    CCS_source_top = NA_character_,
    CCS_source_all = NA_character_,
    library_name = NA_character_,
    library_formula = NA_character_,
    library_ion_species = NA_character_,
    library_mz = NA_real_,
    library_CCS = NA_real_,
    mz_error_ppm = NA_real_,
    ccs_error_percent = NA_real_
  )]

  if (is.null(library_path) || !file.exists(library_path)) return(features)
  lib <- data.table::fread(library_path, encoding = "UTF-8")
  data.table::setnames(lib, names(lib), trimws(names(lib)))

  polarity_col <- pfas_first_col(lib, c("Polarity", "polarity", "POLARITY"))
  if (!is.na(polarity_col)) {
    lib <- lib[trimws(tolower(get(polarity_col))) == tolower(polarity)]
    if (nrow(lib) == 0) return(features)
  }

  mz_col      <- pfas_first_col(lib, c("MZ", "m.z", "mz"))
  ccs_col     <- pfas_first_col(lib, c("CCS", "ccs"))
  name_col    <- pfas_first_col(lib, c("PREFERRED_NAME", "Name"))
  formula_col <- pfas_first_col(lib, c("FORMULA", "Formula"))
  source_col  <- pfas_first_col(lib, c("CCS_ACQ", "SOURCE", "Source"))
  ion_col     <- pfas_first_col(lib, c("Ion Species", "IonSpecies", "Adduct", "adduct"))
  if (is.na(mz_col)) return(features)

  lib[, lib_mz  := pfas_numeric(get(mz_col))]
  lib[, lib_ccs := if (!is.na(ccs_col)) pfas_numeric(get(ccs_col)) else NA_real_]
  lib <- lib[!is.na(lib_mz)]
  if (nrow(lib) == 0) return(features)

  if (!is.na(source_col)) {
    src_raw  <- tolower(trimws(as.character(lib[[source_col]])))
    src_rank <- data.table::fifelse(grepl("stand", src_raw), 1L,
                data.table::fifelse(grepl("exp",   src_raw), 2L,
                data.table::fifelse(grepl("pred",  src_raw), 3L, 4L)))
    lib <- lib[order(src_rank)]
  }

  for (i in seq_len(nrow(lib))) {
    mz_tol   <- lib$lib_mz[i] * mz_tolerance_ppm / 1e6
    mz_hits  <- which(features$mz >= lib$lib_mz[i] - mz_tol &
                        features$mz <= lib$lib_mz[i] + mz_tol)
    if (length(mz_hits) == 0) next

    lib_name    <- if (!is.na(name_col))    as.character(lib[[name_col]][i])    else "PFAS library match"
    lib_formula <- if (!is.na(formula_col)) as.character(lib[[formula_col]][i]) else NA_character_
    lib_ion     <- if (!is.na(ion_col))     as.character(lib[[ion_col]][i])     else NA_character_
    lib_source  <- if (!is.na(source_col))  as.character(lib[[source_col]][i])  else "Unknown"
    if (is.na(lib_source) || lib_source == "") lib_source <- "Unknown"
    candidate   <- paste(paste0("4_", lib_name), lib_formula, sep = ";")

    for (row in mz_hits) {
      cur <- features$ID_Ranked[row]
      if (grepl("^5_", cur)) {
        features[row, `:=`(
          ID_Ranked       = candidate,
          library_name    = lib_name,
          library_formula = lib_formula,
          library_ion_species = lib_ion,
          library_mz      = lib$lib_mz[i],
          library_CCS     = lib$lib_ccs[i],
          mz_error_ppm    = (mz - lib$lib_mz[i]) / lib$lib_mz[i] * 1e6,
          CCS_source_top  = lib_source,
          CCS_source_all  = lib_source
        )]
      } else if (grepl("^4_", cur)) {
        features[row, `:=`(
          ID_Ranked      = paste(ID_Ranked, candidate, sep = " | "),
          CCS_source_all = paste(CCS_source_all, lib_source, sep = " | ")
        )]
      }
    }

    if (!is.na(lib$lib_ccs[i]) && any(!is.na(features$CCS[mz_hits]))) {
      base_win <- ((ccs_percent / 100) * lib$lib_ccs[i]) / 2
      ccs_win  <- base_win
      if (grepl("pred", lib_source, ignore.case = TRUE)) ccs_win <- ccs_win + predicted_ccs_extra
      if (grepl("exp",  lib_source, ignore.case = TRUE)) ccs_win <- ccs_win + experimental_ccs_extra

      ccs_hits <- mz_hits[!is.na(features$CCS[mz_hits]) &
                            features$CCS[mz_hits] >= lib$lib_ccs[i] - ccs_win &
                            features$CCS[mz_hits] <= lib$lib_ccs[i] + ccs_win]

      if (length(ccs_hits) > 0) {
        ccs_candidate <- paste(paste0("1_", lib_name), lib_formula, sep = ";")
        for (row in ccs_hits) {
          cur <- features$ID_Ranked[row]
          if (grepl("^5_|^4_", cur)) {
            features[row, `:=`(
              ID_Ranked           = ccs_candidate,
              library_name        = lib_name,
              library_formula     = lib_formula,
              library_ion_species = lib_ion,
              library_mz          = lib$lib_mz[i],
              library_CCS         = lib$lib_ccs[i],
              mz_error_ppm        = (mz - lib$lib_mz[i]) / lib$lib_mz[i] * 1e6,
              ccs_error_percent   = (CCS - lib$lib_ccs[i]) / lib$lib_ccs[i] * 100,
              CCS_source_top      = lib_source,
              CCS_source_all      = lib_source
            )]
          } else if (grepl("^1_", cur)) {
            features[row, `:=`(
              ID_Ranked      = paste(ID_Ranked, ccs_candidate, sep = " | "),
              CCS_source_all = paste(CCS_source_all, lib_source, sep = " | ")
            )]
          }
        }
      }
    }
  }
  features
}

#' Add Kendrick Homologous Series to PFAS Features
#'
#' Computes Kendrick mass and defect for each repeating unit, groups features
#' into homologous series, and flags retention time / drift time ordering.
#'
#' @param features A \code{data.table} of PFAS features (from
#'   \code{\link{pfas_apply_library_matches}}).
#' @param repeating_units A \code{data.table} with columns \code{Name} and
#'   \code{Formula}.
#' @param kmd_tolerance Numeric. Tolerance for grouping Kendrick mass defects.
#' @param md_lower Numeric. Lower bound of mass defect filter.
#' @param md_upper Numeric. Upper bound of mass defect filter.
#'
#' @return The input \code{features} table augmented with Kendrick columns,
#'   series membership, and ordering flags.
#'
#' @export
pfas_add_kendrick_series <- function(features, repeating_units,
                                     kmd_tolerance = 0.001,
                                     md_lower = -0.11, md_upper = 0.12) {
  features[, `:=`(
    nominal_mass = round(mz),
    mass_defect = mz - round(mz),
    MD_Filter = mz - round(mz) >= md_lower & mz - round(mz) <= md_upper,
    max_homologous_series_count = 0L,
    max_homologous_series_unit = NA_character_,
    max_homologous_series_id = 0L,
    RT_series = "NA",
    DT_series = "NA"
  )]

  for (i in seq_len(nrow(repeating_units))) {
    unit_name <- make.names(as.character(repeating_units$Name[i]))
    formula <- as.character(repeating_units$Formula[i])
    exact_mass <- tryCatch(pfas_mass_from_formula(formula), error = function(e) NA_real_)
    if (is.na(exact_mass)) next
    nominal_unit_mass <- round(exact_mass)
    km_col <- paste0(unit_name, "_Kendrick_mass")
    nkm_col <- paste0(unit_name, "_nominal_Kendrick_mass")
    kmd_col <- paste0(unit_name, "_Kendrick_mass_defect")
    group_col <- paste0(unit_name, "_KMD_Group")
    series_col <- paste0(unit_name, "_homologous_series")
    count_col <- paste0(unit_name, "_Homologous_series_count")

    features[, (km_col) := mz * (nominal_unit_mass / exact_mass)]
    features[, (nkm_col) := round(get(km_col))]
    features[, (kmd_col) := get(km_col) - get(nkm_col)]
    features[, (group_col) := 0L]
    features[, (series_col) := 0L]
    features[, (count_col) := 0L]

    ordered <- order(features[[kmd_col]])
    group <- 1L
    start <- ordered[1]
    features[start, (group_col) := group]
    if (length(ordered) > 1) {
      group_start_kmd <- features[[kmd_col]][start]
      for (idx in ordered[-1]) {
        if (features[[kmd_col]][idx] - group_start_kmd > kmd_tolerance) {
          group <- group + 1L
          group_start_kmd <- features[[kmd_col]][idx]
        }
        features[idx, (group_col) := group]
      }
    }

    tmp_mod_col <- paste0(unit_name, "_series_mod")
    features[, (tmp_mod_col) := ((get(nkm_col) %% nominal_unit_mass) + nominal_unit_mass) %% nominal_unit_mass]
    series_map <- features[, .(count = data.table::uniqueN(get(nkm_col))), by = c(group_col, tmp_mod_col)]
    series_map <- series_map[count >= 2]
    if (nrow(series_map) > 0) {
      series_map[, series_id := seq_len(.N)]
      features[series_map, (series_col) := i.series_id, on = c(group_col, tmp_mod_col)]
    }
    features[, (tmp_mod_col) := NULL]

    series_counts <- features[get(series_col) > 0, .(count = data.table::uniqueN(get(nkm_col))), by = series_col]
    if (nrow(series_counts) > 0) {
      features[series_counts, (count_col) := i.count, on = series_col]
    }
    features[get(count_col) > max_homologous_series_count,
             `:=`(
               max_homologous_series_count = as.integer(get(count_col)),
               max_homologous_series_unit = as.character(repeating_units$Name[i]),
               max_homologous_series_id = as.integer(get(series_col))
             )]
  }

  features[, `:=`(
    has_2plus_homologous_series = max_homologous_series_count >= 2,
    has_3plus_homologous_series = max_homologous_series_count >= 3
  )]

  pfas_flag_order(features, "RT", "RT_series")
  pfas_flag_order(features, "DT", "DT_series")
  features
}

#' @noRd
pfas_flag_order <- function(features, value_col, out_col) {
  if (!value_col %in% names(features) || all(is.na(features[[value_col]]))) return(invisible(features))
  series_ids <- unique(features[max_homologous_series_count >= 2, max_homologous_series_id])
  series_ids <- series_ids[!is.na(series_ids) & series_ids > 0]
  for (sid in series_ids) {
    rows <- which(features$max_homologous_series_id == sid)
    if (length(rows) < 2) next
    ord <- rows[order(features$nominal_mass[rows])]
    vals <- features[[value_col]][ord]
    if (all(!is.na(vals)) && all(diff(vals) >= 0)) {
      features[ord, (out_col) := paste0(value_col, " ordered")]
    } else {
      features[ord, (out_col) := paste0(value_col, " not ordered")]
    }
  }
  invisible(features)
}

#' Assign PFAS Confidence Scores
#'
#' Scores features based on library match quality (CCS vs mass-only),
#' homologous series membership, and mass defect filter, following the
#' FluoroMatch IM scoring framework (Schymanski confidence levels).
#'
#' **Score ladder** (best to worst):
#' \describe{
#'   \item{A}{CCS + m/z library match, 2+ members in homologous series}
#'   \item{A-}{CCS + m/z library match only}
#'   \item{B+, B, B-}{MS/MS fragment evidence + m/z match — \emph{not assigned
#'     here}: requires fragment spectra not available in UNIFI feature tables}}
#'   \item{C+}{D-graded feature whose homologous series contains an A-graded member}
#'   \item{C}{D-graded feature, 3+ in series, series contains a B-graded member
#'     (currently unreachable without MS/MS data)}
#'   \item{C-}{D-graded feature, 2+ in series, series contains a B-graded member
#'     (currently unreachable without MS/MS data)}
#'   \item{D+}{Mass defect in PFAS range OR m/z library match, 3+ in series}
#'   \item{D}{3+ members in homologous series}
#'   \item{D-}{Mass defect in PFAS range OR m/z library match only}
#'   \item{E}{No PFAS indicators}
#' }
#'
#' @param features A \code{data.table} of PFAS features as returned by
#'   \code{\link{pfas_add_kendrick_series}}.
#'
#' @return The input \code{features} table with added \code{Score},
#'   \code{Score_Description}, and \code{PFAS_rank} columns.
#'
#' @export
pfas_score_features <- function(features) {

  score_order <- c("A", "A-", "B+", "B", "B-", "C+", "C", "C-", "D+", "D", "D-", "E")

  # ---- Pass 1: individual feature scores ------------------------------------

  features[, `:=`(
    Confident_ID     = grepl("^1_", ID_Ranked),   # CCS + m/z library match
    Exact_mass_match = grepl("^1_|^4_", ID_Ranked), # any library match
    Score            = "E",
    Score_Description = "Lvl 5 Schymanski: likely not PFAS"
  )]

  # A: CCS match + 2+ homologous series
  features[Confident_ID == TRUE & has_2plus_homologous_series == TRUE,
           `:=`(Score = "A",
                Score_Description = "Lvl 2 Schymanski: Confident ID (exact mass + CCS) and 2+ in homologous series")]

  # A-: CCS match alone
  features[Confident_ID == TRUE & has_2plus_homologous_series == FALSE,
           `:=`(Score = "A-",
                Score_Description = "Lvl 2 Schymanski: Confident ID by exact mass and CCS")]

  # B+, B, B-: require MS/MS fragment evidence — not assigned (no fragment data)

  # D+: mass defect OR exact mass match, 3+ in series
  features[(MD_Filter == TRUE | Exact_mass_match == TRUE) & has_3plus_homologous_series == TRUE & Score == "E",
           `:=`(Score = "D+",
                Score_Description = "Lvl 5 Schymanski: No ID, possible PFAS: mass defect in PFAS range OR exact mass match, and 3+ in homologous series")]

  # D: 3+ in series only
  features[has_3plus_homologous_series == TRUE & Score == "E",
           `:=`(Score = "D",
                Score_Description = "Lvl 5 Schymanski: No ID, possible PFAS: 3+ in homologous series")]

  # D-: mass defect OR exact mass match only
  features[(MD_Filter == TRUE | Exact_mass_match == TRUE) & Score == "E",
           `:=`(Score = "D-",
                Score_Description = "Lvl 5 Schymanski: No ID, possible PFAS: mass defect in PFAS range OR exact mass match")]

  # ---- Pass 2: C score upgrade (guilt by association) -----------------------
  # D-graded features that are in a homologous series with a higher-graded
  # member are upgraded to C. This mirrors the FluoroMatch IM logic.
  # C+  requires A (or better) in the series.
  # C   requires B (or better) in the series, 3+ members  — unreachable without MS/MS.
  # C-  requires B (or better) in the series, 2+ members  — unreachable without MS/MS.

  in_series <- features[max_homologous_series_id > 0L]

  if (nrow(in_series) > 0) {
    series_key <- c("max_homologous_series_unit", "max_homologous_series_id")

    # Best score per series (as integer index into score_order — lower = better)
    best_per_series <- in_series[,
      .(has_A_in_series = any(Score %in% c("A", "A-")),
        has_B_in_series = any(Score %in% c("B+", "B", "B-"))),
      by = series_key
    ]

    # Join series info back to the full table
    features[best_per_series, `:=`(
      .has_A = i.has_A_in_series,
      .has_B = i.has_B_in_series
    ), on = series_key]
    features[is.na(.has_A), `:=`(.has_A = FALSE, .has_B = FALSE)]

    # C+: D-graded, any A in series (series count already >= 2 since we're in a series)
    features[grepl("^D", Score) & .has_A == TRUE,
             `:=`(Score = "C+",
                  Score_Description = "Lvl 5 Schymanski: Possible ID, possible PFAS: 2+ in homologous series, and at least one confident PFAS identification within homologous series (A- or higher grade)")]

    # C: D-graded (not yet C+), any B in series, 3+ members
    features[grepl("^D", Score) & .has_B == TRUE & max_homologous_series_count >= 3L,
             `:=`(Score = "C",
                  Score_Description = "Lvl 5 Schymanski: Possible ID, possible PFAS: 3+ in homologous series, and at least one highly likely PFAS identification within homologous series (B- or higher grade)")]

    # C-: D-graded (not yet C+ or C), any B in series, 2+ members
    features[grepl("^D", Score) & .has_B == TRUE & max_homologous_series_count >= 2L,
             `:=`(Score = "C-",
                  Score_Description = "Lvl 5 Schymanski: Possible ID, possible PFAS: 2+ in homologous series, and at least one highly likely PFAS identification within homologous series (B- or higher grade)")]

    # Remove temporary columns
    features[, c(".has_A", ".has_B") := NULL]
  }

  # ---- Finalise -------------------------------------------------------------

  features[, Score := factor(Score, levels = score_order, ordered = TRUE)]
  data.table::setorder(features, Score, -max_homologous_series_count, mz)
  features[, PFAS_rank := seq_len(.N)]
  features
}

#' Run Full PFAS Screening Analysis
#'
#' Master function that orchestrates the complete PFAS screening workflow:
#' feature extraction, CCS library matching, Kendrick homologous series
#' detection, and confidence scoring.
#'
#' @param mt A marker table list.
#' @param repeating_units_path Path to the repeating units CSV file.
#' @param ccs_library_path Path to the CCS library CSV file.
#' @param mz_tolerance_ppm Numeric. m/z tolerance in ppm (default 10).
#' @param ccs_percent Numeric. CCS tolerance window as percentage (default 2).
#' @param predicted_ccs_extra Numeric. Extra CCS tolerance for predicted values.
#' @param experimental_ccs_extra Numeric. Extra CCS tolerance for experimental
#'   values.
#' @param kmd_tolerance Numeric. Kendrick mass defect grouping tolerance.
#' @param md_lower Numeric. Lower bound of mass defect filter.
#' @param md_upper Numeric. Upper bound of mass defect filter.
#' @param polarity Character. Ionization polarity.
#' @param selected_samples Character vector of sample names to use.
#' @param selected_units Character vector of repeating unit names to use.
#'
#' @return A \code{data.table} with all features scored and annotated.
#'
#' @export
pfas_analyze_markertable <- function(mt,
                                     repeating_units_path = pfas_default_repeating_units(),
                                     ccs_library_path = pfas_default_ccs_library(),
                                     mz_tolerance_ppm = 10,
                                     ccs_percent = 2,
                                     predicted_ccs_extra = 10,
                                     experimental_ccs_extra = 0,
                                     kmd_tolerance = 0.001,
                                     md_lower = -0.11,
                                     md_upper = 0.12,
                                     polarity = "negative",
                                     selected_samples = NULL,
                                     selected_units = NULL) {
  features <- pfas_prepare_features(mt, selected_samples = selected_samples)
  units    <- pfas_load_repeating_units(repeating_units_path, selected_names = selected_units)
  features <- pfas_apply_library_matches(
    features,
    library_path          = ccs_library_path,
    mz_tolerance_ppm      = mz_tolerance_ppm,
    ccs_percent           = ccs_percent,
    predicted_ccs_extra   = predicted_ccs_extra,
    experimental_ccs_extra = experimental_ccs_extra,
    polarity              = polarity
  )
  features <- pfas_add_kendrick_series(features, units, kmd_tolerance, md_lower, md_upper)
  pfas_score_features(features)
}

# ---- Visualization functions ------------------------------------------------

#' PFAS Score Distribution Plot
#'
#' Bar chart showing the number of features per PFAS confidence score.
#'
#' @param df A \code{data.table} as returned by
#'   \code{\link{pfas_analyze_markertable}}.
#'
#' @return A plotly object.
#'
#' @export
pfas_score_plot <- function(df) {
  counts <- df[, .N, by = Score][order(Score)]
  plotly::plot_ly(counts, x = ~Score, y = ~N, type = "bar",
                  marker = list(color = "#2374ab")) |>
    plotly::layout(xaxis = list(title = "PFAS score"),
                   yaxis = list(title = "Markers"))
}

#' PFAS Kendrick Mass Defect Plot
#'
#' Scatter plot of nominal Kendrick mass vs Kendrick mass defect, colored by
#' PFAS score.
#'
#' @inheritParams pfas_score_plot
#'
#' @return A plotly object.
#'
#' @export
pfas_kmd_plot <- function(df) {
  unit <- df[!is.na(max_homologous_series_unit), max_homologous_series_unit[1]]
  kmd_cols <- grep("_Kendrick_mass_defect$", names(df), value = TRUE)
  nkm_cols <- grep("_nominal_Kendrick_mass$", names(df), value = TRUE)
  if (!is.na(unit)) {
    safe_unit <- make.names(unit)
    kmd_cols <- kmd_cols[grepl(paste0("^", safe_unit, "_"), kmd_cols)]
    nkm_cols <- nkm_cols[grepl(paste0("^", safe_unit, "_"), nkm_cols)]
  }
  if (length(kmd_cols) == 0 || length(nkm_cols) == 0) {
    stop("No Kendrick mass defect columns available. Run PFAS screening first.", call. = FALSE)
  }
  kmd_col <- kmd_cols[1]
  nkm_col <- nkm_cols[1]
  hover <- paste("ID:", df$PrimaryId, "<br>m/z:", round(df$mz, 5),
                 "<br>Score:", df$Score, "<br>Library:", df$library_name,
                 "<br>Series:", df$max_homologous_series_id,
                 "<br>Count:", df$max_homologous_series_count)
  plotly::plot_ly(df, x = df[[nkm_col]], y = df[[kmd_col]], color = ~Score,
                  size = ~pmax(Max_Abundance, 1), sizes = c(5, 35),
                  type = "scattergl", mode = "markers", text = hover,
                  hoverinfo = "text",
                  key = ~PrimaryId, source = "pfasselect") |>
    plotly::layout(xaxis = list(title = "Nominal Kendrick mass"),
                   yaxis = list(title = "Kendrick mass defect"),
                   legend = list(orientation = "h", x = 0, y = -0.25))
}

#' PFAS CCS vs m/z Plot
#'
#' Scatter plot of m/z vs CCS, colored by PFAS score.
#'
#' @inheritParams pfas_score_plot
#'
#' @return A plotly object.
#'
#' @export
pfas_ccs_plot <- function(df) {
  if (!any(!is.na(df$CCS))) {
    stop("No CCS values in this marker table. Convert drift time to CCS first.", call. = FALSE)
  }
  hover <- paste("ID:", df$PrimaryId, "<br>m/z:", round(df$mz, 5),
                 "<br>CCS:", round(df$CCS, 2), "<br>Library:", df$library_name,
                 "<br>Score:", df$Score)
  plotly::plot_ly(df, x = ~mz, y = ~CCS, color = ~Score,
                  type = "scattergl", mode = "markers", text = hover,
                  hoverinfo = "text",
                  key = ~PrimaryId, source = "pfasselect") |>
    plotly::layout(xaxis = list(title = "m/z"),
                   yaxis = list(title = "CCS"),
                   legend = list(orientation = "h", x = 0, y = -0.25))
}

#' PFAS Kaufmann Plot (m/z/eC vs MD/eC)
#'
#' Creates a Kaufmann-style plot using C13 isotope intensity to compute
#' equivalent carbon number (eC). Optionally overlays EPA reference data.
#'
#' @inheritParams pfas_score_plot
#' @param reference_path Path to an EPA reference CSV file (optional).
#'
#' @return A plotly object.
#'
#' @export
pfas_kaufmann_plot <- function(df, reference_path = NULL) {
  if (!any(!is.na(df$C13)) || !any(df$C13 > 0, na.rm = TRUE)) {
    stop(paste0("Kaufmann plot requires a C13 isotope intensity column (M+1) ",
                "in the marker table. This is not exported by UNIFI but may be ",
                "available from MZmine or similar software."), call. = FALSE)
  }

  df2 <- data.table::copy(df[!is.na(C13) & C13 > 0])
  df2[, eC     := C13 / 1.0816]
  df2[, MZ_eC  := mz / eC]
  df2[, MD_eC  := (mz - round(mz)) / eC]

  ref <- NULL
  if (!is.null(reference_path) && file.exists(reference_path)) {
    ref <- tryCatch({
      r <- data.table::fread(reference_path, encoding = "UTF-8")
      data.table::setnames(r, names(r), trimws(names(r)))
      ec_col  <- pfas_first_col(r, c("lib_M_eC", "MZ_eC"))
      mdc_col <- pfas_first_col(r, c("lib_MD_eC", "MD_eC"))
      if (!is.na(ec_col) && !is.na(mdc_col))
        data.table::data.table(MZ_eC = pfas_numeric(r[[ec_col]]),
                               MD_eC = pfas_numeric(r[[mdc_col]]))
      else NULL
    }, error = function(e) NULL)
  }

  hover <- paste("ID:", df2$PrimaryId, "<br>m/z:", round(df2$mz, 5),
                 "<br>Score:", df2$Score, "<br>eC:", round(df2$eC, 2))

  p <- plotly::plot_ly() |>
    plotly::layout(xaxis = list(title = "m/z / eC"),
                   yaxis = list(title = "Mass defect / eC"),
                   legend = list(orientation = "h", x = 0, y = -0.25))

  if (!is.null(ref)) {
    p <- p |> plotly::add_trace(
      data = ref, x = ~MZ_eC, y = ~MD_eC,
      type = "scattergl", mode = "markers",
      name = "EPA reference",
      marker = list(color = "lightgrey", size = 4, opacity = 0.5),
      hoverinfo = "none")
  }

  p |> plotly::add_trace(
    data = df2, x = ~MZ_eC, y = ~MD_eC, color = ~Score,
    type = "scattergl", mode = "markers",
    text = hover, hoverinfo = "text",
    key = ~PrimaryId, source = "pfasselect")
}

#' PFAS Homologous Series Plot
#'
#' Scatter+line plot showing members of each homologous series, colored by
#' PFAS score.
#'
#' @inheritParams pfas_score_plot
#'
#' @return A plotly object.
#'
#' @export
pfas_series_plot <- function(df) {
  series <- df[max_homologous_series_count >= 2]
  if (nrow(series) == 0) {
    stop("No homologous series with 2 or more members found.", call. = FALSE)
  }
  hover <- paste("ID:", series$PrimaryId, "<br>m/z:", round(series$mz, 5),
                 "<br>Series:", series$max_homologous_series_id,
                 "<br>Unit:", series$max_homologous_series_unit)
  plotly::plot_ly(series, x = ~mz, y = ~max_homologous_series_id, color = ~Score,
                  type = "scattergl", mode = "markers+lines",
                  split = ~max_homologous_series_id,
                  text = hover, hoverinfo = "text") |>
    plotly::layout(xaxis = list(title = "m/z"),
                   yaxis = list(title = "Homologous series"),
                   showlegend = FALSE)
}

#' PFAS 3D Plot (m/z vs RT vs CCS/DT)
#'
#' 3D scatter plot with m/z, retention time, and CCS (or drift time) axes.
#' Homologous series members are connected by lines.
#'
#' @inheritParams pfas_score_plot
#'
#' @return A plotly object.
#'
#' @export
pfas_3d_plot <- function(df) {
  use_ccs <- any(!is.na(df$CCS))
  use_dt  <- any(!is.na(df$DT))
  if (!use_ccs && !use_dt) {
    stop("3D plot requires CCS or drift time values in the marker table.", call. = FALSE)
  }
  if (all(is.na(df$RT))) {
    stop("3D plot requires retention time values in the marker table.", call. = FALSE)
  }

  z_col   <- if (use_ccs) "CCS" else "DT"
  z_label <- if (use_ccs) "CCS (\u00c5\u00b2)" else "Drift time (ms)"

  df2 <- data.table::copy(df)
  df2[, in_series := max_homologous_series_count >= 2]

  # Pre-compute marker sizes: log-scale abundance mapped to 4–16 px.
  # scatter3d ignores the sizes= range argument, so sizes must be set
  # explicitly via marker$size rather than the size aesthetic.
  ab     <- pmax(df2$Max_Abundance, 1, na.rm = TRUE)
  ab_log <- log1p(ab)
  rng    <- range(ab_log, na.rm = TRUE)
  pt_size <- if (diff(rng) < 1e-10) {
    rep(8, nrow(df2))
  } else {
    4 + (ab_log - rng[1]) / diff(rng) * 12   # 4 – 16 px
  }

  hover <- paste0(
    "ID: ",    df2$PrimaryId,
    "<br>m/z: ", round(df2$mz, 5),
    "<br>RT: ",  round(df2$RT, 3),
    "<br>",    z_label, ": ", round(df2[[z_col]], 2),
    "<br>Score: ", as.character(df2$Score),
    "<br>Series: ", df2$max_homologous_series_id,
    "<br>Name: ", ifelse(!is.na(df2$library_name), df2$library_name, "")
  )

  p <- plotly::plot_ly(df2,
               x = ~mz, y = ~RT, z = df2[[z_col]],
               color = ~Score,
               marker = list(size = pt_size, opacity = 0.85),
               type  = "scatter3d", mode = "markers",
               text  = hover, hoverinfo = "text",
               key   = ~PrimaryId, source = "pfasselect") |>
    plotly::layout(scene = list(
      xaxis = list(title = "m/z"),
      yaxis = list(title = "Retention time (min)"),
      zaxis = list(title = z_label),
      camera = list(eye = list(x = 2, y = -2, z = 0.1))
    ),
    legend = list(orientation = "h", x = 0, y = -0.1))

  series_ids <- df2[in_series == TRUE, unique(max_homologous_series_id)]
  series_ids <- series_ids[!is.na(series_ids) & series_ids > 0]
  # for (sid in series_ids) {
  #   seg <- df2[max_homologous_series_id == sid][order(mz)]
  #   if (nrow(seg) < 2) next
  #   p <- p |> plotly::add_trace(
  #     data = seg,
  #     x = ~mz, y = ~RT, z = seg[[z_col]],
  #     type = "scatter3d", mode = "lines",
  #     line = list(width = 3, color = "rgba(80, 80, 80, 0.15)"),
  #     showlegend = FALSE, hoverinfo = "none",
  #     inherit = FALSE
  #   )
  # }
  p
}
