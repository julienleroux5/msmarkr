pfas_default_repeating_units <- function() {
  path <- file.path("..", "FlouroMatch_IM_V2", "Scripts&Libs", "REPEATING_UNITS_INPUT.csv")
  if (file.exists(path)) path else NULL
}

pfas_default_ccs_library <- function() {
  path <- file.path("..", "FlouroMatch_IM_V2", "Scripts&Libs", "2025_PFAS_CCS_Libs_Updated.csv")
  if (file.exists(path)) path else NULL
}

pfas_first_col <- function(data, candidates) {
  hits <- candidates[candidates %in% names(data)]
  if (length(hits) == 0) NA_character_ else hits[1]
}

pfas_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

pfas_load_repeating_units <- function(path = pfas_default_repeating_units()) {
  if (is.null(path) || !file.exists(path)) {
    return(data.table(Name = "[CF2]n", Formula = "CF2", Enabled = TRUE))
  }
  units <- fread(path, encoding = "UTF-8")
  setnames(units, names(units), trimws(names(units)))
  units[, Enabled := toupper(trimws(as.character(Enabled))) %in% c("TRUE", "T", "1", "YES")]
  units[Enabled == TRUE & !is.na(Formula) & Formula != ""]
}

pfas_mass_from_formula <- function(formula) {
  mol <- Rdisop::getMolecule(formula, maxisotopes = 1)
  as.numeric(as.data.frame(mol)$exactmass[1])
}

pfas_prepare_features <- function(mt) {
  variablemetadata <- copy(mt[[2]])
  datamatrix <- copy(mt[[1]])
  data <- cbind(variablemetadata, datamatrix)
  mz_col <- pfas_first_col(data, c("mz", "m.z", "Mass", "MassToCharge", "PrecursorMz"))
  rt_col <- pfas_first_col(data, c("RetentionTime", "RT", "rt"))
  dt_col <- pfas_first_col(data, c("DriftTime", "DT", "dt"))
  ccs_col <- pfas_first_col(data, c("CCS", "ccs", "CollisionCrossSection"))
  id_col <- pfas_first_col(data, c("PrimaryId", "row.ID", "FeatureID", "id"))
  if (is.na(mz_col)) stop("No m/z column found in the selected marker table.", call. = FALSE)
  if (is.na(id_col)) stop("No marker id column found in the selected marker table.", call. = FALSE)

  sample_cols <- setdiff(names(datamatrix), names(variablemetadata))
  if (length(sample_cols) == 0) sample_cols <- names(datamatrix)
  max_abundance <- if (length(sample_cols) > 0) {
    apply(datamatrix[, ..sample_cols], 1, function(x) max(pfas_numeric(x), na.rm = TRUE))
  } else {
    rep(NA_real_, nrow(data))
  }
  max_abundance[is.infinite(max_abundance)] <- NA_real_

  features <- data.table(
    PrimaryId = as.character(data[[id_col]]),
    mz = pfas_numeric(data[[mz_col]]),
    RT = if (!is.na(rt_col)) pfas_numeric(data[[rt_col]]) else NA_real_,
    DT = if (!is.na(dt_col)) pfas_numeric(data[[dt_col]]) else NA_real_,
    CCS = if (!is.na(ccs_col)) pfas_numeric(data[[ccs_col]]) else NA_real_,
    Max_Abundance = max_abundance
  )
  features[!is.na(mz)]
}

pfas_apply_library_matches <- function(features,
                                       library_path = pfas_default_ccs_library(),
                                       mz_tolerance_ppm = 10,
                                       ccs_percent = 2,
                                       predicted_ccs_extra = 10,
                                       experimental_ccs_extra = 0) {
  features[, `:=`(
    ID_Ranked = "5_NoID",
    CCS_source_top = NA_character_,
    CCS_source_all = NA_character_,
    library_name = NA_character_,
    library_formula = NA_character_,
    library_mz = NA_real_,
    library_CCS = NA_real_,
    mz_error_ppm = NA_real_,
    ccs_error_percent = NA_real_
  )]

  if (is.null(library_path) || !file.exists(library_path)) return(features)
  lib <- fread(library_path, encoding = "UTF-8")
  setnames(lib, names(lib), trimws(names(lib)))
  mz_col <- pfas_first_col(lib, c("MZ", "m.z", "mz"))
  ccs_col <- pfas_first_col(lib, c("CCS", "ccs"))
  name_col <- pfas_first_col(lib, c("PREFERRED_NAME", "Name"))
  formula_col <- pfas_first_col(lib, c("FORMULA", "Formula"))
  source_col <- pfas_first_col(lib, c("CCS_ACQ", "SOURCE", "Source"))
  if (is.na(mz_col)) return(features)

  lib[, lib_mz := pfas_numeric(get(mz_col))]
  lib[, lib_ccs := if (!is.na(ccs_col)) pfas_numeric(get(ccs_col)) else NA_real_]
  lib <- lib[!is.na(lib_mz)]
  if (nrow(lib) == 0) return(features)

  for (i in seq_len(nrow(lib))) {
    mz_tol <- lib$lib_mz[i] * mz_tolerance_ppm / 1e6
    mz_hits <- which(features$mz >= lib$lib_mz[i] - mz_tol & features$mz <= lib$lib_mz[i] + mz_tol)
    if (length(mz_hits) == 0) next

    lib_name <- if (!is.na(name_col)) as.character(lib[[name_col]][i]) else "PFAS library match"
    lib_formula <- if (!is.na(formula_col)) as.character(lib[[formula_col]][i]) else NA_character_
    lib_source <- if (!is.na(source_col)) as.character(lib[[source_col]][i]) else "Unknown"
    lib_source[is.na(lib_source) | lib_source == ""] <- "Unknown"
    candidate <- paste(paste0("4_", lib_name), lib_formula, sep = ";")

    for (row in mz_hits) {
      if (grepl("^5_", features$ID_Ranked[row])) {
        features[row, `:=`(
          ID_Ranked = candidate,
          library_name = lib_name,
          library_formula = lib_formula,
          library_mz = lib$lib_mz[i],
          library_CCS = lib$lib_ccs[i],
          mz_error_ppm = (mz - lib$lib_mz[i]) / lib$lib_mz[i] * 1e6,
          CCS_source_top = lib_source,
          CCS_source_all = lib_source
        )]
      } else if (grepl("^4_", features$ID_Ranked[row])) {
        features[row, ID_Ranked := paste(ID_Ranked, candidate, sep = " | ")]
      }
    }

    if (!is.na(lib$lib_ccs[i]) && any(!is.na(features$CCS[mz_hits]))) {
      base_win <- ((ccs_percent / 100) * lib$lib_ccs[i]) / 2
      ccs_win <- base_win
      if (grepl("pred", lib_source, ignore.case = TRUE)) ccs_win <- ccs_win + predicted_ccs_extra
      if (grepl("exp", lib_source, ignore.case = TRUE)) ccs_win <- ccs_win + experimental_ccs_extra
      ccs_hits <- mz_hits[features$CCS[mz_hits] >= lib$lib_ccs[i] - ccs_win &
                            features$CCS[mz_hits] <= lib$lib_ccs[i] + ccs_win]
      if (length(ccs_hits) > 0) {
        ccs_candidate <- paste(paste0("1_", lib_name), lib_formula, sep = ";")
        for (row in ccs_hits) {
          features[row, `:=`(
            ID_Ranked = ccs_candidate,
            library_name = lib_name,
            library_formula = lib_formula,
            library_mz = lib$lib_mz[i],
            library_CCS = lib$lib_ccs[i],
            mz_error_ppm = (mz - lib$lib_mz[i]) / lib$lib_mz[i] * 1e6,
            ccs_error_percent = (CCS - lib$lib_ccs[i]) / lib$lib_ccs[i] * 100,
            CCS_source_top = lib_source,
            CCS_source_all = lib_source
          )]
        }
      }
    }
  }
  features
}

pfas_add_kendrick_series <- function(features, repeating_units, kmd_tolerance = 0.001, md_lower = -0.11, md_upper = 0.12) {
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
    series_map <- features[, .(count = uniqueN(get(nkm_col))), by = c(group_col, tmp_mod_col)]
    series_map <- series_map[count >= 2]
    if (nrow(series_map) > 0) {
      series_map[, series_id := seq_len(.N)]
      features[series_map, (series_col) := i.series_id, on = c(group_col, tmp_mod_col)]
    }
    features[, (tmp_mod_col) := NULL]

    series_counts <- features[get(series_col) > 0, .(count = uniqueN(get(nkm_col))), by = series_col]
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

pfas_score_features <- function(features) {
  features[, `:=`(
    Confident_ID = grepl("^1_", ID_Ranked),
    Exact_mass_match = grepl("^4_", ID_Ranked),
    Score = "E",
    Score_Description = "Lvl 5 Schymanski: likely not PFAS"
  )]

  features[Confident_ID == TRUE & has_2plus_homologous_series == TRUE,
           `:=`(Score = "A", Score_Description = "Lvl 2 Schymanski: Confident ID and 2+ in homologous series")]
  features[Confident_ID == TRUE & has_2plus_homologous_series == FALSE,
           `:=`(Score = "A-", Score_Description = "Lvl 2 Schymanski: Confident ID by exact mass and CCS")]
  features[(MD_Filter == TRUE | Exact_mass_match == TRUE) & has_3plus_homologous_series == TRUE & Score == "E",
           `:=`(Score = "D+", Score_Description = "Lvl 5 Schymanski: possible PFAS by mass defect/exact mass and 3+ homologous series")]
  features[has_3plus_homologous_series == TRUE & Score == "E",
           `:=`(Score = "D", Score_Description = "Lvl 5 Schymanski: possible PFAS by 3+ homologous series")]
  features[(MD_Filter == TRUE | Exact_mass_match == TRUE) & Score == "E",
           `:=`(Score = "D-", Score_Description = "Lvl 5 Schymanski: possible PFAS by mass defect or exact mass")]

  score_order <- c("A", "A-", "B+", "B", "B-", "C+", "C", "C-", "D+", "D", "D-", "E")
  features[, Score := factor(Score, levels = score_order, ordered = TRUE)]
  setorder(features, Score, -max_homologous_series_count, mz)
  features[, PFAS_rank := seq_len(.N)]
  features
}

pfas_analyze_markertable <- function(mt,
                                     repeating_units_path = pfas_default_repeating_units(),
                                     ccs_library_path = pfas_default_ccs_library(),
                                     mz_tolerance_ppm = 10,
                                     ccs_percent = 2,
                                     predicted_ccs_extra = 10,
                                     experimental_ccs_extra = 0,
                                     kmd_tolerance = 0.001,
                                     md_lower = -0.11,
                                     md_upper = 0.12) {
  features <- pfas_prepare_features(mt)
  units <- pfas_load_repeating_units(repeating_units_path)
  features <- pfas_apply_library_matches(
    features,
    library_path = ccs_library_path,
    mz_tolerance_ppm = mz_tolerance_ppm,
    ccs_percent = ccs_percent,
    predicted_ccs_extra = predicted_ccs_extra,
    experimental_ccs_extra = experimental_ccs_extra
  )
  features <- pfas_add_kendrick_series(features, units, kmd_tolerance, md_lower, md_upper)
  pfas_score_features(features)
}

pfas_score_plot <- function(df) {
  counts <- df[, .N, by = Score][order(Score)]
  plot_ly(counts, x = ~Score, y = ~N, type = "bar", marker = list(color = "#2374ab")) %>%
    layout(xaxis = list(title = "PFAS score"), yaxis = list(title = "Markers"))
}

pfas_kmd_plot <- function(df) {
  unit <- df[!is.na(max_homologous_series_unit), max_homologous_series_unit[1]]
  kmd_cols <- grep("_Kendrick_mass_defect$", names(df), value = TRUE)
  nkm_cols <- grep("_nominal_Kendrick_mass$", names(df), value = TRUE)
  if (!is.na(unit)) {
    safe_unit <- make.names(unit)
    kmd_cols <- kmd_cols[grepl(paste0("^", safe_unit, "_"), kmd_cols)]
    nkm_cols <- nkm_cols[grepl(paste0("^", safe_unit, "_"), nkm_cols)]
  }
  if (length(kmd_cols) == 0 || length(nkm_cols) == 0) stop("No Kendrick columns available.", call. = FALSE)
  kmd_col <- kmd_cols[1]
  nkm_col <- nkm_cols[1]
  hover <- paste("ID:", df$PrimaryId, "<br>m/z:", round(df$mz, 5),
                 "<br>Score:", df$Score, "<br>Series:", df$max_homologous_series_id,
                 "<br>Count:", df$max_homologous_series_count)
  plot_ly(df, x = df[[nkm_col]], y = df[[kmd_col]], color = ~Score,
          size = ~pmax(Max_Abundance, 1), sizes = c(5, 35),
          type = "scattergl", mode = "markers", text = hover, hoverinfo = "text",
          key = ~PrimaryId, source = "pfasselect") %>%
    layout(xaxis = list(title = "Nominal Kendrick mass"),
           yaxis = list(title = "Kendrick mass defect"),
           legend = list(orientation = "h", x = 0, y = -0.25))
}

pfas_ccs_plot <- function(df) {
  if (!any(!is.na(df$CCS))) stop("No CCS column available in this marker table.", call. = FALSE)
  hover <- paste("ID:", df$PrimaryId, "<br>m/z:", round(df$mz, 5),
                 "<br>CCS:", round(df$CCS, 2), "<br>Library:", df$library_name,
                 "<br>Score:", df$Score)
  plot_ly(df, x = ~mz, y = ~CCS, color = ~Score,
          type = "scattergl", mode = "markers", text = hover, hoverinfo = "text",
          key = ~PrimaryId, source = "pfasselect") %>%
    layout(xaxis = list(title = "m/z"),
           yaxis = list(title = "CCS"),
           legend = list(orientation = "h", x = 0, y = -0.25))
}

pfas_series_plot <- function(df) {
  series <- df[max_homologous_series_count >= 2]
  if (nrow(series) == 0) stop("No homologous series with 2 or more members found.", call. = FALSE)
  hover <- paste("ID:", series$PrimaryId, "<br>m/z:", round(series$mz, 5),
                 "<br>Series:", series$max_homologous_series_id,
                 "<br>Unit:", series$max_homologous_series_unit)
  plot_ly(series, x = ~mz, y = ~max_homologous_series_id, color = ~Score,
          type = "scattergl", mode = "markers+lines", split = ~max_homologous_series_id,
          text = hover, hoverinfo = "text") %>%
    layout(xaxis = list(title = "m/z"),
           yaxis = list(title = "Homologous series"),
           showlegend = FALSE)
}
