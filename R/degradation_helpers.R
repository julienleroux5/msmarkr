## Helper functions for degradation products module
## These functions are internal and not exported.

calculate_transformation_mass <- function(transformation_formula) {

  transformation_formula <- gsub("Hn", "H", transformation_formula)
  transformation_formula <- gsub("CL", "Cl", transformation_formula)
  transformation_formula <- gsub("BR", "Br", transformation_formula)

  parts <- strsplit(transformation_formula, "\\+", fixed = FALSE)[[1]]
  total_mass <- 0

  for (part in parts) {
    if (nchar(trimws(part)) == 0) {
      next
    }

    if (grepl("^-", part)) {
      formula <- sub("^-", "", part)
      formula <- trimws(formula)

      if (nchar(formula) == 0) {
        next
      }

      mass <- tryCatch({
        Rdisop::getMolecule(formula)$exactmass
      }, error = function(e) {
        return(0)
      })
      total_mass <- total_mass - mass

    } else {
      formula <- sub("^\\+", "", part)
      formula <- trimws(formula)

      if (nchar(formula) == 0) {
        next
      }

      mass <- tryCatch({
        Rdisop::getMolecule(formula)$exactmass
      }, error = function(e) {
        return(0)
      })
      total_mass <- total_mass + mass
    }
  }

  return(total_mass)
}


prepare_transformations_table <- function() {

  transformations_list <- list(
    "Dealkyl group" = c("-CH2", "-C2H2", "-C2H4", "-C3H6", "-C4H8"),

    "Oxygen addition" = c("+O", "+O2", "+O3", "+H2O", "+H2O2", "-H2+O", "-H2+O2"),

    "Reaction of carboxylic acid" = c("-CO", "-CO2", "-CH2O2", "-C2H2O2"),

    "Reaction of amine" = c("-NH", "-NH3+O", "-C2H3N", "-CHNO", "-CN+H", "-CH3N+O"),

    "Reaction of nitro/nitroso group" = c("-O+H2", "-O2+H2", "-NO+H", "-NO2+H", "-H+NO2"),

    "Reaction of halides" = c("-F+H", "-F+OH", "-F2+H2O2", "-Cl+H", "-Cl+OH", "-Cl3+HO3",
                              "-Br+H", "-I+H", "-I+OH", "-HCl", "-HBr", "-HI",
                              "-H+Cl", "-H+Br", "-Cl2", "-Br+Cl"),

    "Reaction of sulfur" = c("-S", "-SO2", "-S+O"),

    "Metabolites" = c("+C2H2O", "+C6H8O6", "+SO3"),

    "Other reactions" = c("-H2", "+H2", "-H2O", "-C2H2O", "-N2", "+SO4", "-CH4+O")
  )

  dt_list <- lapply(names(transformations_list), function(family_name) {
    trans_vector <- transformations_list[[family_name]]

    masses_vector <- sapply(trans_vector, function(trans) {
      tryCatch({
        calculate_transformation_mass(trans)
      }, error = function(e) {
        warning(paste("Erreur calcul masse pour", trans, ":", e$message))
        return(0)
      })
    }, USE.NAMES = FALSE)

    data.frame(
      family = family_name,
      transformation = trans_vector,
      mass_shift = masses_vector,
      stringsAsFactors = FALSE
    )
  })

  data.table::rbindlist(dt_list)
}


calculate_mass_error_ppm <- function(theoretical_mass, observed_mass) {
  ((observed_mass - theoretical_mass) / theoretical_mass) * 1e6
}


search_degradation_products <- function(dataset1,
                                        dataset2,
                                        transformations_table,
                                        mass_tolerance = 10,
                                        rt_tolerance = NULL,
                                        use_rt_filter = FALSE,
                                        family_filter = "All families",
                                        transformation_filter = "All",
                                        progress = NULL,
                                        suspect_masses = NULL) {

  trans_to_search <- data.table::copy(transformations_table)

  if (family_filter != "All families") {
    trans_to_search <- trans_to_search[family == family_filter]
  }

  if (transformation_filter != "All") {
    trans_to_search <- trans_to_search[transformation == transformation_filter]
  }

  trans_to_search <- trans_to_search[mass_shift != 0]

  if (nrow(trans_to_search) == 0) {
    warning("No transformations to search with current filters")
    return(data.table::data.table())
  }

  if (!is.null(suspect_masses) && length(suspect_masses) > 0) {
    dataset1_filtered <- data.table::data.table()
    tolerance_da <- (suspect_masses * mass_tolerance) / 1e6

    for (i in seq_along(suspect_masses)) {
      matches <- dataset1[mz >= (suspect_masses[i] - tolerance_da[i]) &
                          mz <= (suspect_masses[i] + tolerance_da[i])]
      dataset1_filtered <- data.table::rbindlist(list(dataset1_filtered, matches), use.names = TRUE, fill = TRUE)
    }

    if (nrow(dataset1_filtered) == 0) {
      warning("No markers found matching suspect masses")
      return(data.table::data.table())
    }

    dataset1 <- unique(dataset1_filtered)
  }

  dataset2 <- data.table::copy(dataset2)
  data.table::setorder(dataset2, mz)

  all_results <- list()
  n_transformations <- nrow(trans_to_search)

  if (!is.null(progress)) {
    progress$set(message = "Searching transformations...", value = 0)
  }

  for (j in 1:n_transformations) {

    trans <- trans_to_search[j, ]

    if (!is.null(progress) && j %% 5 == 0) {
      progress$set(
        value = j / n_transformations,
        detail = paste("Testing", trans$transformation, "-",
                       format(j / n_transformations * 100, digits = 2), "%")
      )
    }

    dataset1_trans <- data.table::copy(dataset1)
    dataset1_trans[, theoretical_mz := mz + trans$mass_shift]
    dataset1_trans[, tolerance_da := (theoretical_mz * mass_tolerance) / 1e6]

    dataset1_trans[, `:=`(
      mz_start = pmin(theoretical_mz - tolerance_da, theoretical_mz + tolerance_da),
      mz_end = pmax(theoretical_mz - tolerance_da, theoretical_mz + tolerance_da)
    )]

    dataset2_intervals <- data.table::copy(dataset2)
    dataset2_intervals[, `:=`(
      mz_start = mz,
      mz_end = mz
    )]

    dataset1_trans <- dataset1_trans[mz_start <= mz_end]
    dataset2_intervals <- dataset2_intervals[mz_start <= mz_end]

    if (nrow(dataset1_trans) == 0 || nrow(dataset2_intervals) == 0) {
      next
    }

    data.table::setkey(dataset1_trans, mz_start, mz_end)
    data.table::setkey(dataset2_intervals, mz_start, mz_end)

    matches <- data.table::foverlaps(dataset2_intervals, dataset1_trans,
                                     type = "any", nomatch = NULL)

    if (!is.null(matches) && nrow(matches) > 0) {

      matches[, mass_error_ppm := ((i.mz - theoretical_mz) / theoretical_mz) * 1e6]

      matches[, rt_diff := abs(i.RetentionTime - RetentionTime)]

      if (use_rt_filter && !is.null(rt_tolerance)) {
        matches <- matches[rt_diff <= rt_tolerance]
      }

      if (nrow(matches) > 0) {
        result <- data.table::data.table(
          reference_id = matches$PrimaryId,
          reference_mz = matches$mz,
          reference_rt = matches$RetentionTime,
          reference_intensity = matches$intensity,

          product_id = matches$i.PrimaryId,
          product_mz = matches$i.mz,
          product_rt = matches$i.RetentionTime,
          product_intensity = matches$i.intensity,

          transformation = trans$transformation,
          family = trans$family,
          theoretical_mz = matches$theoretical_mz,
          mass_error_ppm = matches$mass_error_ppm,
          rt_difference = matches$rt_diff
        )

        all_results[[j]] <- result
      }
    }
  }

  if (!is.null(progress)) {
    progress$set(value = 1, message = "Finalizing results...")
  }

  if (length(all_results) > 0) {
    final_results <- data.table::rbindlist(all_results, use.names = TRUE, fill = TRUE)
    final_results <- unique(final_results)
    return(final_results)
  } else {
    return(data.table::data.table())
  }
}
