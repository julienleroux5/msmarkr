# degradationProducts.R
# ======================
# Module for searching degradation products in HRMS data
# VERSION AMÉLIORÉE avec affichage stylé des informations

library(data.table)
library(dplyr)
library(plotly)
library(DT)
library(Rdisop)
library(shiny)

# =============================================================================
# 1. TRANSFORMATION DATABASE
# =============================================================================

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
  
  dt_transformations <- rbindlist(dt_list)
  return(dt_transformations)
}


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
        getMolecule(formula)$exactmass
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
        getMolecule(formula)$exactmass
      }, error = function(e) {
        return(0)
      })
      total_mass <- total_mass + mass
    }
  }
  
  return(total_mass)
}


# =============================================================================
# 2. CALCULATION FUNCTIONS (OPTIMIZED)
# =============================================================================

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
  
  trans_to_search <- copy(transformations_table)
  
  if (family_filter != "All families") {
    trans_to_search <- trans_to_search[family == family_filter]
  }
  
  if (transformation_filter != "All") {
    trans_to_search <- trans_to_search[transformation == transformation_filter]
  }
  
  trans_to_search <- trans_to_search[mass_shift != 0]
  
  if (nrow(trans_to_search) == 0) {
    warning("No transformations to search with current filters")
    return(data.table())
  }
  
  if (!is.null(suspect_masses) && length(suspect_masses) > 0) {
    dataset1_filtered <- data.table()
    tolerance_da <- (suspect_masses * mass_tolerance) / 1e6
    
    for (i in seq_along(suspect_masses)) {
      matches <- dataset1[mz >= (suspect_masses[i] - tolerance_da[i]) & 
                            mz <= (suspect_masses[i] + tolerance_da[i])]
      dataset1_filtered <- rbind(dataset1_filtered, matches)
    }
    
    if (nrow(dataset1_filtered) == 0) {
      warning("No markers found matching suspect masses")
      return(data.table())
    }
    
    dataset1 <- unique(dataset1_filtered)
  }
  
  dataset2 <- copy(dataset2)
  setorder(dataset2, mz)
  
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
    
    dataset1_trans <- copy(dataset1)
    dataset1_trans[, theoretical_mz := mz + trans$mass_shift]
    dataset1_trans[, tolerance_da := (theoretical_mz * mass_tolerance) / 1e6]
    
    # ✅ CORRECTION : S'assurer que mz_start <= mz_end TOUJOURS
    dataset1_trans[, `:=`(
      mz_start = pmin(theoretical_mz - tolerance_da, theoretical_mz + tolerance_da),
      mz_end = pmax(theoretical_mz - tolerance_da, theoretical_mz + tolerance_da)
    )]
    
    # Préparer dataset2 avec des intervalles ponctuels
    dataset2_intervals <- copy(dataset2)
    dataset2_intervals[, `:=`(
      mz_start = mz,
      mz_end = mz
    )]
    
    # ✅ IMPORTANT : Filtrer les lignes invalides avant foverlaps
    dataset1_trans <- dataset1_trans[mz_start <= mz_end]
    dataset2_intervals <- dataset2_intervals[mz_start <= mz_end]
    
    if (nrow(dataset1_trans) == 0 || nrow(dataset2_intervals) == 0) {
      next
    }
    
    # Définir les clés pour foverlaps
    setkey(dataset1_trans, mz_start, mz_end)
    setkey(dataset2_intervals, mz_start, mz_end)
    
    # ✅ foverlaps trouve TOUS les matches où les intervalles se chevauchent
    matches <- foverlaps(dataset2_intervals, dataset1_trans, 
                         type = "any", nomatch = NULL)
    
    if (!is.null(matches) && nrow(matches) > 0) {
      
      # ✅ Calculer l'erreur de masse EXACTE
      matches[, mass_error_ppm := ((i.mz - theoretical_mz) / theoretical_mz) * 1e6]
      
      # Calculer RT difference
      matches[, rt_diff := abs(i.RetentionTime - RetentionTime)]
      
      if (use_rt_filter && !is.null(rt_tolerance)) {
        matches <- matches[rt_diff <= rt_tolerance]
      }
      
      if (nrow(matches) > 0) {
        result <- data.table(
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
    final_results <- rbindlist(all_results)
    final_results <- unique(final_results)
    return(final_results)
  } else {
    return(data.table())
  }
}


# =============================================================================
# 3. SHINY MODULE - SERVER PART
# =============================================================================

degradationProductsServer <- function(input, output, session, mt_list) {
  
  transformations_ref <- prepare_transformations_table()
  
  deg_results <- reactiveValues(
    data = NULL,
    reference_table = NULL,
    comparison_table = NULL,
    ref_name = NULL,
    comp_name = NULL,
    bar_chart_data = NULL
  )
  
  # ============================================================================
  # DYNAMIC UI ELEMENTS - MODE 1 (INTRA-TABLE)
  # ============================================================================
  
  output$deg_mode1_table_choice <- renderUI({
    table_choices <- names(mt_list())
    if (length(table_choices) == 0) {
      return(p("⚠️ No tables available", style = "color: orange;"))
    }
    selectInput("deg_mode1_table", label = NULL, choices = table_choices, selected = table_choices[1])
  })
  
  deg_mode1_table <- reactive({
    if (input$deg_mode1_table_type == 1) {
      req(input$deg_mode1_table)
      mt_list()[[input$deg_mode1_table]]
    } else {
      req(input$deg_mode1_file)
      datafile <- fread(input$deg_mode1_file$datapath)
      markertablePrep(datafile, input$deg_mode1_file$name)
    }
  })
  
  output$deg_mode1_sample1_choice <- renderUI({
    req(deg_mode1_table())
    samples <- colnames(deg_mode1_table()[[1]])
    selectInput("deg_mode1_sample1", "Reference sample:", choices = samples, selected = samples[1])
  })
  
  output$deg_mode1_sample2_choice <- renderUI({
    req(deg_mode1_table())
    samples <- colnames(deg_mode1_table()[[1]])
    selectInput("deg_mode1_sample2", "Comparison sample:", choices = samples, 
                selected = samples[min(2, length(samples))])
  })
  
  # ✅ FONCTIONNALITÉ 2 : Affichage stylé MODE 1
  output$deg_mode1_info <- renderUI({
    req(deg_mode1_table())
    req(input$deg_mode1_sample1, input$deg_mode1_sample2)
    
    datamatrix <- deg_mode1_table()[[1]]
    
    n_ref <- sum(datamatrix[[input$deg_mode1_sample1]] > 0)
    n_comp <- sum(datamatrix[[input$deg_mode1_sample2]] > 0)
    
    tagList(
      div(
        style = "background-color: #e8f4f8; padding: 12px; border-left: 4px solid #17a2b8; border-radius: 4px; margin-top: 10px;",
        
        div(style = "margin-bottom: 8px;",
            icon("table", style = "color: #17a2b8; margin-right: 8px;"),
            strong("Total markers:"), 
            span(style = "color: #0056b3;", nrow(datamatrix))
        ),
        
        div(style = "margin-bottom: 8px;",
            icon("circle", style = "color: #28a745; margin-right: 8px; font-size: 0.7em;"),
            strong("Reference:"), 
            span(style = "color: #155724;", n_ref)
        ),
        
        div(
          icon("circle", style = "color: #007bff; margin-right: 8px; font-size: 0.7em;"),
          strong("Comparison:"), 
          span(style = "color: #004085;", n_comp)
        )
      )
    )
  })
  
  # ============================================================================
  # DYNAMIC UI ELEMENTS - MODE 2 (INTER-TABLE WITH SAMPLES)
  # ============================================================================
  
  output$deg_mode2_table1_choice <- renderUI({
    table_choices <- names(mt_list())
    if (length(table_choices) == 0) {
      return(p("⚠️ No tables available", style = "color: orange;"))
    }
    selectInput("deg_mode2_table1", label = NULL, choices = table_choices, selected = table_choices[1])
  })
  
  output$deg_mode2_table2_choice <- renderUI({
    table_choices <- names(mt_list())
    if (length(table_choices) == 0) {
      return(p("⚠️ No tables available", style = "color: orange;"))
    }
    selectInput("deg_mode2_table2", label = NULL, choices = table_choices, 
                selected = table_choices[min(2, length(table_choices))])
  })
  
  deg_mode2_table1 <- reactive({
    if (input$deg_mode2_table1_type == 1) {
      req(input$deg_mode2_table1)
      mt_list()[[input$deg_mode2_table1]]
    } else {
      req(input$deg_mode2_file1)
      datafile <- fread(input$deg_mode2_file1$datapath)
      markertablePrep(datafile, input$deg_mode2_file1$name)
    }
  })
  
  deg_mode2_table2 <- reactive({
    if (input$deg_mode2_table2_type == 1) {
      req(input$deg_mode2_table2)
      mt_list()[[input$deg_mode2_table2]]
    } else {
      req(input$deg_mode2_file2)
      datafile <- fread(input$deg_mode2_file2$datapath)
      markertablePrep(datafile, input$deg_mode2_file2$name)
    }
  })
  
  output$deg_mode2_sample1_choice <- renderUI({
    req(deg_mode2_table1())
    samples <- colnames(deg_mode2_table1()[[1]])
    selectInput("deg_mode2_sample1", "Reference sample:", choices = samples, selected = samples[1])
  })
  
  output$deg_mode2_sample2_choice <- renderUI({
    req(deg_mode2_table2())
    samples <- colnames(deg_mode2_table2()[[1]])
    selectInput("deg_mode2_sample2", "Comparison sample:", choices = samples, selected = samples[1])
  })
  
  
  output$deg_mode2_info <- renderUI({
    req(deg_mode2_table1(), deg_mode2_table2())
    req(input$deg_mode2_sample1, input$deg_mode2_sample2)
    
    n_ref <- sum(deg_mode2_table1()[[1]][[input$deg_mode2_sample1]] > 0)
    n_comp <- sum(deg_mode2_table2()[[1]][[input$deg_mode2_sample2]] > 0)
    
    tagList(
      div(
        style = "background-color: #e8f4f8; padding: 12px; border-left: 4px solid #17a2b8; border-radius: 4px; margin-top: 10px;",
        
        div(style = "margin-bottom: 8px;",
            icon("table", style = "color: #28a745; margin-right: 8px;"),
            strong("Table 1:"), 
            span(style = "color: #155724;", 
                 nrow(deg_mode2_table1()[[1]]), " markers (",
                 n_ref, " in ", input$deg_mode2_sample1, ")")
        ),
        
        div(
          icon("table", style = "color: #007bff; margin-right: 8px;"),
          strong("Table 2:"), 
          span(style = "color: #004085;", 
               nrow(deg_mode2_table2()[[1]]), " markers (",
               n_comp, " in ", input$deg_mode2_sample2, ")")
        )
      )
    )
  })
  
  # ============================================================================
  # DYNAMIC UI ELEMENTS - MODE 3 (TABLE VS TABLE)
  # ============================================================================
  
  output$deg_source_table_choice <- renderUI({
    table_choices <- names(mt_list())
    if (length(table_choices) == 0) {
      return(p("⚠️ No tables available", style = "color: orange;"))
    }
    selectInput("deg_ch_source_table", label = NULL, choices = table_choices, selected = table_choices[1])
  })
  
  output$deg_destination_table_choice <- renderUI({
    table_choices <- names(mt_list())
    if (length(table_choices) == 0) {
      return(p("⚠️ No tables available", style = "color: orange;"))
    }
    selectInput("deg_ch_destination_table", label = NULL, choices = table_choices, 
                selected = table_choices[min(2, length(table_choices))])
  })
  
  deg_source_table <- reactive({
    if (input$deg_source_type == 1) {
      req(input$deg_ch_source_table)
      mt_list()[[input$deg_ch_source_table]]
    } else {
      req(input$deg_fi_source_table)
      datafile <- fread(input$deg_fi_source_table$datapath)
      markertablePrep(datafile, input$deg_fi_source_table$name)
    }
  })
  
  deg_destination_table <- reactive({
    if (input$deg_destination_type == 1) {
      req(input$deg_ch_destination_table)
      mt_list()[[input$deg_ch_destination_table]]
    } else {
      req(input$deg_fi_destination_table)
      datafile <- fread(input$deg_fi_destination_table$datapath)
      markertablePrep(datafile, input$deg_fi_destination_table$name)
    }
  })
  
  output$deg_source_info <- renderText({
    req(deg_source_table())
    paste("✓", nrow(deg_source_table()[[1]]), "markers")
  })
  
  output$deg_destination_info <- renderText({
    req(deg_destination_table())
    paste("✓", nrow(deg_destination_table()[[1]]), "markers")
  })
  
  output$deg_transformation_filter <- renderUI({
    req(input$deg_family_filter)
    if (input$deg_family_filter == "All families") return(NULL)
    
    trans_choices <- transformations_ref[family == input$deg_family_filter, transformation]
    trans_choices <- c("All", trans_choices)
    selectInput("deg_transformation", "Specific transformation:", 
                choices = trans_choices, selected = "All")
  })
  
  # ============================================================================
  # DATA PREPARATION FUNCTIONS
  # ============================================================================
  
  prepare_dataset_single_sample <- function(dt_obj, sample_name) {
    if (is.null(dt_obj)) return(NULL)
    
    datamatrix <- dt_obj[[1]]
    variablemetadata <- dt_obj[[2]]
    
    if (!sample_name %in% colnames(datamatrix)) {
      stop(paste("Sample", sample_name, "not found in table"))
    }
    
    dataset <- data.table(
      PrimaryId = variablemetadata$PrimaryId,
      mz = variablemetadata$mz,
      RetentionTime = variablemetadata$RetentionTime,
      intensity = datamatrix[[sample_name]]
    )
    
    dataset <- na.omit(dataset)
    dataset <- dataset[intensity > 0]
    return(dataset)
  }
  
  prepare_dataset_average <- function(dt_obj) {
    if (is.null(dt_obj)) return(NULL)
    
    datamatrix <- dt_obj[[1]]
    variablemetadata <- dt_obj[[2]]
    
    mean_intensity <- rowMeans(datamatrix, na.rm = TRUE)
    
    dataset <- data.table(
      PrimaryId = variablemetadata$PrimaryId,
      mz = variablemetadata$mz,
      RetentionTime = variablemetadata$RetentionTime,
      intensity = mean_intensity
    )
    
    dataset <- na.omit(dataset)
    return(dataset)
  }
  
  suspect_masses_input <- reactive({
    if (!input$deg_use_suspect_screening) return(NULL)
    
    if (input$deg_suspect_mode == 1) {
      req(input$deg_suspect_mass_manual)
      mass_text <- input$deg_suspect_mass_manual
      
      if (nchar(trimws(mass_text)) == 0) return(NULL)
      
      masses <- as.numeric(unlist(strsplit(mass_text, "[,;\\s]+")))
      masses <- masses[!is.na(masses)]
      
      if (length(masses) == 0) return(NULL)
      
      return(masses)
      
    } else if (input$deg_suspect_mode == 2) {
      req(input$deg_suspect_mass_file)
      
      suspect_file <- tryCatch({
        fread(input$deg_suspect_mass_file$datapath)
      }, error = function(e) {
        showNotification("Error reading CSV file", type = "error")
        return(NULL)
      })
      
      if (is.null(suspect_file) || ncol(suspect_file) == 0) return(NULL)
      
      masses <- as.numeric(suspect_file[[1]])
      masses <- masses[!is.na(masses)]
      
      if (length(masses) == 0) return(NULL)
      
      return(masses)
    }
    
    return(NULL)
  })
  
  # ============================================================================
  # SEARCH EXECUTION
  # ============================================================================
  
  observeEvent(input$deg_search, {
    
    req(input$deg_mass_tolerance)
    
    if (input$deg_comparison_mode == 1) {
      req(input$deg_mode1_sample1, input$deg_mode1_sample2)
      
      reference_data <- prepare_dataset_single_sample(deg_mode1_table(), input$deg_mode1_sample1)
      comparison_data <- prepare_dataset_single_sample(deg_mode1_table(), input$deg_mode1_sample2)
      
      ref_name <- input$deg_mode1_sample1
      comp_name <- input$deg_mode1_sample2
      
    } else if (input$deg_comparison_mode == 2) {
      req(input$deg_mode2_sample1, input$deg_mode2_sample2)
      
      reference_data <- prepare_dataset_single_sample(deg_mode2_table1(), input$deg_mode2_sample1)
      comparison_data <- prepare_dataset_single_sample(deg_mode2_table2(), input$deg_mode2_sample2)
      
      table1_name <- if(input$deg_mode2_table1_type == 1) input$deg_mode2_table1 else input$deg_mode2_file1$name
      table2_name <- if(input$deg_mode2_table2_type == 1) input$deg_mode2_table2 else input$deg_mode2_file2$name
      
      ref_name <- paste0(table1_name, " / ", input$deg_mode2_sample1)
      comp_name <- paste0(table2_name, " / ", input$deg_mode2_sample2)
      
    } else {
      reference_data <- prepare_dataset_average(deg_source_table())
      comparison_data <- prepare_dataset_average(deg_destination_table())
      
      ref_name <- if(input$deg_source_type == 1) input$deg_ch_source_table else input$deg_fi_source_table$name
      comp_name <- if(input$deg_destination_type == 1) input$deg_ch_destination_table else input$deg_fi_destination_table$name
    }
    
    req(reference_data, comparison_data)
    
    suspect_masses <- suspect_masses_input()
    
    if (ref_name == comp_name && input$deg_comparison_mode != 1) {
      showNotification(
        "⚠️ Warning: Comparing same table with itself",
        type = "warning",
        duration = 10
      )
    }
    
    progress <- Progress$new(session, min = 0, max = 1)
    progress$set(message = "🔎 Searching degradation products...", value = 0)
    on.exit(progress$close())
    
    rt_filter_text <- if(input$deg_use_rt_filter) {
      paste0(" | RT filter: ±", input$deg_rt_tolerance, " min")
    } else {
      ""
    }
    
    suspect_text <- if (!is.null(suspect_masses)) {
      paste0(" | Suspect screening: ", length(suspect_masses), " masses")
    } else {
      ""
    }
    
    showNotification(
      HTML(paste0(
        "🔎 <strong>Search started</strong><br>",
        "Reference: ", ref_name, " (", nrow(reference_data), " markers)<br>",
        "Comparison: ", comp_name, " (", nrow(comparison_data), " markers)<br>",
        "Mass tolerance: ", input$deg_mass_tolerance, " ppm", rt_filter_text, suspect_text
      )),
      type = "default",
      duration = 5
    )
    
    family_filter <- input$deg_family_filter
    transformation_filter <- if (!is.null(input$deg_transformation)) {
      input$deg_transformation
    } else {
      "All"
    }
    
    start_time <- Sys.time()
    
    results <- search_degradation_products(
      dataset1 = reference_data,
      dataset2 = comparison_data,
      transformations_table = transformations_ref,
      mass_tolerance = input$deg_mass_tolerance,
      rt_tolerance = if(input$deg_use_rt_filter) input$deg_rt_tolerance else NULL,
      use_rt_filter = input$deg_use_rt_filter,
      family_filter = family_filter,
      transformation_filter = transformation_filter,
      progress = progress,
      suspect_masses = suspect_masses
    )
    
    elapsed_time <- difftime(Sys.time(), start_time, units = "secs")
    
    deg_results$data <- results
    deg_results$reference_table <- reference_data
    deg_results$comparison_table <- comparison_data
    deg_results$ref_name <- ref_name
    deg_results$comp_name <- comp_name
    
    if (nrow(results) > 0) {
      showNotification(
        HTML(paste0(
          "✅ <strong>Found ", format(nrow(results), big.mark = ","), 
          " degradation products!</strong><br>",
          "⏱️ Completed in ", round(elapsed_time, 1), " seconds<br>",
          "📊 Results displayed below"
        )),
        type = "message",
        duration = 10
      )
    } else {
      showNotification(
        HTML(paste0(
          "⚠️ <strong>No degradation products found.</strong><br>",
          "💡 Try:<br>",
          "• Increasing mass tolerance<br>",
          "• Disabling RT filter<br>",
          "• Selecting 'All families'"
        )),
        type = "warning",
        duration = 10
      )
    }
  })
  
  # ============================================================================
  # RESULTS TABLE
  # ============================================================================
  
  output$deg_results_table <- renderDT({
    
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(datatable(
        data.frame(
          Step = c("1️⃣", "2️⃣", "3️⃣", "4️⃣"),
          Instructions = c(
            "Choose comparison mode",
            "Select table(s) and sample(s)",
            "Set search parameters (mass tolerance, RT filter, reaction family)",
            "Click 'Search Degradation Products'"
          )
        ),
        options = list(dom = 't', pageLength = 4),
        rownames = FALSE,
        colnames = c("", "How to use this module")
      ))
    }
    
    display_data <- copy(deg_results$data)
    
    display_data[, mass_error_ppm_exact := abs(mass_error_ppm)]
    
    display_data[, mass_error_ppm := NULL]
    
    display_data[, `:=`(
      reference_mz = round(reference_mz, 5),
      reference_rt = round(reference_rt, 2),
      reference_intensity = round(reference_intensity, 0),
      product_mz = round(product_mz, 5),
      product_rt = round(product_rt, 2),
      product_intensity = round(product_intensity, 0),
      theoretical_mz = round(theoretical_mz, 5),
      mass_error_ppm_exact = round(mass_error_ppm_exact, 4),
      rt_difference = round(rt_difference, 2)
    )]
    
    setcolorder(display_data, c(
      "reference_id", "reference_mz", "reference_rt", "reference_intensity",
      "product_id", "product_mz", "product_rt", "product_intensity",
      "transformation", "family", "theoretical_mz", 
      "mass_error_ppm_exact", "rt_difference"
    ))
    
    datatable(
      display_data,
      options = list(
        scrollX = TRUE,
        pageLength = 10,
        lengthMenu = list(c(10, 25, 50, 100, 500), c('10', '25', '50', '100', '500')),
        order = list(list(11, 'asc')),  # ✅ Tri par mass_error_ppm_exact (maintenant colonne 12, index 11)
        processing = TRUE,
        dom = 'Blfrtip',
        buttons = c('copy', 'csv', 'excel'),
        deferRender = TRUE,
        stateSave = FALSE),
      filter = 'top',
      rownames = FALSE,
      extensions = 'Buttons',
      caption = htmltools::tags$caption(
        style = 'caption-side: top; text-align: left; color: #3c8dbc; font-size: 1.1em; font-weight: bold; margin-bottom: 10px;',
        HTML(paste(
          "<strong>Results:</strong> <span style='color: #00a65a;'>", 
          deg_results$ref_name, "</span> → <span style='color: #00a65a;'>", 
          deg_results$comp_name, "</span><br>",
          "<em style='font-size: 0.9em; color: gray;'>",
          "✓ ", format(nrow(display_data), big.mark = ","), 
          " results found</em>"
        ))
      ),
      colnames = c(
        "Reference ID", "Reference m/z", "Reference RT", "Reference Intensity",
        "Product ID", "Product m/z", "Product RT", "Product Intensity",
        "Transformation", "Family", "Theoretical m/z",
        "Mass Error |ppm|", "RT Difference"  
      )
    ) %>%

      formatStyle(
        'mass_error_ppm_exact',
        backgroundColor = styleColorBar(display_data$mass_error_ppm_exact, 'lightcoral')
      ) %>%
      formatStyle(
        'rt_difference',
        backgroundColor = styleColorBar(display_data$rt_difference, 'lightblue')
      ) %>%
      formatStyle(
        columns = c(1:13),  
        fontSize = '12px'
      )
  })
  
  output$`deg_results-csvexport` <- downloadHandler(
    filename = function() {
      paste("degradation_products_", gsub(" |/", "_", deg_results$ref_name), 
            "_vs_", gsub(" |/", "_", deg_results$comp_name), "_", 
            Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      if (!is.null(deg_results$data) && nrow(deg_results$data) > 0) {
        showNotification("Preparing CSV file...", type = "default", duration = 2)
        
        export_data <- copy(deg_results$data)
        export_data[, mass_error_ppm_exact := abs(mass_error_ppm)]
        export_data[, mass_error_ppm := NULL]  
        
        write.csv(export_data, file, row.names = FALSE)
        showNotification("✓ CSV file ready!", type = "message", duration = 3)
      }
    }
  )
  # ============================================================================
  # STATISTICS BOXES
  # ============================================================================
  
  output$deg_total_matches <- renderValueBox({
    n_matches <- if (!is.null(deg_results$data)) nrow(deg_results$data) else 0
    valueBox(
      value = format(n_matches, big.mark = ","),
      subtitle = "Degradation Products Found",
      icon = icon("flask"),
      color = if (n_matches > 0) "success" else "warning"
    )
  })
  
  output$deg_top_family <- renderValueBox({
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(valueBox(
        value = "N/A",
        subtitle = "Top Reaction Family",
        icon = icon("chart-bar"),
        color = "lightblue"
      ))
    }
    
    family_counts <- deg_results$data[, .N, by = family][order(-N)]
    top_family <- family_counts[1, family]
    top_count <- family_counts[1, N]
    
    valueBox(
      value = top_family,
      subtitle = paste0("(", format(top_count, big.mark = ","), " matches)"),
      icon = icon("chart-bar"),
      color = "lightblue"
    )
  })
  
  output$deg_avg_error <- renderValueBox({
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(valueBox(
        value = "N/A",
        subtitle = "Avg Mass Error",
        icon = icon("bullseye"),
        color = "purple"
      ))
    }
    
    avg_error <- mean(abs(deg_results$data$mass_error_ppm))
    
    valueBox(
      value = paste0(round(avg_error, 2), " ppm"),
      subtitle = "Average Mass Error",
      icon = icon("bullseye"),
      color = "purple"
    )
  })
  
  # ============================================================================
  # VISUALIZATIONS
  # ============================================================================
  
  output$deg_radar_plot <- renderPlotly({
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(plotly_empty())
    }
    
    family_counts <- deg_results$data[, .N, by = family]
    
    plot_ly(
      type = 'scatterpolar',
      fill = 'toself',
      mode = 'markers+lines'
    ) %>%
      add_trace(
        r = family_counts$N,
        theta = family_counts$family,
        name = 'Products',
        marker = list(size = 10, color = '#1f77b4'),
        line = list(color = '#1f77b4', width = 2)
      ) %>%
      layout(
        polar = list(
          radialaxis = list(
            visible = TRUE,
            range = c(0, max(family_counts$N) * 1.1),
            title = "Count"
          )
        ),
        title = list(
          text = "<b>Distribution by Reaction Family</b>",
          font = list(size = 16)
        ),
        showlegend = FALSE
      )
  })
  
  output$deg_bar_transformations <- renderPlotly({
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(plotly_empty())
    }
    
    trans_counts <- deg_results$data[, .N, by = .(transformation, family)][order(-N)][1:min(15, .N)]
    
    deg_results$bar_chart_data <- trans_counts
    
    trans_counts[, hover_text := paste0(
      "Transformation: ", transformation, "\n",
      "Family: ", family, "\n",
      "Count: ", N
    )]
    
    plot_ly(
      data = trans_counts,
      x = ~N,
      y = ~reorder(transformation, N),
      color = ~family,
      type = 'bar',
      orientation = 'h',
      hovertext = ~hover_text,
      hoverinfo = "text"
    ) %>%
      layout(
        title = list(
          text = "<b>Top 15 Most Frequent Transformations</b>",
          font = list(size = 16)
        ),
        xaxis = list(title = "Number of Products"),
        yaxis = list(title = ""),
        margin = list(l = 150),
        showlegend = TRUE,
        legend = list(title = list(text = "<b>Reaction Family</b>"))
      )
  })
  
  output$`deg_bar_chart-csvexport` <- downloadHandler(
    filename = function() {
      paste("top_transformations_", gsub(" |/", "_", deg_results$ref_name), 
            "_vs_", gsub(" |/", "_", deg_results$comp_name), "_", 
            Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      if (!is.null(deg_results$bar_chart_data) && nrow(deg_results$bar_chart_data) > 0) {
        showNotification("Preparing bar chart CSV file...", type = "default", duration = 2)
        write.csv(deg_results$bar_chart_data, file, row.names = FALSE)
        showNotification("✓ Bar chart CSV file ready!", type = "message", duration = 3)
      } else {
        showNotification("⚠️ No data available for export", type = "warning", duration = 3)
      }
    }
  )
  
  output$deg_scatter_plot <- renderPlotly({
    if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
      return(plotly_empty())
    }
    
    plot_data <- if (nrow(deg_results$data) > 3000) {
      deg_results$data[sample(.N, 3000)]
    } else {
      deg_results$data
    }
    
    color_palette <- c(
      "#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00",
      "#ffff33", "#a65628", "#f781bf", "#999999", "#66c2a5",
      "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f"
    )
    
    p1 <- plot_ly() %>%
      add_trace(
        data = plot_data,
        x = ~reference_rt,
        y = ~reference_mz,
        color = ~transformation,
        colors = color_palette,
        text = ~paste0(
          "<b>REFERENCE (BEFORE)</b><br>",
          "ID: ", reference_id, "<br>",
          "m/z: ", round(reference_mz, 5), "<br>",
          "RT: ", round(reference_rt, 2), " min<br>",
          "Intensity: ", format(reference_intensity, big.mark = ","), "<br>",
          "<b>Transformation: ", transformation, "</b><br>",
          "Family: ", family
        ),
        type = "scatter",
        mode = "markers",
        marker = list(size = 8, opacity = 0.7, line = list(width = 0.5, color = 'white')),
        hovertemplate = '%{text}<extra></extra>',
        showlegend = TRUE,
        legendgroup = ~transformation
      ) %>%
      layout(
        xaxis = list(title = list(text = "<b>Retention Time (min)</b>", font = list(size = 14)),
                     gridcolor = '#e0e0e0', showline = TRUE, linewidth = 2, linecolor = 'black'),
        yaxis = list(title = list(text = "<b>m/z</b>", font = list(size = 14)),
                     gridcolor = '#e0e0e0', showline = TRUE, linewidth = 2, linecolor = 'black'),
        plot_bgcolor = '#fafafa',
        hovermode = "closest",
        title = list(text = "<b>BEFORE</b><br><sub>(Reference)</sub>",
                     font = list(size = 16, color = '#d9534f'))
      )
    
    p2 <- plot_ly() %>%
      add_trace(
        data = plot_data,
        x = ~product_rt,
        y = ~product_mz,
        color = ~transformation,
        colors = color_palette,
        text = ~paste0(
          "<b>PRODUCT (AFTER)</b><br>",
          "ID: ", product_id, "<br>",
          "m/z: ", round(product_mz, 5), "<br>",
          "RT: ", round(product_rt, 2), " min<br>",
          "RT diff: ", round(rt_difference, 2), " min<br>",
          "Intensity: ", format(product_intensity, big.mark = ","), "<br>",
          "<b>Transformation: ", transformation, "</b><br>",
          "Family: ", family, "<br>",
          "<b style='color: ", ifelse(abs(mass_error_ppm) < 5, "green", "orange"), 
          ";'>Mass error: ", round(mass_error_ppm, 2), " ppm</b>"
        ),
        type = "scatter",
        mode = "markers",
        marker = list(size = 8, opacity = 0.7, line = list(width = 0.5, color = 'white')),
        hovertemplate = '%{text}<extra></extra>',
        showlegend = FALSE,
        legendgroup = ~transformation
      ) %>%
      layout(
        xaxis = list(title = list(text = "<b>Retention Time (min)</b>", font = list(size = 14)),
                     gridcolor = '#e0e0e0', showline = TRUE, linewidth = 2, linecolor = 'black'),
        yaxis = list(title = list(text = "<b>m/z</b>", font = list(size = 14)),
                     gridcolor = '#e0e0e0', showline = TRUE, linewidth = 2, linecolor = 'black'),
        plot_bgcolor = '#fafafa',
        hovermode = "closest",
        title = list(text = "<b>AFTER</b><br><sub>(Products)</sub>",
                     font = list(size = 16, color = '#5cb85c'))
      )
    
    subplot(p1, p2, nrows = 1, shareY = TRUE, titleX = TRUE, margin = 0.05) %>%
      layout(
        title = list(
          text = paste0(
            "<b style='font-size: 18px;'>m/z vs RT: Before → After Transformation</b><br>",
            "<sub style='color: gray;'>",
            deg_results$ref_name, " → ", deg_results$comp_name,
            ifelse(nrow(deg_results$data) > 3000, 
                   paste0(" (showing ", format(nrow(plot_data), big.mark = ","), " points)"), ""),
            "</sub>"
          ),
          x = 0.5,
          xanchor = 'center'
        ),
        legend = list(
          orientation = "v",
          x = 1.02,
          y = 0.5,
          font = list(size = 10),
          title = list(text = "<b>Transformations</b>")
        ),
        margin = list(t = 100, r = 150),
        annotations = list(
          list(
            text = "← Same compounds shown in both panels",
            xref = "paper",
            yref = "paper",
            x = 0.5,
            y = -0.15,
            showarrow = FALSE,
            font = list(size = 12, color = "gray")
          )
        )
      )
  })
  
}

# =============================================================================
# HELPER FUNCTION
# =============================================================================

plotly_empty <- function() {
  plot_ly(type = "scatter", mode = "markers") %>%
    layout(
      xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
      yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
    ) %>%
    add_annotations(
      text = "No data to display\n\nClick 'Search Degradation Products' to start",
      x = 0.5,
      y = 0.5,
      xref = "paper",
      yref = "paper",
      showarrow = FALSE,
      font = list(size = 16, color = "gray")
    )
}