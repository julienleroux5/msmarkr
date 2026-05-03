Grpcomp <- function(datamatrix, samplemetadata, Graphtype, intensitythreshold) {

  group <- as.factor(samplemetadata$Compgroup)
  group_levels <- levels(group)

  # ── 1. Compute per-group mean intensities ─────────────────────────────────
  dt <- as.data.table(datamatrix[, PrimaryId])
  colnames(dt) <- "PrimaryId"

  for (i in seq_along(group_levels)) {
    samplenames <- samplemetadata[Compgroup %in% group_levels[i], SampleName]
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with = FALSE]
    dt[, (group_levels[i]) := rowMeans(tdt)]
  }

  # ── 2. Threshold filter (melt → filter → dcast) ───────────────────────────
  dt_long <- melt(dt, id.vars = "PrimaryId", variable.name = "Compgroup", value.name = "value")
  dt_long  <- dt_long[value > intensitythreshold]
  dt       <- dcast(dt_long, PrimaryId ~ Compgroup, value.var = "value", fill = 0)

  # ── 3. Attach metadata (mz, RT, DT) ──────────────────────────────────────
  variablemetadata <- datamatrix[, c("PrimaryId", "mz", "RetentionTime", "DriftTime"), with = FALSE]
  dt_with_props <- variablemetadata[dt, on = "PrimaryId"]

  # ── 4. Plot ───────────────────────────────────────────────────────────────
  group_names <- setdiff(colnames(dt), "PrimaryId")
  dt2 <- dt[, group_names, with = FALSE] > 0

  if (Graphtype == 1) {
    a <- vennCounts(dt2)
    color <- brewer.pal(5, "Set2")
    p <- vennDiagram(a, circle.col = color)
  }
  if (Graphtype == 2) {
    p <- plot(euler(dt2, shape = "ellipse"),
              edges = list(col = "black"), labels = FALSE,
              legend = list(labels = colnames(dt2)),
              fontsize = 20,
              quantities = list(col = "black", fontsize = 15),
              fill = list(fill = brewer.pal(5, "Set2"), alpha = 0.6))
  }
  if (Graphtype == 3) {
    dt2_upset <- copy(dt2)
    dt2_upset[dt2_upset != 0] <- 1
    p <- upset(dt2_upset, sets = colnames(dt2_upset), mb.ratio = c(0.55, 0.45),
               order.by = "freq", nintersects = NA,
               main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3",
               matrix.color = "dodgerblue3", text.scale = c(3, 2, 3, 2, 3, 3))
  }

  # ── 5. Vectorised group assignment ────────────────────────────────────────
  # Build a single string key per marker from the boolean membership matrix
  presence <- as.data.table(dt2)
  presence[, PrimaryId := dt$PrimaryId]

  # Paste group names where TRUE, row-wise → combination key
  presence[, comb_key := apply(.SD, 1, function(row) {
    paste(sort(group_names[as.logical(row)]), collapse = ",")
  }), .SDcols = group_names]

  # Join keys back to the full data
  dt_with_props <- presence[, .(PrimaryId, comb_key)][dt_with_props, on = "PrimaryId"]

  # Display name helper (vectorised)
  make_display_name <- function(key) {
    parts <- strsplit(key, ",")[[1]]
    if (length(parts) == 1) paste("Only", parts)
    else paste("Common to", paste(parts, collapse = ", "))
  }

  # Split dt_with_props into a named list by comb_key — one call, no loop
  keys          <- unique(dt_with_props$comb_key)
  keys          <- keys[nzchar(keys)]
  comb_keys_vec <- dt_with_props$comb_key            # save before in-place removal
  split_data    <- split(dt_with_props, comb_keys_vec)
  split_data    <- lapply(split_data, function(d) { d[, comb_key := NULL]; d })

  display_names     <- sapply(keys, make_display_name)
  names(split_data) <- display_names[names(split_data)]

  marker_groups <- lapply(split_data, function(d) d$PrimaryId)

  dt_with_props[, comb_key := NULL]

  return(list(
    plot               = p,
    marker_groups      = marker_groups,
    marker_groups_data = split_data,
    group_names        = group_names,
    all_markers_data   = dt_with_props
  ))
}
