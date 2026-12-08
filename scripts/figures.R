# Figures and tables for the data descriptor, built only from the files in output/releases
# Run from the repository root: Rscript scripts/figures.R [version]
# Without a version, the latest release in output/releases/releases.csv is used

args <- commandArgs(trailingOnly = TRUE)

releases_dir <- file.path("output", "releases")
stopifnot(file.exists(file.path(releases_dir, "releases.csv")))

releases <- read.csv(file.path(releases_dir, "releases.csv"))
version <- if (length(args) > 0) args[1] else tail(releases$version, 1)
stopifnot(version %in% releases$version)
position <- match(version, releases$version)
release <- releases[position, ]

release_dir <- file.path(releases_dir, version)
out_dir <- file.path("output", "figures", version)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

models <- c("nn-class", "nn-reg", "bnn-class")
categories <- c("CR", "EN", "VU", "NT", "LC")
threatened <- c("CR", "EN", "VU")

# Red List colors, the same used on the website
category_colors <- c(CR = "#d81e05", EN = "#fc7f3f", VU = "#f9e814", NT = "#cce226", LC = "#60c659")
accent <- "#2f6f5e"
light <- "#9cc5b8"

# Public groups in a fixed order, new groups are added at the end
groups <- read.csv(file.path(release_dir, "groups.csv"))
public <- groups$group[!groups$internal]
group_order <- c("amphibians", "reptiles", "birds", "mammals", "orchids")
public <- c(intersect(group_order, public), setdiff(public, group_order))

capitalize <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2))
pct <- function(x) round(100 * mean(x), 1)
comma <- function(x) formatC(x, format = "d", big.mark = ",")

read_predictions <- function(dir, group, model) {
  x <- read.csv(file.path(dir, group, paste0("predictions_", model, ".csv")))
  stopifnot(!anyDuplicated(x$species), all(x$predicted_status %in% categories))
  x
}

read_sources <- function(group) {
  x <- read.csv(file.path(release_dir, group, "sources.csv"), fileEncoding = "UTF-8")
  setNames(x$value, x$item)
}

save_figure <- function(name, width, height, draw) {
  pdf(file.path(out_dir, paste0(name, ".pdf")), width = width, height = height)
  draw()
  dev.off()
  png(file.path(out_dir, paste0(name, ".png")), width = width, height = height, units = "in", res = 300)
  draw()
  dev.off()
}

# Agreement between two prediction tables on the species they share
compare <- function(a, b) {
  shared <- intersect(a$species, b$species)
  x <- a$predicted_status[match(shared, a$species)]
  y <- b$predicted_status[match(shared, b$species)]
  list(
    shared = length(shared),
    category = pct(x == y),
    threat = pct((x %in% threatened) == (y %in% threatened)),
    threatened_a = pct(x %in% threatened),
    threatened_b = pct(y %in% threatened),
    table = table(factor(x, levels = categories), factor(y, levels = categories))
  )
}

# Predictions for every public group and model
predictions <- lapply(setNames(public, public), function(g) {
  lapply(setNames(models, models), function(m) read_predictions(release_dir, g, m))
})

# Previous release with identical input, used to measure how much predictions change when the models are trained again
previous <- if (position > 1) releases[position - 1, ] else NULL
previous_dir <- if (is.null(previous)) NA else file.path(releases_dir, previous$version)
same_input <- !is.null(previous) && identical(read.csv(file.path(previous_dir, "manifest.csv")), read.csv(file.path(release_dir, "manifest.csv")))

# The BNN is only compared when both releases used the same number of generations
rerun_models <- if (same_input) models[models != "bnn-class" | previous$max_epochs_bnn == release$max_epochs_bnn] else character(0)

# Table 1, input data per group from sources.csv
sources <- lapply(setNames(public, public), read_sources)
item <- function(name) sapply(sources, `[[`, name)

table1 <- data.frame(
  group = public,
  red_list_version = item("red_list_version"),
  gbif_doi = item("gbif_doi"),
  grid_degrees = as.numeric(item("grid_resolution_degrees")),
  assessments = as.numeric(item("red_list_assessments")),
  names_unmatched = as.numeric(item("red_list_names_unmatched")),
  species_conflicting = as.numeric(item("species_conflicting")),
  cells_raw = as.numeric(item("occurrence_cells_before_cleaning")),
  cells_clean = as.numeric(item("occurrence_cells_after_cleaning")),
  training_species = as.numeric(item("training_species")),
  prediction_species = as.numeric(item("prediction_species")),
  prediction_dd = as.numeric(item("prediction_species_dd")),
  prediction_unassessed = as.numeric(item("prediction_species_unassessed")),
  species_in_files = sapply(predictions, function(p) nrow(p[["nn-class"]]))
)
write.csv(table1, file.path(out_dir, "table1_sources.csv"), row.names = FALSE)

# Table 2, predicted categories per group and model
table2 <- do.call(rbind, lapply(public, function(g) {
  do.call(rbind, lapply(models, function(m) {
    status <- predictions[[g]][[m]]$predicted_status
    counts <- table(factor(status, levels = categories))
    data.frame(group = g, model = m, species = length(status), t(as.matrix(counts)), threatened_pct = pct(status %in% threatened))
  }))
}))
write.csv(table2, file.path(out_dir, "table2_categories.csv"), row.names = FALSE)

# Agreement among the three models within each group
agreement <- do.call(rbind, lapply(public, function(g) {
  p <- predictions[[g]]
  species <- p[["nn-class"]]$species
  status <- sapply(models, function(m) p[[m]]$predicted_status[match(species, p[[m]]$species)])
  stopifnot(!anyNA(status))
  binary <- status %in% threatened
  dim(binary) <- dim(status)
  data.frame(
    group = g,
    species = length(species),
    same_category_all = pct(status[, 1] == status[, 2] & status[, 2] == status[, 3]),
    same_threat_all = pct(binary[, 1] == binary[, 2] & binary[, 2] == binary[, 3]),
    same_threat_nnclass_nnreg = pct(binary[, 1] == binary[, 2]),
    same_threat_nnclass_bnn = pct(binary[, 1] == binary[, 3]),
    same_threat_nnreg_bnn = pct(binary[, 2] == binary[, 3]),
    median_confidence_nnclass = round(median(p[["nn-class"]]$confidence), 2),
    median_confidence_bnn = round(median(p[["bnn-class"]]$confidence), 2)
  )
}))
write.csv(agreement, file.path(out_dir, "table2_agreement.csv"), row.names = FALSE)

# Table 3, accuracy written by the pipeline for each group and model
accuracy_file <- file.path(release_dir, "model_accuracy.csv")
if (file.exists(accuracy_file)) {
  accuracy <- read.csv(accuracy_file)
  accuracy[, -(1:2)] <- round(accuracy[, -(1:2)], 3)
  write.csv(accuracy, file.path(out_dir, "table3_accuracy.csv"), row.names = FALSE)
}

# Table 4, the same groups trained again on identical input in the previous release
if (length(rerun_models) > 0) {
  table4 <- do.call(rbind, lapply(c(public, "orchids_IUCNN"), function(g) {
    do.call(rbind, lapply(rerun_models, function(m) {
      v <- compare(read_predictions(previous_dir, g, m), read_predictions(release_dir, g, m))
      data.frame(group = g, model = m, species = v$shared, same_category = v$category, same_threat = v$threat)
    }))
  }))
  write.csv(table4, file.path(out_dir, "table4_repeated_training.csv"), row.names = FALSE)
}

# Table 5, workflow orchids (orchids) against the IUCNN example orchids (orchids_IUCNN) in the same release
validation <- lapply(setNames(models, models), function(m) {
  example <- read_predictions(release_dir, "orchids_IUCNN", m)
  workflow <- read_predictions(release_dir, "orchids", m)
  out <- list(example = example, workflow = workflow, against = compare(example, workflow))
  if (m %in% rerun_models) out$rerun <- compare(read_predictions(previous_dir, "orchids_IUCNN", m), example)
  out
})

table5 <- do.call(rbind, lapply(models, function(m) {
  v <- validation[[m]]
  data.frame(
    model = m,
    example_species = nrow(v$example),
    shared_species = v$against$shared,
    same_category = v$against$category,
    same_threat = v$against$threat,
    threatened_example_pct = v$against$threatened_a,
    threatened_workflow_pct = v$against$threatened_b,
    rerun_same_category = if (is.null(v$rerun)) NA else v$rerun$category,
    rerun_same_threat = if (is.null(v$rerun)) NA else v$rerun$threat
  )
}))
write.csv(table5, file.path(out_dir, "table5_orchid_validation.csv"), row.names = FALSE)

# Cross tabulations in long form, example in rows and workflow in columns
crosstabs <- do.call(rbind, lapply(models, function(m) {
  d <- as.data.frame(validation[[m]]$against$table)
  names(d) <- c("example", "workflow", "species")
  cbind(model = m, d)
}))
write.csv(crosstabs, file.path(out_dir, "orchid_crosstabs.csv"), row.names = FALSE)

# Example species that are not in the workflow prediction set
example_species <- validation[["nn-class"]]$example$species
missing <- data.frame(species = setdiff(example_species, validation[["nn-class"]]$workflow$species))
labels_file <- file.path("input", "orchids", "training_labels.csv")
if (file.exists(labels_file)) {
  # Local only, the Red List labels are not shared in the repository
  labels <- read.csv(labels_file)
  missing$training_label <- labels$labels[match(missing$species, labels$species)]
}
write.csv(missing, file.path(out_dir, "orchid_missing_species.csv"), row.names = FALSE)

# Values quoted in the text, so the manuscript can be checked against each release
numbers <- c(
  version = version,
  release_date = release$date,
  iucnn_version = release$iucnn_version,
  bnn_generations = release$max_epochs_bnn,
  previous_version = if (is.null(previous)) NA else previous$version,
  previous_same_input = same_input,
  red_list_version = paste(unique(table1$red_list_version), collapse = "; "),
  groups = length(public),
  assessments = sum(table1$assessments),
  training_species = sum(table1$training_species),
  prediction_species_sources = sum(table1$prediction_species),
  prediction_species_files = sum(table1$species_in_files),
  prediction_dd = sum(table1$prediction_dd),
  prediction_unassessed = sum(table1$prediction_unassessed),
  cells_raw = sum(table1$cells_raw),
  cells_clean = sum(table1$cells_clean),
  orchid_example_species = length(example_species),
  orchid_shared_species = validation[["nn-class"]]$against$shared,
  orchid_missing_species = nrow(missing)
)
write.csv(data.frame(item = names(numbers), value = unname(numbers)), file.path(out_dir, "numbers.csv"), row.names = FALSE)

# Figure 1, workflow from the two data sources to a release
draw_workflow <- function() {
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(xlim = c(0, 10), ylim = c(0, 10))
  node <- function(x, y, label, w = 4.4, h = 1.1, fill = "white") {
    rect(x - w / 2, y - h / 2, x + w / 2, y + h / 2, col = fill, border = "grey30")
    text(x, y, label, cex = 0.72)
  }
  link <- function(x0, y0, x1, y1) arrows(x0, y0, x1, y1, length = 0.07, col = "grey30")

  node(2.5, 9.2, paste0("IUCN Red List ", table1$red_list_version[1], "\nlatest global assessments"))
  node(7.5, 9.2, "GBIF occurrences, one download per group\none record per species and grid cell")
  node(5, 7.5, "Names matched to the Catalogue of Life (COL XR)\nexact matches only, coordinates cleaned", w = 7)
  node(2.5, 5.8, paste0("Training: ", comma(sum(table1$training_species)), " species\nassessed LC to CR"))
  node(7.5, 5.8, paste0("Prediction: ", comma(sum(table1$prediction_species)), " species\nData Deficient or not assessed"))
  node(5, 4.1, "IUCNN features\ngeography, biomes, climate, human footprint", w = 7)
  node(5, 2.6, "Three IUCNN models\nnn-class, nn-reg, bnn-class", w = 7)
  node(2.5, 0.9, paste0("Release ", version, "\npredictions, sources, checksums"), fill = "#eef4f2")
  node(7.5, 0.9, "Website\nsearch, species pages, downloads", fill = "#eef4f2")

  link(2.5, 8.65, 4.0, 8.05)
  link(7.5, 8.65, 6.0, 8.05)
  link(4.0, 6.95, 2.5, 6.35)
  link(6.0, 6.95, 7.5, 6.35)
  link(2.5, 5.25, 4.0, 4.65)
  link(7.5, 5.25, 6.0, 4.65)
  link(5, 3.55, 5, 3.15)
  link(4.0, 2.05, 2.5, 1.45)
  link(4.7, 0.9, 5.3, 0.9)
}
save_figure("figure1_workflow", 6.5, 6, draw_workflow)

# Figure 2, input species per group on a log scale
draw_inputs <- function() {
  counts <- rbind(
    "Training (assessed LC to CR)" = table1$training_species,
    "Prediction (Data Deficient)" = table1$prediction_dd,
    "Prediction (not assessed)" = table1$prediction_unassessed
  )
  fills <- c("grey35", accent, light)
  # Bars are drawn from the bottom, so rows and groups are reversed to read from the top
  plotted <- counts[3:1, ncol(counts):1, drop = FALSE]
  colnames(plotted) <- capitalize(rev(public))
  layout(matrix(1:2, ncol = 1), heights = c(1, 0.14))
  par(mar = c(4, 7, 1, 1))
  mids <- barplot(pmax(plotted, 1), beside = TRUE, horiz = TRUE, log = "x", col = fills[3:1], border = NA, las = 1, xlim = c(10, 2e5), xlab = "Species (log scale)", axes = FALSE)
  axis(1, at = 10^(1:5), labels = comma(10^(1:5)))
  text(pmax(plotted, 1) * 1.15, mids, comma(plotted), adj = 0, cex = 0.6)
  par(mar = c(0, 0, 0, 0))
  plot.new()
  legend("center", legend = rownames(counts), fill = fills, border = NA, bty = "n", horiz = TRUE, cex = 0.75)
}
save_figure("figure2_inputs", 6.5, 5, draw_inputs)

# Figure 3, share of predicted categories per group and model
draw_categories <- function() {
  layout(matrix(c(1, 2, 3, 4, 4, 4), nrow = 2, byrow = TRUE), widths = c(3.3, 2.1, 2.1), heights = c(1, 0.12))
  par(cex = 0.85)
  labels <- paste0(capitalize(public), " (", comma(table1$species_in_files), ")")
  for (m in models) {
    par(mar = c(3, if (m == models[1]) 8 else 1, 2, 1))
    shares <- sapply(public, function(g) prop.table(table(factor(predictions[[g]][[m]]$predicted_status, levels = categories))))
    shares <- shares[, ncol(shares):1, drop = FALSE]
    barplot(shares, horiz = TRUE, col = category_colors[categories], border = NA, axes = FALSE, names.arg = if (m == models[1]) rev(labels) else rep("", ncol(shares)), las = 1, xlim = c(0, 1), main = m, font.main = 1, cex.main = 1)
    axis(1, at = c(0, 0.5, 1), labels = c("0", "50", "100"))
    mtext("Species (%)", side = 1, line = 2, cex = 0.75)
  }
  par(mar = c(0, 0, 0, 0))
  plot.new()
  legend("center", legend = categories, fill = category_colors[categories], border = NA, horiz = TRUE, bty = "n")
}
save_figure("figure3_categories", 7.5, 3.8, draw_categories)

# Figure 4, confidence of the two classifiers per group
draw_confidence <- function() {
  par(mfrow = c(1, 2), mar = c(4, 7, 2, 1))
  for (m in c("nn-class", "bnn-class")) {
    values <- lapply(rev(public), function(g) predictions[[g]][[m]]$confidence)
    names(values) <- capitalize(rev(public))
    boxplot(values, horizontal = TRUE, las = 1, ylim = c(0, 1), col = "#eef4f2", border = "grey30", outline = FALSE, main = m, font.main = 1, cex.main = 1)
    mtext(if (m == "nn-class") "Largest class probability" else "Largest posterior probability", side = 1, line = 2.5, cex = 0.8)
  }
}
save_figure("figure4_confidence", 7.5, 3.5, draw_confidence)

# Figure 5, orchid validation, cross tabulations and agreement
draw_validation <- function() {
  layout(matrix(c(1, 2, 3, 4, 4, 4), nrow = 2, byrow = TRUE), heights = c(1, 0.9))
  par(cex = 0.85)
  steps <- colorRampPalette(c("white", accent))(50)
  for (m in models) {
    # Columns are workflow categories, rows are example categories with CR at the top
    z <- t(unclass(validation[[m]]$against$table))[, 5:1]
    top <- max(z)
    par(mar = c(4, 4.5, 2.5, 1))
    image(1:5, 1:5, z, col = steps, zlim = c(0, top), axes = FALSE, xlab = "Workflow (orchids)", ylab = "IUCNN example (orchids_IUCNN)", main = m, font.main = 1, cex.main = 1)
    axis(1, at = 1:5, labels = categories, tick = FALSE)
    axis(2, at = 1:5, labels = rev(categories), tick = FALSE, las = 1)
    for (i in 1:5) {
      rect(i - 0.5, 5.5 - i, i + 0.5, 6.5 - i, border = "grey30")
      for (j in 1:5) {
        if (z[i, j] > 0) text(i, j, z[i, j], col = if (z[i, j] > 0.6 * top) "white" else "black")
      }
    }
  }
  rows <- c("Workflow vs example, category", "Workflow vs example, threatened or not")
  values <- rbind(table5$same_category, table5$same_threat)
  fills <- c(accent, light)
  if (length(rerun_models) > 0) {
    rows <- c(rows, "Repeated training, category", "Repeated training, threatened or not")
    values <- rbind(values, table5$rerun_same_category, table5$rerun_same_threat)
    fills <- c(fills, "grey35", "grey75")
  }
  dimnames(values) <- list(rows, models)
  par(mar = c(3, 4.5, 1, 1))
  mids <- barplot(values, beside = TRUE, col = fills, border = NA, ylim = c(0, 130), ylab = "Species in agreement (%)", axes = FALSE)
  axis(2, at = seq(0, 100, 25), las = 1)
  shown <- !is.na(values)
  text(mids[shown], values[shown] + 5, round(values[shown]), cex = 0.8)
  legend("top", legend = rows, fill = fills, border = NA, bty = "n", ncol = 2, cex = 0.85)
}
save_figure("figure5_orchid_validation", 7.5, 6, draw_validation)

message("Figures and tables written to ", out_dir)
