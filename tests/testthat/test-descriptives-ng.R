# Comprehensive test suite for `jaspDescriptivesNg` (main Descriptives analysis).

test_that("Layer 1: jaspDescriptivesNg passes strict jasp_check() against upstream Descriptives.qml", {
  warnings <- jaspNg::jasp_check(jaspDescriptivesNg::MODULE, check_qml_options = TRUE)
  expect_equal(warnings, character(0))
})

test_that("Layer 2: Classic JASP MCP oracle parity (unsplit + splitBy facGender)", {
  oracle <- jsonlite::fromJSON(
    testthat::test_path("fixtures/classic_descriptives_oracle.json"),
    simplifyVector = FALSE
  )
  df <- utils::read.csv(testthat::test_path("fixtures/debug.csv"), stringsAsFactors = FALSE)
  df$facGender <- factor(df$facGender)
  td <- tempfile("jasp_desc_oracle_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "debug.arrow"))

  extract_val <- function(v) {
    if (is.list(v) && "value" %in% names(v)) v <- v$value
    if (is.null(v) || length(v) == 0L || identical(v, "")) return(NA_real_)
    suppressWarnings(as.numeric(v))
  }

  expect_num_eq <- function(cv, nv, tol = 1e-6, info = "") {
    c_num <- extract_val(cv)
    n_num <- if (is.null(nv) || length(nv) == 0L) NA_real_ else suppressWarnings(as.numeric(nv))
    if (is.na(c_num)) {
      expect_true(is.na(n_num), info = paste(info, "expected NA, got", format(n_num)))
    } else {
      expect_equal(n_num, c_num, tolerance = tol, info = info)
    }
  }

  # Field mapping: Classic column -> NG column
  fmap <- list(
    c("Valid", "valid", 1e-12),
    c("Missing", "missing", 1e-12),
    c("MeanArithmetic", "mean", 1e-6),
    c("Std. Error of Mean", "se_mean", 1e-6),
    c("MeanCILB", "mean_ci_lo", 1e-6),
    c("MeanCIUB", "mean_ci_hi", 1e-6),
    c("MeanGeometric", "mean_geo", 1e-6),
    c("MeanHarmonic", "mean_harm", 1e-6),
    c("Median", "median", 1e-6),
    c("Mode", "mode", 2e-3),
    c("Std. Deviation", "sd", 1e-6),
    c("SdCILB", "sd_ci_lo", 1e-6),
    c("SdCIUB", "sd_ci_hi", 1e-6),
    c("Coefficient of Variation", "cv", 1e-6),
    c("MAD", "mad", 1e-6),
    c("MAD Robust", "mad_robust", 1e-6),
    c("IQR", "iqr", 1e-6),
    c("Variance", "variance", 1e-6),
    c("VarianceCILB", "var_ci_lo", 1e-6),
    c("VarianceCIUB", "var_ci_hi", 1e-6),
    c("Skewness", "skewness", 1e-6),
    c("Std. Error of Skewness", "se_skewness", 1e-6),
    c("Kurtosis", "kurtosis", 1e-6),
    c("Std. Error of Kurtosis", "se_kurtosis", 1e-6),
    c("Shapiro-Wilk", "shapiro_w", 1e-6),
    c("P-value of Shapiro-Wilk", "shapiro_p", 1e-6),
    c("Range", "range", 1e-6),
    c("Minimum", "min", 1e-6),
    c("Maximum", "max", 1e-6),
    c("q1", "q25", 1e-6),
    c("q2", "q50", 1e-6),
    c("q3", "q75", 1e-6),
    c("pc10", "pc10", 1e-6),
    c("pc90", "pc90", 1e-6),
    c("Sum", "sum", 1e-6)
  )

  for (cn in c("desc_full_unsplit", "desc_split_gender")) {
    cobj <- oracle$cases[[cn]]
    opts <- cobj$options
    opts$variables <- as.character(unlist(opts$variables))
    opts$descriptivesTableTransposed <- TRUE
    res <- jaspNg::jasp_test_run(jaspDescriptivesNg::Descriptives, ds, opts)
    jaspNg::expect_valid_document(res$document)

    c_rows <- cobj$tables$stats$rows
    ng_rows <- res$table("stats")$rows
    expect_equal(length(ng_rows), length(c_rows), info = cn)

    for (i in seq_along(c_rows)) {
      cr <- c_rows[[i]]; nr <- ng_rows[[i]]
      expect_equal(nr$var, cr$Variable, info = paste(cn, i))
      if (!is.null(cr$Level)) expect_equal(nr$level, cr$Level, info = paste(cn, i))

      is_cat <- identical(cr$Variable, "facGender")
      for (fm in fmap) {
        ck <- fm[1L]; nk <- fm[2L]; tol <- as.numeric(fm[3L])
        if (!(ck %in% names(cr))) next
        if (is_cat && identical(ck, "Mode")) {
          expect_equal(as.character(nr$mode), as.character(cr$Mode$value), info = paste(cn, i, "cat Mode"))
        } else {
          expect_num_eq(cr[[ck]], nr[[nk]], tol = tol, info = sprintf("%s[%d] %s", cn, i, ck))
        }
      }
    }

    # Check frequency table in unsplit case
    if (identical(cn, "desc_full_unsplit")) {
      cf <- cobj$tables[["tables/collection/tables_facGender"]]$rows
      nf <- res$table("freq/facGender")$rows
      expect_equal(length(nf), length(cf))
      for (i in seq_along(cf)) {
        expect_equal(nf[[i]]$level, cf[[i]]$Level)
        expect_equal(nf[[i]]$frequency, as.integer(cf[[i]]$Frequency))
        expect_num_eq(cf[[i]]$Percent, nf[[i]]$percent, tol = 1e-6)
      }
      # Check correlation & covariance tables
      cc <- cobj$tables[["associationMatrix/collection/associationMatrix_Correlation"]]$rows
      nc <- res$table("correlation")$rows
      expect_equal(nc[[1L]]$c2, as.numeric(cc[[1L]]$contGamma), tolerance = 1e-6)
      cv <- cobj$tables[["associationMatrix/collection/associationMatrix_Covariance"]]$rows
      nv <- res$table("covariance")$rows
      expect_equal(nv[[1L]]$c2, as.numeric(cv[[1L]]$contGamma), tolerance = 1e-6)
    }
  }
})

test_that("Layer 3: QML {types,value} payloads, encoded tokens, all plot types, and CAS caching", {
  td <- tempfile("jasp_desc_l3_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(42)
  df <- data.frame(
    `Score (A+B)` = stats::rnorm(40, 10, 2),
    `Measure / 2` = stats::rnorm(40, 5, 1.5),
    `Group Arm`   = factor(rep(c("Ctrl", "Trt"), each = 20)),
    check.names = FALSE
  )
  enc <- jaspNg::jasp_make_encoded_dataset(df, td)
  cas <- jaspNg::jasp_local_disk_cas(file.path(td, "cas"))

  opts <- list(
    variables = list(types = list("scale", "scale", "nominal"),
                     value = list(enc$display_to_token[["Score (A+B)"]],
                                  enc$display_to_token[["Measure / 2"]],
                                  enc$display_to_token[["Group Arm"]])),
    splitBy = list(types = "nominal", value = enc$display_to_token[["Group Arm"]]),
    distributionPlots = TRUE,
    distributionAndCorrelationPlotDensity = TRUE,
    distributionAndCorrelationPlotRugMarks = TRUE,
    qqPlot = TRUE, qqPlotCi = TRUE,
    boxPlot = TRUE, boxPlotViolin = TRUE, boxPlotJitter = TRUE,
    scatterPlot = TRUE, densityPlot = TRUE, dotPlot = TRUE,
    intervalPlot = TRUE, pieChart = TRUE, paretoPlot = TRUE, paretoPlotRule = TRUE,
    stemAndLeaf = TRUE, frequencyTables = TRUE
  )
  r1 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::Descriptives, enc$dataset, opts, cache = cas, cas_threshold_ms = 0)
  jaspNg::expect_valid_document(r1$document)
  jaspNg::expect_no_leaked_tokens(r1$document, check_ids = TRUE)
  plots <- Filter(function(n) identical(n$type, "plot"), r1$document$nodes)
  expect_gte(length(plots), 10L)
  # Regression: continuous histogram bars must set bin = list(binned = TRUE) so Vega-Lite draws vertical bars from y=0
  dist_plots <- Filter(function(n) grepl("^plots/dist/", n$id) && !grepl("Group Arm", n$title), plots)
  expect_gte(length(dist_plots), 1L)
  first_bar_layer <- if (!is.null(dist_plots[[1L]]$spec$layer)) dist_plots[[1L]]$spec$layer[[1L]] else dist_plots[[1L]]$spec
  expect_true(isTRUE(first_bar_layer$encoding$x$bin$binned))

  # Re-run with pieChart toggled off -> hits cached stats & freq steps
  opts2 <- opts; opts2$pieChart <- FALSE
  r2 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::Descriptives, enc$dataset, opts2, cache = cas, cas_threshold_ms = 0)
  expect_gte(r2$stats$hits, 4L)
})

test_that("Layer 4: Wave 2A remediation regressions (enums, factor order, split freq, stem tables, empty Inf, ordinal, discrete heatmap, transposed)", {
  td <- tempfile("jasp_desc_w2a_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df <- data.frame(
    x      = c(1.0, 2.0, 3.0, 4.0, 5.0, 6.0, NA, NA),
    y      = c(2.0, 3.0, 5.0, 4.0, 7.0, 8.0, NA, NA),
    strata = factor(c("West", "West", "West", "East", "East", "East", "AllNA", "AllNA"), levels = c("West", "East", "AllNA")),
    tier   = ordered(c("Low", "Mid", "Top", "Low", "Top", "Top", "Low", "Mid"), levels = c("Low", "Mid", "Top")),
    grp    = factor(c("Zebra", "Zebra", "Alpha", "Zebra", "Alpha", "Alpha", "Zebra", "Alpha"), levels = c("Zebra", "Alpha")),
    stringsAsFactors = FALSE
  )
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "w2a.arrow"))

  res <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(
      variables = c("x", "y", "tier"),
      splitBy = "strata",
      descriptivesTableTransposed = FALSE,
      correlation = TRUE,
      covariance = TRUE,
      associationMatrixUse = "pairwise.complete.obs",
      frequencyTables = TRUE,
      stemAndLeaf = TRUE,
      mode = TRUE, median = TRUE, quartiles = TRUE, sum = TRUE,
      meanGeometric = TRUE, meanHarmonic = TRUE,
      qqPlot = TRUE, boxPlot = TRUE, boxPlotColourPalette = TRUE,
      scatterPlot = TRUE, correlationPlots = TRUE,
      pieChart = TRUE, likertPlot = TRUE,
      heatmapPlot = TRUE, heatmapHorizontalAxis = "strata", heatmapVerticalAxis = "grp",
      heatmapStatisticDiscrete = "mode", heatmapDisplayValue = TRUE,
      colorPalette = "viridis"
    )
  )
  jaspNg::expect_valid_document(res$document)
  jaspNg::expect_no_leaked_tokens(res$document, check_ids = TRUE)

  # 1. Default transposed=FALSE layout: stats as rows, columns follow West -> East -> AllNA order
  st_tbl <- res$table("stats")
  col_labels <- vapply(st_tbl$columns[-1L], function(c) c$label, character(1L))
  expect_equal(col_labels[1:3], c("West", "East", "AllNA"))
  row_by_stat <- stats::setNames(st_tbl$rows, vapply(st_tbl$rows, function(r) r$stat, character(1L)))
  expect_equal(row_by_stat[["Minimum"]]$v3, "Inf")
  expect_equal(row_by_stat[["Maximum"]]$v3, "-Inf")
  expect_equal(row_by_stat[["Sum"]]$v3, 0.0)
  # Ordinal factor quantiles populated (Low/Mid/Top)
  expect_equal(row_by_stat[["Minimum"]]$v7, "Low")
  expect_equal(row_by_stat[["Maximum"]]$v7, "Top")
  expect_true(length(st_tbl$footnotes) >= 2L)

  # 2. Split Frequency table has leading factor column preserving West -> East -> AllNA
  ft <- res$table("freq/tier")
  expect_equal(ft$columns[[1L]]$key, "factor")
  expect_equal(unique(vapply(ft$rows, function(r) r$factor, character(1L))), c("West", "East", "AllNA"))

  # 3. Structured 3-column Stem-and-Leaf tables per split
  stem_nodes <- Filter(function(n) identical(n$type, "table") && grepl("^stem/", n$id), res$document$nodes)
  expect_gte(length(stem_nodes), 4L)
  expect_equal(vapply(stem_nodes[[1L]]$columns, function(c) c$key, character(1L)), c("stem", "sep", "leaf"))

  # 4. Q-Q plot default y-axis title & discrete heatmap modal level is string ("Low"/"Mid"/"Top"), not numeric count
  qq_nodes <- Filter(function(n) identical(n$type, "plot") && grepl("^plots/qq/", n$id), res$document$nodes)
  expect_gte(length(qq_nodes), 1L)
  hm_tier <- res$node("plots/heatmap/tier_1")
  hm_dat <- hm_tier$spec$layer[[1L]]$data$values
  hm_vals <- if (is.data.frame(hm_dat)) as.character(hm_dat$val) else vapply(hm_dat, function(r) as.character(r$val), character(1L))
  expect_true(all(hm_vals %in% c("Low", "Mid", "Top")))
})

test_that("Layer 5: Unstructured text columns compute Valid/Missing without factorizing and skip categorical-only outputs", {
  td <- tempfile("jasp_desc_unstr_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df <- data.frame(
    score = c(10.0, 20.0, 30.0, NA_real_, 50.0),
    notes = c("alpha", "beta", NA_character_, "gamma", "delta"),
    grp   = factor(c("A", "A", "B", "B", "B"), levels = c("A", "B")),
    stringsAsFactors = FALSE
  )
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "unstr.arrow"))
  expect_identical(ds$column_meta("notes")$measure, "unstructured")

  res <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(
      variables = c("score", "notes", "grp"),
      descriptivesTableTransposed = TRUE,
      valid = TRUE,
      missing = TRUE,
      mode = TRUE,
      meanArithmetic = TRUE,
      frequencyTables = TRUE,
      distributionPlots = TRUE,
      dotPlot = TRUE,
      pieChart = TRUE
    )
  )
  jaspNg::expect_valid_document(res$document)

  rows <- res$table("stats")$rows
  by_var <- stats::setNames(rows, vapply(rows, function(r) r$var, character(1L)))
  expect_equal(by_var[["notes"]]$valid, 4L)
  expect_equal(by_var[["notes"]]$missing, 1L)
  expect_true(is.null(by_var[["notes"]]$mode) || is.na(by_var[["notes"]]$mode))
  expect_true(is.null(by_var[["notes"]]$mean) || is.na(by_var[["notes"]]$mean))

  # Categorical `grp` still gets Mode & Frequency table, while `notes` (unstructured) does NOT
  expect_equal(as.character(by_var[["grp"]]$mode), "B")
  node_ids <- vapply(res$document$nodes, function(n) n$id, character(1L))
  expect_true("freq/grp" %in% node_ids)
  expect_false(any(grepl("notes", node_ids, fixed = TRUE)))
})

test_that("Layer 6: Consolidated opt_ci, opt_proportion, jg_fft_kde extreme-scale mode, and jaspGraphsNg palettes", {
  td <- tempfile("jasp_desc_l6_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(123)
  base_x <- stats::rnorm(30, mean = 5.0, sd = 1.2)
  df <- data.frame(
    x    = base_x,
    xbig = base_x * 1e100,
    y    = base_x * 0.7 + stats::rnorm(30, sd = 0.5),
    grp  = factor(rep(c("G1", "G2"), each = 15), levels = c("G1", "G2")),
    rowg = factor(rep(c("R1", "R2", "R3"), times = 10), levels = c("R1", "R2", "R3")),
    stringsAsFactors = FALSE
  )
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "l6.arrow"))

  # Percentage CI levels, proportion transparency (40 vs 0.4), separated density + histogram, colorblindAlt + gray
  res_dens <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(
      variables = c("x", "xbig", "y"),
      descriptivesTableTransposed = TRUE,
      mode = TRUE,
      meanCi = TRUE, meanCiLevel = 90,
      sdCi = TRUE, sdCiLevel = "90%",
      varianceCi = TRUE, varianceCiLevel = 90,
      qqPlot = TRUE, qqPlotCi = TRUE, qqPlotCiLevel = "90%",
      scatterPlot = TRUE, scatterPlotRegressionLine = TRUE,
      scatterPlotRegressionLineCi = TRUE, scatterPlotRegressionLineCiLevel = 90,
      densityPlot = TRUE, densityPlotSeparate = "grp",
      densityPlotType = "density", densityPlotTransparency = 40,
      heatmapPlot = TRUE, heatmapHorizontalAxis = "grp", heatmapVerticalAxis = "rowg",
      colorPalette = "colorblindAlt"
    )
  )
  jaspNg::expect_valid_document(res_dens$document)
  rows <- res_dens$table("stats")$rows
  by_var <- stats::setNames(rows, vapply(rows, function(r) r$var, character(1L)))
  expect_true(is.finite(by_var[["xbig"]]$mode))
  expect_equal(by_var[["xbig"]]$mode / 1e100, by_var[["x"]]$mode, tolerance = 1e-6)
  expect_true(is.finite(by_var[["x"]]$mean_ci_lo) && is.finite(by_var[["x"]]$sd_ci_lo))
  expect_true("plots/density/x" %in% res_dens$node_ids)
  expect_true("plots/heatmap/x" %in% res_dens$node_ids)

  res_hist <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(
      variables = c("x"),
      densityPlot = TRUE, densityPlotSeparate = "grp",
      densityPlotType = "histogram", customHistogramPosition = "identity",
      densityPlotTransparency = 0.4,
      colorPalette = "gray"
    )
  )
  jaspNg::expect_valid_document(res_hist$document)
  expect_true("plots/density/x" %in% res_hist$node_ids)
})

test_that("Batch 3A P0 visual-parity: dot plot y-padding/clean axis and uncolored multi-group violin detail", {
  set.seed(104L)
  ds <- data.frame(
    x = rnorm(60L, mean = 15.0, sd = 3.0),
    strata = factor(rep(c("West", "East"), each = 30L), levels = c("West", "East")),
    stringsAsFactors = FALSE
  )

  # 1. Categorical and continuous dot plots: padded y-domain > max_stack, axis = NULL, horizontal short labels
  res_dot <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(variables = c("x", "strata"), dotPlot = TRUE)
  )
  jaspNg::expect_valid_document(res_dot$document)
  for (pid in c("plots/dot/x", "plots/dot/strata")) {
    spec <- res_dot$plot(pid)$spec
    max_s <- max(spec$data$values$stack)
    expect_true(is.null(spec$encoding$y$axis))
    y_dom <- as.numeric(spec$encoding$y$scale$domain)
    expect_equal(y_dom[1L], 0.0)
    expect_gt(y_dom[2L], max_s)
  }
  spec_strata <- res_dot$plot("plots/dot/strata")$spec
  expect_identical(as.character(spec_strata$encoding$x$sort), c("West", "East"))
  expect_equal(spec_strata$encoding$x$axis$labelAngle, 0)

  # 2. Multi-group violin boxplot without colour palette keeps per-group detail encoding
  res_box <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives,
    ds,
    list(
      variables = c("x"),
      splitBy = "strata",
      boxPlot = TRUE,
      boxPlotBoxPlot = TRUE,
      boxPlotViolin = TRUE,
      boxPlotColourPalette = FALSE
    )
  )
  jaspNg::expect_valid_document(res_box$document)
  b_spec <- res_box$plot("plots/box/x")$spec
  b_marks <- vapply(b_spec$layer, function(ly) if (is.list(ly$mark)) ly$mark$type else as.character(ly$mark), character(1L))
  area_ly <- b_spec$layer[[which(b_marks == "area")[1L]]]
  expect_identical(area_ly$encoding$detail$field, "group")
  expect_identical(area_ly$encoding$detail$type, "nominal")
})

test_that("P1 visual-parity regression: heatmap viridis/colorblind contrast, dual-axis Pareto, and Likert zero-rule/abs-ticks", {
  df <- data.frame(
    val   = c(0.0, 0.25, 0.85, 1.0),
    row_c = factor(c("R1", "R1", "R2", "R2"), levels = c("R1", "R2")),
    col_c = factor(c("C1", "C2", "C1", "C2"), levels = c("C1", "C2")),
    cat   = factor(c("A", "A", "B", "C"), levels = c("A", "B", "C")),
    lik   = ordered(c("1", "2", "3", "2"), levels = c("1", "2", "3")),
    stringsAsFactors = FALSE
  )

  # 1. Heatmap: colorblind -> blues scheme; viridis -> inverted dark/bright adaptive label contrast
  r_cb <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, df,
    list(
      variables = "val", heatmapPlot = TRUE,
      heatmapHorizontalAxis = "col_c", heatmapVerticalAxis = "row_c",
      heatmapDisplayValue = TRUE, colorPalette = "colorblind"
    )
  )
  cb_json <- jaspNg::jasp_to_json(r_cb$plot("plots/heatmap/val")$spec)
  expect_true(grepl('"scheme":"blues"', gsub("\\s+", "", cb_json), fixed = TRUE))

  r_vir <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, df,
    list(
      variables = "val", heatmapPlot = TRUE,
      heatmapHorizontalAxis = "col_c", heatmapVerticalAxis = "row_c",
      heatmapDisplayValue = TRUE, colorPalette = "viridis"
    )
  )
  vir_spec <- r_vir$plot("plots/heatmap/val")$spec
  expect_identical(vir_spec$resolve$scale$color, "independent")
  text_ly <- vir_spec$layer[[2L]]
  rows_v <- text_ly$data$values
  by_val <- stats::setNames(as.character(rows_v$text_color), sprintf("%.2f", as.numeric(rows_v$val)))
  expect_identical(unname(by_val[["0.00"]]), "#ffffff")
  expect_identical(unname(by_val[["0.25"]]), "#ffffff")
  expect_identical(unname(by_val[["0.85"]]), "#0f172a")
  expect_identical(unname(by_val[["1.00"]]), "#0f172a")

  # 2. Pareto: dual independent y-axes (Counts + Percentage (%) right axis) + clip=FALSE on points
  r_par <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, df,
    list(variables = "cat", paretoPlot = TRUE, paretoPlotRule = TRUE, paretoPlotRuleCi = 80)
  )
  par_spec <- r_par$plot("plots/pareto/cat")$spec
  expect_identical(par_spec$resolve$scale$y, "independent")
  par_json <- jaspNg::jasp_to_json(par_spec)
  expect_true(grepl('"Counts"', par_json, fixed = TRUE))
  expect_true(grepl('"Percentage (%)"', par_json, fixed = TRUE))
  expect_true(grepl('"right"', par_json, fixed = TRUE))
  flat_par <- unlist(lapply(par_spec$layer, function(ly) if (!is.null(ly$layer)) ly$layer else list(ly)), recursive = FALSE)
  pt_lys <- Filter(function(ly) identical(if (is.list(ly$mark)) ly$mark$type else ly$mark, "point"), flat_par)
  expect_gte(length(pt_lys), 1L)
  expect_identical(pt_lys[[1L]]$mark$clip, FALSE)

  # 3. Likert: zero rule is Layer 1 behind opaque bars with symmetric positive abs() ticks
  r_lik <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, df,
    list(variables = "lik", likertPlot = TRUE, likertPlotAssumeVariablesSameLevel = TRUE)
  )
  lik_spec <- r_lik$plot("plots/likert")$spec
  first_mark <- if (is.list(lik_spec$layer[[1L]]$mark)) lik_spec$layer[[1L]]$mark$type else lik_spec$layer[[1L]]$mark
  expect_identical(first_mark, "rule")
  bar_lys <- Filter(function(ly) identical(if (is.list(ly$mark)) ly$mark$type else ly$mark, "bar"), lik_spec$layer)
  expect_gte(length(bar_lys), 1L)
  expect_equal(as.numeric(bar_lys[[1L]]$mark$opacity), 1.0)
  x_ax <- bar_lys[[1L]]$encoding$x$axis
  expect_equal(as.numeric(x_ax$values), c(-100, -50, 0, 50, 100))
  expect_identical(x_ax$labelExpr, "abs(datum.value)")
})

test_that("Wave 7: smooth scatter plot pads nice y-domain and raises CI ribbon opacity for Dark mode", {
  set.seed(714L)
  x_a <- seq(210, 267, length.out = 25L)
  y_a <- 28 - 0.015 * (x_a - 250)^2 + stats::rnorm(25L, 0, 2)
  y_a[3L] <- 9.4
  x_z <- seq(240, 300, length.out = 25L)
  y_z <- 22 + 0.05 * (x_z - 240) + stats::rnorm(25L, 0, 2)
  df <- data.frame(
    x = c(x_a, x_z),
    y = c(y_a, y_z),
    arm = factor(c(rep("Alpha", 25L), rep("Zebra", 25L)), levels = c("Zebra", "Alpha"))
  )
  res <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, df,
    list(
      variables = c("x", "y"),
      splitBy = "arm",
      scatterPlot = TRUE,
      scatterPlotRegressionLine = TRUE,
      scatterPlotRegressionLineType = "smooth",
      scatterPlotRegressionLineCi = TRUE,
      scatterPlotGraphTypeAbove = "histogram",
      scatterPlotGraphTypeRight = "none",
      scatterPlotLegend = FALSE
    )
  )
  jaspNg::expect_valid_document(res$document)
  spec <- res$plot("plots/scatter/x_y")$spec
  top_x_sc <- spec$vconcat[[1L]]$encoding$x$scale
  ribbon <- spec$vconcat[[2L]]$layer[[1L]]
  pts <- spec$vconcat[[2L]]$layer[[2L]]
  expect_equal(top_x_sc$domain, pts$encoding$x$scale$domain)
  expect_true(isTRUE(top_x_sc$nice))
  expect_true(isTRUE(pts$encoding$y$scale$nice))
  expect_lt(pts$encoding$y$scale$domain[1L], 9.4)
  expect_identical(ribbon$mark$type, "area")
  expect_gte(as.numeric(ribbon$mark$opacity), 0.28)
})
