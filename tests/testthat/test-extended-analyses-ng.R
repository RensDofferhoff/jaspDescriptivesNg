# Comprehensive 4-layer test suite for all 4 new analyses in `jaspDescriptivesNg`:
# `raincloudPlots`, `DescriptivesTimeSeries`, `flexplot`, and `jaspPlotBuilder`
# plus cross-analysis D11 safety, CAS invariants, and strict Node Vega-Lite v6 + Vega compilation.

.collect_doc_plots <- function(doc) {
  out <- list()
  walk <- function(nodes) {
    for (n in unclass(nodes)) {
      if (identical(n$type, "plot") && is.list(n$spec)) {
        out[[length(out) + 1L]] <<- n
      } else if (identical(n$type, "section") && is.list(n$children)) {
        walk(n$children)
      }
    }
  }
  walk(doc$nodes)
  out
}

.find_vl6_entries <- function() {
  roots <- c(
    "/home/sp42/jasp-desktop/web/node_modules",
    normalizePath(file.path(testthat::test_path(), "../../../../../web/node_modules"), mustWork = FALSE)
  )
  for (r in unique(roots)) {
    if (!dir.exists(r)) next
    pnpm_dir <- file.path(r, ".pnpm")
    if (dir.exists(pnpm_dir)) {
      vl6_hits <- list.files(pnpm_dir, pattern = "^vega-lite@6\\.", full.names = TRUE)
      vg6_hits <- list.files(pnpm_dir, pattern = "^vega@6\\.", full.names = TRUE)
      if (length(vl6_hits) > 0L && length(vg6_hits) > 0L) {
        vl_js <- file.path(vl6_hits[1L], "node_modules", "vega-lite", "build", "index.js")
        vg_js <- file.path(vg6_hits[1L], "node_modules", "vega", "build", "vega.module.js")
        if (file.exists(vl_js) && file.exists(vg_js)) {
          return(list(vl = vl_js, vega = vg_js))
        }
      }
    }
  }
  NULL
}

.compile_vl6_specs_node <- function(specs_named) {
  node_bin <- Sys.which("node")
  entries <- .find_vl6_entries()
  if (!nzchar(node_bin) || is.null(entries)) {
    testthat::skip("Node or web/node_modules vega-lite@6 / vega@6 not available")
  }
  tmp_in <- tempfile("vl6_specs_", fileext = ".jsonl")
  on.exit(unlink(tmp_in), add = TRUE)
  lines <- vapply(seq_along(specs_named), function(i) {
    it <- specs_named[[i]]
    jaspNg::jasp_to_json(list(name = it$name, spec = it$spec))
  }, character(1L))
  writeLines(lines, tmp_in, useBytes = TRUE)

  js_script <- paste(
    'import fs from "node:fs";',
    'import { pathToFileURL } from "node:url";',
    'const [vlPath, vegaPath, inPath] = process.argv.slice(2);',
    'const vl = await import(pathToFileURL(vlPath).href);',
    'const vega = await import(pathToFileURL(vegaPath).href);',
    'const lines = fs.readFileSync(inPath, "utf8").trim().split(/\\r?\\n/).filter(Boolean);',
    'let errs = [], warns = [], checked = 0;',
    'for (const line of lines) {',
    '  const it = JSON.parse(line);',
    '  checked++;',
    '  if (it.spec.config) errs.push(it.name + ": top-level config present");',
    '  if (JSON.stringify(it.spec).includes("jasp_zoom")) errs.push(it.name + ": jasp_zoom emitted");',
    '  const logger = {',
    '    level: () => 4,',
    '    warn: (...a) => warns.push(it.name + ": " + a.join(" ")),',
    '    error: (...a) => errs.push(it.name + ": " + a.join(" ")),',
    '    info: () => {}, debug: () => {}',
    '  };',
    '  try {',
    '    const compiled = vl.compile(it.spec, { logger });',
    '    vega.parse(compiled.spec);',
    '  } catch (e) {',
    '    errs.push(it.name + ": " + e.message);',
    '  }',
    '}',
    'console.log(JSON.stringify({ vlVersion: vl.version, vegaVersion: vega.version, checked, errs, warns }));',
    sep = "\n"
  )
  tmp_js <- tempfile("vl6_check_", fileext = ".mjs")
  on.exit(unlink(tmp_js), add = TRUE)
  writeLines(js_script, tmp_js)

  out <- system2(node_bin, c(tmp_js, entries$vl, entries$vega, tmp_in), stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) {
    stop(sprintf("Node VL6 compile check failed (status %d): %s", status, paste(out, collapse = "\n")), call. = FALSE)
  }
  jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)
}

.doc_node_ids <- function(doc) {
  vapply(unclass(doc$nodes), function(n) as.character(n$id %||% ""), character(1L))
}

.doc_table <- function(doc, id) {
  hits <- Filter(function(n) identical(n$type, "table") && identical(n$id, id), unclass(doc$nodes))
  if (length(hits) == 0L) stop(sprintf("Table '%s' not found in document", id), call. = FALSE)
  hits[[1L]]
}

# ── Layer 0: Full 5-Analysis Module Contract & QML Validation ────────────────

test_that("Extended Layer 0: all 5 analyses registered and pass strict jasp_check() with 0 warnings", {
  expect_setequal(
    names(jaspDescriptivesNg::MODULE$analyses),
    c("Descriptives", "raincloudPlots", "DescriptivesTimeSeries", "flexplot", "jaspPlotBuilder")
  )
  warnings <- jaspNg::jasp_check(jaspDescriptivesNg::MODULE, check_qml_options = TRUE)
  expect_equal(warnings, character(0))

  # Also check nested COMMON QML forms directly
  inst_qml <- system.file("qml", package = "jaspDescriptivesNg")
  if (!nzchar(inst_qml)) inst_qml <- normalizePath(file.path(testthat::test_path(), "../../inst/qml"))
  for (pair in list(
    c("DescriptivesTimeSeries", file.path(inst_qml, "common", "DescriptivesTimeSeriesForm.qml")),
    c("flexplot",               file.path(inst_qml, "common", "FlexplotForm.qml"))
  )) {
    aname <- pair[1L]; qpath <- pair[2L]
    expect_true(file.exists(qpath))
    spec <- attr(jaspDescriptivesNg::MODULE$analyses[[aname]], "jasp_analysis")
    acc <- jaspNg::options_accepted_names(spec$options)
    txt <- paste(readLines(qpath, warn = FALSE), collapse = "\n")
    clean <- gsub("\\bAvailableVariablesList\\s*\\{[^}]*\\}", "", txt, perl = TRUE)
    m <- gregexpr('\\bname\\s*:\\s*"([^"]+)"', clean, perl = TRUE)
    hits <- regmatches(clean, m)[[1L]]
    nms <- setdiff(unique(sub('^.*name\\s*:\\s*"([^"]+)".*$', "\\1", hits, perl = TRUE)), "allVariablesList")
    expect_equal(setdiff(nms, acc), character(0), info = aname)
  }
})

# ── Analysis 2: Raincloud Plots ──────────────────────────────────────────────

test_that("Raincloud Plots: statistics parity, full feature matrix, factor order, and CAS hits", {
  td <- tempfile("jasp_rc_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(101)
  n_subj <- 18L
  subj <- rep(sprintf("S%02d", seq_len(n_subj)), each = 2L)
  cond <- factor(rep(c("Post", "Pre"), times = n_subj), levels = c("Post", "Pre"))
  arm  <- factor(rep(c("Trt", "Ctrl"), each = n_subj), levels = c("Trt", "Ctrl"))
  y1   <- stats::rnorm(2L * n_subj, mean = ifelse(cond == "Post", 12, 8), sd = 2.0)
  y2   <- stats::rnorm(2L * n_subj, mean = 50, sd = 5.0)
  y2[c(3L, 11L)] <- NA_real_
  cov_num <- stats::rnorm(2L * n_subj, 0, 1)
  cov_cat <- factor(rep(c("Zeta", "Alpha"), length.out = 2L * n_subj), levels = c("Zeta", "Alpha"))

  df <- data.frame(
    y1 = y1, y2 = y2, cond = cond, arm = arm, subj = subj,
    cov_num = cov_num, cov_cat = cov_cat,
    stringsAsFactors = FALSE
  )
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "rc.arrow"))
  cas <- jaspNg::jasp_local_disk_cas(file.path(td, "cas"))

  # 1. Empty preview + observationId without primaryFactor callout
  r_empty <- jaspNg::jasp_test_run(jaspDescriptivesNg::raincloudPlots, ds, list(table = TRUE))
  jaspNg::expect_valid_document(r_empty$document)
  expect_true("raincloud_stats_preview" %in% r_empty$node_ids)

  r_need_prim <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, ds,
    list(dependentVariables = c("y1"), observationId = "subj")
  )
  jaspNg::expect_valid_document(r_need_prim$document)
  expect_true("raincloud_id_requires_primary" %in% r_need_prim$node_ids)

  # 2. Primary + Secondary + Table + Within-Subject Cousineau-Morey CI + ID lines + Mean lines
  opts1 <- list(
    dependentVariables = c("y1", "y2"),
    primaryFactor      = "cond",
    secondaryFactor    = "arm",
    observationId      = "subj",
    table              = TRUE,
    tableBoxStatistics = TRUE,
    mean               = TRUE,
    meanLines          = TRUE,
    meanInterval       = TRUE,
    meanIntervalOption = "ci",
    meanCiWidth        = 90,
    vioOpacity         = 60,
    pointOpacity       = 50,
    vioSmoothing       = 100,
    showLegend         = TRUE,
    colorPalette       = "viridis"
  )
  r1 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::raincloudPlots, ds, opts1, cache = cas, cas_threshold_ms = 0)
  jaspNg::expect_valid_document(r1$document)
  plots1 <- .collect_doc_plots(r1$document)
  expect_equal(length(plots1), 2L)

  # Verify non-alphabetical factor order preserved (Post before Pre, Trt before Ctrl)
  st_nodes <- Filter(function(n) identical(n$type, "table") && grepl("^raincloud_stats", n$id), r1$document$nodes)
  expect_equal(length(st_nodes), 2L)
  rows_y1 <- st_nodes[[1L]]$rows
  expect_equal(rows_y1[[1L]]$primaryFactor, "Post")
  expect_equal(rows_y1[[1L]]$secondaryFactor, "Trt")
  expect_equal(rows_y1[[2L]]$primaryFactor, "")
  expect_equal(rows_y1[[2L]]$secondaryFactor, "Ctrl")
  expect_equal(rows_y1[[3L]]$primaryFactor, "Pre")
  # Verify exact mean & Tukey median match base R
  g_post_trt <- y1[cond == "Post" & arm == "Trt"]
  expect_equal(rows_y1[[1L]]$mean, mean(g_post_trt), tolerance = 1e-10)
  expect_equal(rows_y1[[1L]]$middle, stats::median(g_post_trt), tolerance = 1e-10)
  expect_true(is.finite(rows_y1[[1L]]$lowerBound) && rows_y1[[1L]]$lowerBound < rows_y1[[1L]]$mean)
  expect_true(is.finite(rows_y1[[1L]]$upperBound) && rows_y1[[1L]]$upperBound > rows_y1[[1L]]$mean)
  # Missing count note on y2
  expect_true(grepl("excludes 2 observations", st_nodes[[2L]]$footnotes[[1L]]$text))

  # 3. CAS hit: toggling `table = FALSE` hits BOTH cached plot steps
  opts2 <- opts1; opts2$table <- FALSE
  r2 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::raincloudPlots, ds, opts2, cache = cas, cas_threshold_ms = 0)
  expect_gte(r2$stats$hits, 2L)

  # 4. Horizontal + continuous covariate + custom sides + custom colors + custom axis limits + jitter + custom interval
  opts3 <- list(
    dependentVariables = c("y1"),
    primaryFactor      = "cond",
    covariate          = "cov_num",
    covariatePalette   = "colors_continuous_plasma",
    horizontal         = TRUE,
    jitter             = TRUE,
    customAxisLimits   = TRUE,
    lowerAxisLimit     = 5.0,
    upperAxisLimit     = 14.0,
    mean               = TRUE,
    meanPosition       = "onAxisTicks",
    meanIntervalCustom = TRUE,
    customSides        = TRUE,
    customColors       = TRUE,
    numberOfClouds     = 2L,
    customizationTable = list(
      list(values = list("L", "R")),
      list(values = list(10.0, 6.0)),
      list(values = list(14.0, 10.0)),
      list(values = list("#E69F00", "steelblue"))
    ),
    table = TRUE
  )
  r3 <- jaspNg::jasp_test_run(jaspDescriptivesNg::raincloudPlots, ds, opts3)
  jaspNg::expect_valid_document(r3$document)
  p3 <- .collect_doc_plots(r3$document)
  expect_equal(length(p3), 1L)
  expect_true(grepl("custom", p3[[1L]]$caption, ignore.case = TRUE))

  # 5. Categorical covariate + SE / SD intervals
  r4 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, ds,
    list(
      dependentVariables = c("y1"),
      primaryFactor      = "cond",
      covariate          = "cov_cat",
      mean               = TRUE,
      meanInterval       = TRUE,
      meanIntervalOption = "se",
      table              = TRUE
    )
  )
  jaspNg::expect_valid_document(r4$document)
  expect_equal(length(.collect_doc_plots(r4$document)), 1L)
})

# ── Analysis 3: Time Series Descriptives ─────────────────────────────────────

test_that("Time Series Descriptives: exact stats, ACF/PACF, filtering, time parsing, and CAS", {
  td <- tempfile("jasp_ts_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(202)
  n <- 30L
  y <- numeric(n)
  y[1L] <- 10.0
  for (i in 2:n) y[i] <- 0.65 * y[i - 1L] + stats::rnorm(1L, mean = 3.5, sd = 1.0)
  y_miss <- y; y_miss[c(5L, 12L)] <- NA_real_

  dates <- seq.Date(as.Date("2024-01-01"), by = "day", length.out = n)
  df <- data.frame(
    y         = y,
    y_miss    = y_miss,
    date_col  = dates,
    date_str  = format(dates, "%Y-%m-%d"),
    t_unsort  = rev(seq_len(n)),
    t_bad     = c("2024-01-01", "not-a-date", format(dates[3:n], "%Y-%m-%d")),
    stringsAsFactors = FALSE
  )
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "ts.arrow"))
  cas <- jaspNg::jasp_local_disk_cas(file.path(td, "cas"))

  # 1. Empty preview
  r0 <- jaspNg::jasp_test_run(jaspDescriptivesNg::DescriptivesTimeSeries, ds, list())
  jaspNg::expect_valid_document(r0$document)
  expect_true("ts_descriptives" %in% r0$node_ids)

  # 2. Full run with native Date + density marginal + lag plot + ACF (Bartlett MA) + PACF
  opts_full <- list(
    dependent                   = "y",
    time                        = "date_col",
    descriptivesTableTransposed = TRUE,
    timeSeriesPlot              = TRUE,
    timeSeriesPlotType          = "both",
    timeSeriesPlotDistribution  = "density",
    lagPlot                     = TRUE,
    lagPlotLag                  = 2L,
    lagPlotRegressionLine       = TRUE,
    lagPlotRegressionType       = "smooth",
    lagPlotRegressionCi         = TRUE,
    lagPlotRegressionCiLevel    = 95,
    acf                         = TRUE,
    acfMaxLag                   = 8L,
    acfZeroLag                  = TRUE,
    acfCi                       = TRUE,
    acfCiType                   = "movingAverage",
    pacf                        = TRUE,
    pacfMaxLag                  = 8L,
    pacfCi                      = TRUE
  )
  r1 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::DescriptivesTimeSeries, ds, opts_full, cache = cas, cas_threshold_ms = 0)
  jaspNg::expect_valid_document(r1$document)

  row1 <- .doc_table(r1$document, "ts_descriptives")$rows[[1L]]
  expect_equal(row1$valid, n)
  expect_equal(row1$missing, 0L)
  expect_equal(row1$mean, mean(y), tolerance = 1e-10)
  expect_equal(row1$sd, stats::sd(y), tolerance = 1e-10)
  expect_equal(row1$var, stats::var(y), tolerance = 1e-10)
  expect_equal(row1$min, min(y), tolerance = 1e-10)
  expect_equal(row1$max, max(y), tolerance = 1e-10)
  expect_equal(row1$start, y[1L], tolerance = 1e-10)
  expect_equal(row1$end, y[n], tolerance = 1e-10)
  expect_equal(row1$ar, stats::cor(y[-1L], y[-n]), tolerance = 1e-10)
  expect_equal(length(.collect_doc_plots(r1$document)), 4L)

  # 3. CAS hit when toggling table orientation & turning off PACF
  opts_warm <- opts_full
  opts_warm$descriptivesTableTransposed <- FALSE
  opts_warm$pacf <- FALSE
  r2 <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::DescriptivesTimeSeries, ds, opts_warm, cache = cas, cas_threshold_ms = 0)
  expect_gte(r2$stats$hits, 4L) # prepare, stats, ts_plot, lag_plot, acf all hit!

  # 4. Date filter + histogram marginal + linear lag regression
  r_filt <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::DescriptivesTimeSeries, ds,
    list(
      dependent                  = "y",
      time                       = "date_str",
      filter                     = TRUE,
      filterBy                   = "date",
      dateStart                  = "2024-01-05",
      dateEnd                    = "2024-01-20",
      timeSeriesPlot             = TRUE,
      timeSeriesPlotDistribution = "histogram",
      lagPlot                    = TRUE,
      lagPlotRegressionType      = "linear"
    )
  )
  jaspNg::expect_valid_document(r_filt$document)
  st_rows <- stats::setNames(r_filt$table("ts_descriptives")$rows, vapply(r_filt$table("ts_descriptives")$rows, function(r) r$stat, character(1L)))
  expect_equal(st_rows[["Valid"]]$val, 16L)

  # 5. Missing values policies (`listwise` vs `longest`) + unsorted time + invalid time warning
  r_miss <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::DescriptivesTimeSeries, ds,
    list(
      dependent     = "y_miss",
      time          = "t_unsort",
      acf           = TRUE,
      acfNaAction   = "longest",
      pacf          = TRUE,
      pacfNaAction  = "listwise"
    )
  )
  jaspNg::expect_valid_document(r_miss$document)
  expect_true("time_sorting" %in% r_miss$node_ids)
  expect_true("ts_acf_note" %in% r_miss$node_ids)
  expect_true("ts_pacf_note" %in% r_miss$node_ids)

  r_bad <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::DescriptivesTimeSeries, ds,
    list(dependent = "y", time = "t_bad")
  )
  jaspNg::expect_valid_document(r_bad$document)
  expect_true("time_warning" %in% r_bad$node_ids)
})

# ── Analysis 4: Flexplot ─────────────────────────────────────────────────────

test_that("Flexplot: all dispatch modes (0/1/2 predictors, 0/1/2 panels), smoothers, ghost lines, CAS", {
  td <- tempfile("jasp_fp_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(303)
  n <- 60L
  df <- data.frame(
    y    = stats::rnorm(n, 20, 4),
    x1   = stats::rnorm(n, 5, 2),
    x2   = stats::rnorm(n, 10, 3),
    cat1 = factor(rep(c("High", "Low", "Mid"), length.out = n), levels = c("High", "Low", "Mid")),
    cat2 = factor(rep(c("West", "East"), each = n / 2L), levels = c("West", "East")),
    cat3 = factor(rep(c("P1", "P2"), times = n / 2L), levels = c("P1", "P2")),
    stringsAsFactors = FALSE
  )
  df$y <- df$y + 1.5 * df$x1 - 0.3 * df$x1^2 + ifelse(df$cat1 == "High", 4, 0)
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "fp.arrow"))
  cas <- jaspNg::jasp_local_disk_cas(file.path(td, "cas"))

  # Empty callout
  r0 <- jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list())
  expect_true("flexplot_empty" %in% r0$node_ids)

  # Dispatch matrix
  cases <- list(
    univar_num  = list(dependent = "y"),
    univar_cat  = list(dependent = "cat1"),
    cat_1pred   = list(dependent = "y", variables = c("cat1"), intervals = "Standard errors"),
    num_loess   = list(dependent = "y", variables = c("x1"), type = "Loess", confidence = TRUE),
    num_quad    = list(dependent = "y", variables = c("x1"), type = "Quadratic", confidence = TRUE),
    num_cubic   = list(dependent = "y", variables = c("x1"), type = "Cubic", confidence = FALSE),
    two_pred_nc = list(dependent = "y", variables = c("x1", "cat1"), type = "Regression", palette = "Nature"),
    two_pred_nn = list(dependent = "y", variables = c("x1", "x2"), palette = "AAAS"),
    paneled_2x2 = list(dependent = "y", variables = c("x1", "cat1"), paneledVars = c("cat2", "cat3"), ghost = TRUE, bw = TRUE, nameX = "Pred X", nameY = "Outcome Y")
  )
  for (cn in names(cases)) {
    res <- jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, cases[[cn]])
    jaspNg::expect_valid_document(res$document)
    expect_equal(length(.collect_doc_plots(res$document)), 1L, info = cn)
  }

  # CAS hit check
  r_cold <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::flexplot, ds, cases$paneled_2x2, cache = cas, cas_threshold_ms = 0)
  opts_same <- cases$paneled_2x2; opts_same$theme <- "Dark" # theme is handled centrally, not passed to step
  r_warm <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::flexplot, ds, opts_same, cache = cas, cas_threshold_ms = 0)
  expect_gte(r_warm$stats$hits, 1L)
})

# ── Analysis 5: Plot Builder ─────────────────────────────────────────────────

test_that("Plot Builder: multi-tab geometries, RM pivot, faceting, combined grid, and strict per-tab CAS", {
  td <- tempfile("jasp_pb_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(404)
  n <- 36L
  df <- data.frame(
    x_num  = stats::rnorm(n, 10, 2),
    y_num  = stats::rnorm(n, 25, 5),
    sz     = stats::runif(n, 1, 5),
    grp    = factor(rep(c("Beta", "Alpha"), each = n / 2L), levels = c("Beta", "Alpha")),
    cat_x  = factor(rep(c("T3", "T1", "T2"), length.out = n), levels = c("T3", "T1", "T2")),
    facet1 = factor(rep(c("North", "South"), times = n / 2L), levels = c("North", "South")),
    lbl    = sprintf("R%d", seq_len(n)),
    rm_t1  = stats::rnorm(n, 10, 2),
    rm_t2  = stats::rnorm(n, 14, 2),
    dt     = seq.Date(as.Date("2024-03-01"), by = "day", length.out = n),
    stringsAsFactors = FALSE
  )
  df$y_num <- df$y_num + 0.8 * df$x_num
  ds <- jaspNg::jasp_dataset_from_df(df, file.path(td, "pb.arrow"))
  cas <- jaspNg::jasp_local_disk_cas(file.path(td, "cas"))

  tab1 <- list(
    value = "Hist + Dens",
    variableXPlotBuilder = "x_num",
    variableColorPlotBuilder = "grp",
    colorByGroup = "grouping",
    addHistogram = TRUE,
    addDensity = TRUE,
    densityOverlayMode = "count",
    blackHistogramOutline = TRUE
  )
  tab2 <- list(
    value = "Scatter + Fit",
    variableXPlotBuilder = "x_num",
    variableYPlotBuilder = "y_num",
    variableColorPlotBuilder = "grp",
    colorByGroup = "grouping",
    addDataPoint = TRUE,
    sizeByVariable = TRUE,
    sizeVariablePlotBuilder = "sz",
    addCurveFitPlotBuilder = TRUE,
    curvaFitMethod = "loess",
    seCurveFit = TRUE,
    addStatEllipse = TRUE,
    ellipseType = "t",
    addReferenceLinePlotBuilder = TRUE,
    xReferenceLine = "10",
    yReferenceLine = "33",
    addIdentityLinePlotBuilder = TRUE,
    colorsAll = "colorblind"
  )
  tab3 <- list(
    value = "Box + Violin + CI",
    variableXPlotBuilder = "cat_x",
    variableYPlotBuilder = "y_num",
    variableColorPlotBuilder = "grp",
    colorByGroup = "grouping",
    addBoxplot = TRUE,
    outlierBoxplotPlotBuilder = TRUE,
    addViolin = TRUE,
    drawQuantilesViolinPlotBuilder = "0.25, 0.5, 0.75",
    addMeanDot = TRUE,
    addMeanLine = TRUE,
    addMeanValue = TRUE,
    addCI95ErrorBar = TRUE,
    pairwiseComparisons = list(list(group1 = "T3", group2 = "T1", pAdj = "p = .012")),
    annotationPlotBuilder = list(list(annotationText = "Note", annotationX = 2, annotationY = 40)),
    annotationLineList = list(list(xAnnotation = 1, xendAnnotation = 3, yAnnotation = 38, yendAnnotation = 38, textAnnotationline = "*")),
    xAxisLabelRenamer = list(list(originalXLabel = "T3", newXLabel = "Time 3")),
    colorsAll = "colorblind"
  )
  tab4_rm <- list(
    value = "RM Design",
    isRM = "RM",
    repeatedMeasuresFactors = list(list(name = "Session", levels = list("Pre", "Post"))),
    repeatedMeasuresCells = c("rm_t1", "rm_t2"),
    betweenSubjectFactors = c("grp"),
    xVarRM = "Session",
    groupVarRM = "grp",
    colorByGroup = "grouping",
    addDataPoint = TRUE,
    connectRMPlotBuilder = TRUE,
    addMeanLine = TRUE,
    addCI95ErrorBar = TRUE
  )
  tab5_cat_uni <- list(
    value = "Cat Stacked",
    variableXPlotBuilder = "cat_x",
    variableColorPlotBuilder = "grp",
    colorByGroup = "grouping",
    addBarStack = TRUE,
    propMode = "relative"
  )
  tab6_facet <- list(
    value = "Facet Split",
    variableXPlotBuilder = "dt",
    variableYPlotBuilder = "y_num",
    columnsvariableSplitPlotBuilder = "facet1",
    addDataPoint = TRUE,
    addMeanLine = TRUE,
    scales = "free_y"
  )

  # 1. Cold run with 2 tabs + Combined Plot Grid
  opts_a <- list(
    PlotBuilderTab = list(tab1, tab2),
    fullRowSpecifications = list(list(plotIDsFullRow = "Hist + Dens, Scatter + Fit", labelsFullRow = "A, B")),
    getCommonLegend = TRUE
  )
  ra <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::jaspPlotBuilder, ds, opts_a, cache = cas, cas_threshold_ms = 0)
  jaspNg::expect_valid_document(ra$document)
  expect_true("plot_builder_grid" %in% .doc_node_ids(ra$document))
  expect_equal(length(.collect_doc_plots(ra$document)), 3L) # 2 tabs + combined grid

  # 2. CRITICAL CAS TEST A: Editing Tab 2 ONLY must hit 100% CAS on Tab 1!
  tab2_mod <- tab2; tab2_mod$curvaFitMethod <- "lm"
  opts_b <- list(PlotBuilderTab = list(tab1, tab2_mod))
  rb <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::jaspPlotBuilder, ds, opts_b, cache = cas, cas_threshold_ms = 0)
  expect_gte(rb$stats$hits, 1L)
  expect_gte(rb$stats$salsa_hits, 1L)

  # 3. CRITICAL CAS TEST B: Renaming Tab 1's unread UI title (`value`) must hit 100% CAS on BOTH tabs!
  tab1_renamed <- tab1; tab1_renamed$value <- "Renamed Tab One"
  opts_c <- list(PlotBuilderTab = list(tab1_renamed, tab2_mod))
  rc <- jaspNg::jasp_run_analysis(jaspDescriptivesNg::jaspPlotBuilder, ds, opts_c, cache = cas, cas_threshold_ms = 0)
  expect_equal(rc$stats$hits, 2L)
  expect_equal(rc$stats$misses_persisted, 0L)

  # 4. Run remaining rich tabs (Box+Violin+CI+brackets, RM design, Cat stacked, Temporal Facet split)
  r_rich <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::jaspPlotBuilder, ds,
    list(
      PlotBuilderTab = list(tab3, tab4_rm, tab5_cat_uni, tab6_facet),
      rowSpecifications = list(list(plotIDs = "Box + Violin + CI, RM Design", labelsColumn = "A, B"))
    )
  )
  jaspNg::expect_valid_document(r_rich$document)
  expect_equal(length(.collect_doc_plots(r_rich$document)), 5L) # 4 tabs + combined grid
})

# ── Cross-Analysis D11 `_end` Safety + Strict Node Vega-Lite v6 Compile Gate ─

test_that("D11 _end token safety + strict Node Vega-Lite v6.5.0 & Vega v6.4.0 compilation across ALL 5 analyses", {
  td <- tempfile("jasp_d11_vl6_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  set.seed(505)
  n <- 32L
  df <- data.frame(
    `Score (A+B)`   = stats::rnorm(n, 15, 3),
    `Measure / 2`   = stats::rnorm(n, 7, 1.5),
    `Arm #1`        = factor(rep(c("High", "Low"), each = n / 2L), levels = c("High", "Low")),
    `Sub-Arm`       = factor(rep(c("West", "East"), times = n / 2L), levels = c("West", "East")),
    `Bin Flag`      = factor(rep(c("0", "1"), length.out = n), levels = c("0", "1")),
    `Obs ID`        = rep(sprintf("ID_%02d", seq_len(n / 2L)), times = 2L),
    `Time Stamp`    = seq.Date(as.Date("2024-06-01"), by = "day", length.out = n),
    check.names     = FALSE,
    stringsAsFactors = FALSE
  )
  enc <- jaspNg::jasp_make_encoded_dataset(df, td)
  tok <- enc$display_to_token

  all_specs <- list()
  add_specs <- function(prefix, doc) {
    for (p in .collect_doc_plots(doc)) {
      all_specs[[length(all_specs) + 1L]] <<- list(
        name = paste0(prefix, "::", p$id),
        spec = p$spec
      )
    }
  }

  # 1. Descriptives
  r_desc <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::Descriptives, enc$dataset,
    list(
      variables = list(types = list("scale", "scale", "nominal"),
                       value = list(tok[["Score (A+B)"]], tok[["Measure / 2"]], tok[["Bin Flag"]])),
      splitBy = list(types = "nominal", value = tok[["Arm #1"]]),
      distributionPlots = TRUE, distributionAndCorrelationPlotDensity = TRUE,
      qqPlot = TRUE, qqPlotCi = TRUE,
      boxPlot = TRUE, boxPlotViolin = TRUE, boxPlotJitter = TRUE,
      scatterPlot = TRUE, densityPlot = TRUE, dotPlot = TRUE,
      intervalPlot = TRUE, pieChart = TRUE, paretoPlot = TRUE
    )
  )
  jaspNg::expect_valid_document(r_desc$document)
  jaspNg::expect_no_leaked_tokens(r_desc$document, check_ids = TRUE)
  add_specs("Descriptives", r_desc$document)

  # 2. raincloudPlots (vertical + horizontal + covariate + secondary + ID lines)
  r_rc1 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, enc$dataset,
    list(
      dependentVariables = list(types = list("scale"), value = list(tok[["Score (A+B)"]])),
      primaryFactor      = list(types = "nominal", value = tok[["Arm #1"]]),
      secondaryFactor    = list(types = "nominal", value = tok[["Sub-Arm"]]),
      observationId      = list(types = "nominal", value = tok[["Obs ID"]]),
      mean = TRUE, meanLines = TRUE, meanInterval = TRUE, table = TRUE, showLegend = TRUE
    )
  )
  jaspNg::expect_valid_document(r_rc1$document)
  jaspNg::expect_no_leaked_tokens(r_rc1$document, check_ids = TRUE)
  add_specs("raincloudPlots_vert", r_rc1$document)

  r_rc2 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, enc$dataset,
    list(
      dependentVariables = list(types = list("scale"), value = list(tok[["Score (A+B)"]])),
      primaryFactor      = list(types = "nominal", value = tok[["Bin Flag"]]),
      covariate          = list(types = "scale", value = tok[["Measure / 2"]]),
      horizontal = TRUE, showLegend = TRUE
    )
  )
  jaspNg::expect_valid_document(r_rc2$document)
  jaspNg::expect_no_leaked_tokens(r_rc2$document, check_ids = TRUE)
  add_specs("raincloudPlots_horiz_cov", r_rc2$document)

  # 3. DescriptivesTimeSeries (ts_plot density + histogram + lag plot + ACF + PACF)
  r_ts1 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::DescriptivesTimeSeries, enc$dataset,
    list(
      dependent = list(types = "scale", value = tok[["Score (A+B)"]]),
      time      = list(types = "nominal", value = tok[["Time Stamp"]]),
      timeSeriesPlot = TRUE, timeSeriesPlotDistribution = "density",
      lagPlot = TRUE, lagPlotLag = 1L, lagPlotRegressionLine = TRUE, lagPlotRegressionType = "smooth",
      acf = TRUE, acfZeroLag = TRUE, acfCiType = "movingAverage",
      pacf = TRUE
    )
  )
  jaspNg::expect_valid_document(r_ts1$document)
  jaspNg::expect_no_leaked_tokens(r_ts1$document, check_ids = TRUE)
  add_specs("DescriptivesTimeSeries", r_ts1$document)

  # 4. flexplot (univar + categorical + 2-pred paneled with ghost lines)
  r_fp1 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::flexplot, enc$dataset,
    list(
      dependent   = list(types = "scale", value = tok[["Score (A+B)"]]),
      variables   = list(types = list("scale", "nominal"), value = list(tok[["Measure / 2"]], tok[["Arm #1"]])),
      paneledVars = list(types = list("nominal"), value = list(tok[["Sub-Arm"]])),
      confidence = TRUE, type = "Loess", ghost = TRUE
    )
  )
  jaspNg::expect_valid_document(r_fp1$document)
  jaspNg::expect_no_leaked_tokens(r_fp1$document, check_ids = TRUE)
  add_specs("flexplot_panel", r_fp1$document)

  r_fp2 <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::flexplot, enc$dataset,
    list(
      dependent = list(types = "scale", value = tok[["Score (A+B)"]]),
      variables = list(types = list("nominal"), value = list(tok[["Bin Flag"]])),
      intervals = "Standard errors"
    )
  )
  jaspNg::expect_valid_document(r_fp2$document)
  jaspNg::expect_no_leaked_tokens(r_fp2$document, check_ids = TRUE)
  add_specs("flexplot_cat", r_fp2$document)

  # 5. jaspPlotBuilder (univar hist+dens, scatter+fit+ellipse, box+violin+CI+brackets, RM, combined grid)
  r_pb <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::jaspPlotBuilder, enc$dataset,
    list(
      PlotBuilderTab = list(
        list(
          value = "Dist Tab",
          variableXPlotBuilder = list(types = "scale", value = tok[["Score (A+B)"]]),
          variableColorPlotBuilder = list(types = "nominal", value = tok[["Arm #1"]]),
          colorByGroup = "grouping",
          addHistogram = TRUE, addDensity = TRUE
        ),
        list(
          value = "Scatter Tab",
          variableXPlotBuilder = list(types = "scale", value = tok[["Measure / 2"]]),
          variableYPlotBuilder = list(types = "scale", value = tok[["Score (A+B)"]]),
          variableColorPlotBuilder = list(types = "nominal", value = tok[["Arm #1"]]),
          colorByGroup = "grouping",
          addDataPoint = TRUE, addCurveFitPlotBuilder = TRUE, curvaFitMethod = "loess",
          addStatEllipse = TRUE, addReferenceLinePlotBuilder = TRUE, xReferenceLine = "7",
          addIdentityLinePlotBuilder = TRUE
        ),
        list(
          value = "Group Tab",
          variableXPlotBuilder = list(types = "nominal", value = tok[["Bin Flag"]]),
          variableYPlotBuilder = list(types = "scale", value = tok[["Score (A+B)"]]),
          variableColorPlotBuilder = list(types = "nominal", value = tok[["Arm #1"]]),
          colorByGroup = "grouping",
          addBoxplot = TRUE, addViolin = TRUE, addMeanDot = TRUE, addCI95ErrorBar = TRUE,
          addMeanValue = TRUE,
          pairwiseComparisons = list(list(group1 = "0", group2 = "1", pAdj = "p = .04")),
          annotationPlotBuilder = list(list(annotationText = "Hi", annotationX = 1.5, annotationY = 22))
        ),
        list(
          value = "Facet Tab",
          variableXPlotBuilder = list(types = "nominal", value = tok[["Time Stamp"]]),
          variableYPlotBuilder = list(types = "scale", value = tok[["Score (A+B)"]]),
          columnsvariableSplitPlotBuilder = list(types = "nominal", value = tok[["Sub-Arm"]]),
          addDataPoint = TRUE, addMeanLine = TRUE
        ),
        list(
          value = "RM Tab",
          isRM = "RM",
          repeatedMeasuresFactors = list(list(name = "Cond", levels = list("C1", "C2"))),
          repeatedMeasuresCells = list(types = list("scale", "scale"), value = list(tok[["Score (A+B)"]], tok[["Measure / 2"]])),
          betweenSubjectFactors = list(types = list("nominal"), value = list(tok[["Arm #1"]])),
          xVarRM = "Cond", groupVarRM = tok[["Arm #1"]], colorByGroup = "grouping",
          addDataPoint = TRUE, connectRMPlotBuilder = TRUE, addMeanLine = TRUE
        )
      ),
      fullRowSpecifications = list(list(plotIDsFullRow = "Dist Tab, Scatter Tab", labelsFullRow = "A, B")),
      getCommonLegend = TRUE
    )
  )
  jaspNg::expect_valid_document(r_pb$document)
  jaspNg::expect_no_leaked_tokens(r_pb$document, check_ids = TRUE)
  add_specs("jaspPlotBuilder", r_pb$document)

  expect_gte(length(all_specs), 25L)

  # Strict Node Vega-Lite v6.5.0 + Vega v6.4.0 compilation check: 0 errors, 0 warnings!
  vl_res <- .compile_vl6_specs_node(all_specs)
  expect_true(grepl("^6\\.", as.character(vl_res$vlVersion)))
  expect_true(grepl("^6\\.", as.character(vl_res$vegaVersion)))
  expect_equal(length(vl_res$errs), 0L, info = paste(unlist(vl_res$errs), collapse = "\n"))
  expect_equal(length(vl_res$warns), 0L, info = paste(unlist(vl_res$warns), collapse = "\n"))
  expect_equal(as.integer(vl_res$checked), length(all_specs))
})

test_that("Exhaustive VL6 branch coverage across debug.csv, flipped Plot Builder, ribbons, grid wrap, 0-factor raincloud, and extreme-scale TS", {
  td <- tempfile("jasp_vl6_full_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  dbg <- utils::read.csv(testthat::test_path("fixtures/debug.csv"), stringsAsFactors = FALSE)
  dbg$facGender <- factor(dbg$facGender, levels = c("m", "f"))
  dbg$facFive   <- factor(dbg$facFive)
  dbg$contBinom_f <- factor(dbg$contBinom, levels = c("1", "0"))
  dbg$xbig <- dbg$contNormal * 1e100
  ds <- jaspNg::jasp_dataset_from_df(dbg, file.path(td, "debug_ext.arrow"))

  extra_specs <- list()
  collect <- function(tag, res) {
    jaspNg::expect_valid_document(res$document)
    for (p in .collect_doc_plots(res$document)) {
      extra_specs[[length(extra_specs) + 1L]] <<- list(name = paste0(tag, "::", p$id), spec = p$spec)
    }
  }

  # Raincloud: 0-factor Total, colorAnyway=FALSE, outline=none/black, cat covariate
  collect("rc_total", jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, ds,
    list(dependentVariables = c("contNormal"), colorAnyway = FALSE, vioOutline = "none", boxOutline = "black", table = TRUE)
  ))
  collect("rc_cat_cov", jaspNg::jasp_test_run(
    jaspDescriptivesNg::raincloudPlots, ds,
    list(dependentVariables = c("contNormal"), primaryFactor = "facGender", covariate = "facFive",
         showBox = TRUE, mean = TRUE, meanInterval = TRUE, meanIntervalOption = "sd", horizontal = TRUE)
  ))
  rc_cov_spec <- extra_specs[[length(extra_specs)]]$spec
  rc_cov_marks <- vapply(rc_cov_spec$layer, function(ly) if (is.list(ly$mark)) ly$mark$type else as.character(ly$mark), character(1L))
  expect_true("rect" %in% rc_cov_marks)

  # Time Series: histogram marginal, linear lag, whiteNoise ACF, extreme-scale 1e100
  r_ts_big <- jaspNg::jasp_test_run(
    jaspDescriptivesNg::DescriptivesTimeSeries, ds,
    list(
      dependent = "xbig",
      timeSeriesPlot = TRUE, timeSeriesPlotType = "line", timeSeriesPlotDistribution = "histogram",
      lagPlot = TRUE, lagPlotLag = 2L, lagPlotRegressionLine = TRUE, lagPlotRegressionType = "linear", lagPlotRegressionCi = FALSE,
      acf = TRUE, acfZeroLag = FALSE, acfCiType = "whiteNoise",
      pacf = TRUE
    )
  )
  collect("ts_extreme", r_ts_big)
  ts_rows <- stats::setNames(r_ts_big$table("ts_descriptives")$rows, vapply(r_ts_big$table("ts_descriptives")$rows, function(r) r$stat, character(1L)))
  expect_true(is.finite(ts_rows[["Mean"]]$val) && is.finite(ts_rows[["Std. Deviation"]]$val))
  expect_true(is.finite(ts_rows[["Lag 1 Autocorrelation"]]$val))

  # Flexplot: univar num, univar cat, 2-cont binned, 2-cat, 2x2 paneled
  collect("fp_unum", jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list(dependent = "contNormal")))
  collect("fp_ucat", jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list(dependent = "facFive")))
  collect("fp_2num", jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list(dependent = "contNormal", variables = c("contGamma", "contExpon"), type = "Quadratic", confidence = TRUE)))
  collect("fp_2cat", jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list(dependent = "contNormal", variables = c("facGender", "contBinom_f"), intervals = "Standard deviations")))
  collect("fp_2x2",  jaspNg::jasp_test_run(jaspDescriptivesNg::flexplot, ds, list(dependent = "contNormal", variables = c("contGamma"), paneledVars = c("facGender", "contBinom_f"), ghost = TRUE, bw = TRUE)))

  # Plot Builder: flipped boxplot+violin+ribbons+errorbars, Y-only scaled density, cat count geoms, grid wrap, continuous color, 2-section combined grid
  collect("pb_branches", jaspNg::jasp_test_run(
    jaspDescriptivesNg::jaspPlotBuilder, ds,
    list(
      PlotBuilderTab = list(
        list(
          value = "Flipped Box",
          variableXPlotBuilder = "facGender",
          variableYPlotBuilder = "contNormal",
          variableColorPlotBuilder = "contBinom_f",
          colorByGroup = "grouping",
          flipPlot = TRUE,
          addBoxplot = TRUE, addViolin = TRUE,
          addMeanBar = TRUE, addMedianDot = TRUE, addMedianDash = TRUE,
          addSDErrorBar = TRUE, addSEMErrorBar = TRUE, addRangeErrorBar = TRUE,
          addCi95Ribbon = TRUE, addSemRibbon = TRUE,
          enableSort = TRUE, sortXLabelsOrder = "Decreasing"
        ),
        list(
          value = "Y Only Dens",
          variableYPlotBuilder = "contNormal",
          addHistogram = TRUE, addDensity = TRUE, densityOverlayMode = "scaled", flipPlot = TRUE
        ),
        list(
          value = "Cat Geoms",
          variableXPlotBuilder = "facFive",
          addCountBar = TRUE, addCountDot = TRUE, addCountLine = TRUE, addCountDash = TRUE, addCountValue = TRUE
        ),
        list(
          value = "Grid Wrap Cont Color",
          variableXPlotBuilder = "contGamma",
          variableYPlotBuilder = "contNormal",
          variableColorPlotBuilder = "contExpon",
          gridVariablePlotBuilder = "facGender",
          ncolFacetWrap = 2L, scalesFacetWrap = "free",
          colorByGroup = "grouping", colorsAll = "colors_continuous_viridis",
          addDataPoint = TRUE, emptyCircles = TRUE,
          shapebyVariable = TRUE, pointShapeVariable = "contBinom_f",
          addCurveFitPlotBuilder = TRUE, curvaFitMethod = "lm", seCurveFit = TRUE,
          addStatEllipse = TRUE, ellipseType = "norm",
          addSumLine = TRUE
        )
      ),
      rowSpecifications = list(list(plotIDs = "Flipped Box, Y Only Dens", labelsColumn = "A, B")),
      fullRowSpecifications = list(list(plotIDsFullRow = "Cat Geoms, Grid Wrap Cont Color", labelsFullRow = "C, D"))
    )
  ))

  expect_gte(length(extra_specs), 14L)
  vl_res <- .compile_vl6_specs_node(extra_specs)
  expect_true(grepl("^6\\.", as.character(vl_res$vlVersion)))
  expect_true(grepl("^6\\.", as.character(vl_res$vegaVersion)))
  expect_equal(length(vl_res$errs), 0L, info = paste(unlist(vl_res$errs), collapse = "\n"))
  expect_equal(length(vl_res$warns), 0L, info = paste(unlist(vl_res$warns), collapse = "\n"))
  expect_equal(as.integer(vl_res$checked), length(extra_specs))
})
