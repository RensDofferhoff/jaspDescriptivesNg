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
    c("Mode", "mode", 1e-5),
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
  jaspNg::expect_no_leaked_tokens(r1$document)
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
