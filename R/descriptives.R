# Main `Descriptives` analysis (`jaspDescriptivesNg`) — R NG SDK.
# Wired 1:1 to upstream `Descriptives.qml` with full Classic numerical parity.

DescriptivesOptions <- jaspNg::jasp_options(
  variables                                           = jaspNg::opt_vars(default = character(0)),
  split_by                                            = jaspNg::opt_var(default = NULL, min_levels = 2L, max_levels = 256L),
  descriptives_table_transposed                       = jaspNg::opt_bool(default = FALSE),
  frequency_tables                                    = jaspNg::opt_bool(default = FALSE),
  frequency_tables_maximum_distinct_values            = jaspNg::opt_int(default = 10L, min = 1L),
  stem_and_leaf                                       = jaspNg::opt_bool(default = FALSE),
  stem_and_leaf_scale                                 = jaspNg::opt_number(default = 1.0, min = 0.01),
  # Association matrices
  correlation                                         = jaspNg::opt_bool(default = FALSE),
  covariance                                          = jaspNg::opt_bool(default = FALSE),
  association_matrix_use                              = jaspNg::opt_enum(c("everything", "pairwise.complete.obs", "complete.obs"), default = "everything"),
  # Statistics: sample size & central tendency
  valid                                               = jaspNg::opt_bool(default = TRUE),
  missing                                             = jaspNg::opt_bool(default = TRUE),
  mean_arithmetic                                     = jaspNg::opt_bool(default = TRUE),
  mean_geometric                                      = jaspNg::opt_bool(default = FALSE),
  mean_harmonic                                       = jaspNg::opt_bool(default = FALSE),
  median                                              = jaspNg::opt_bool(default = FALSE),
  mode                                                = jaspNg::opt_bool(default = FALSE),
  sum                                                 = jaspNg::opt_bool(default = FALSE),
  # Dispersion
  sd                                                  = jaspNg::opt_bool(default = TRUE),
  variance                                            = jaspNg::opt_bool(default = FALSE),
  se_mean                                             = jaspNg::opt_bool(default = FALSE),
  coefficient_of_variation                            = jaspNg::opt_bool(default = FALSE),
  mad                                                 = jaspNg::opt_bool(default = FALSE),
  mad_robust                                          = jaspNg::opt_bool(default = FALSE),
  iqr                                                 = jaspNg::opt_bool(default = FALSE),
  range                                               = jaspNg::opt_bool(default = FALSE),
  minimum                                             = jaspNg::opt_bool(default = TRUE),
  maximum                                             = jaspNg::opt_bool(default = TRUE),
  # Distribution & normality
  skewness                                            = jaspNg::opt_bool(default = FALSE),
  kurtosis                                            = jaspNg::opt_bool(default = FALSE),
  shapiro_wilk_test                                   = jaspNg::opt_bool(default = FALSE),
  # Confidence intervals
  mean_ci                                             = jaspNg::opt_bool(default = FALSE),
  mean_ci_level                                       = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  mean_ci_method                                      = jaspNg::opt_enum(c("oneSampleTTest", "normalModel", "bootstrap"), default = "oneSampleTTest"),
  sd_ci                                               = jaspNg::opt_bool(default = FALSE),
  sd_ci_level                                         = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  sd_ci_method                                        = jaspNg::opt_enum(c("chiSquaredModel", "bootstrap"), default = "chiSquaredModel"),
  variance_ci                                         = jaspNg::opt_bool(default = FALSE),
  variance_ci_level                                   = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  variance_ci_method                                  = jaspNg::opt_enum(c("chiSquaredModel", "bootstrap"), default = "chiSquaredModel"),
  ci_bootstrap_samples                                = jaspNg::opt_int(default = 1000L, min = 100L),
  # Percentiles / quantiles
  quartiles                                           = jaspNg::opt_bool(default = FALSE),
  quantiles_for_equal_groups                          = jaspNg::opt_bool(default = FALSE),
  quantiles_for_equal_groups_number                   = jaspNg::opt_int(default = 4L, min = 2L),
  percentiles                                         = jaspNg::opt_bool(default = FALSE),
  percentile_values                                   = jaspNg::opt_list(default = list()),
  quantiles_type                                      = jaspNg::opt_enum(as.character(1:9), default = "7"),
  statistics_values_are_group_midpoints               = jaspNg::opt_bool(default = FALSE),
  # Plots (Basic + Customizable)
  distribution_plots                                  = jaspNg::opt_bool(default = FALSE),
  distribution_and_correlation_plot_density           = jaspNg::opt_bool(default = FALSE),
  distribution_and_correlation_plot_rug_marks         = jaspNg::opt_bool(default = FALSE),
  distribution_and_correlation_plot_histogram_bin_width_type = jaspNg::opt_enum(c("sturges", "scott", "doane", "fd", "manual"), default = "sturges"),
  distribution_and_correlation_plot_histogram_manual_number_of_bins = jaspNg::opt_number(default = 30.0, min = 2.0),
  correlation_plots                                   = jaspNg::opt_bool(default = FALSE),
  qq_plot                                             = jaspNg::opt_bool(default = FALSE),
  qq_plot_ci                                          = jaspNg::opt_bool(default = FALSE),
  qq_plot_ci_level                                    = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  interval_plot                                       = jaspNg::opt_bool(default = FALSE),
  dot_plot                                            = jaspNg::opt_bool(default = FALSE),
  pie_chart                                           = jaspNg::opt_bool(default = FALSE),
  pareto_plot                                         = jaspNg::opt_bool(default = FALSE),
  pareto_add_count_variable                           = jaspNg::opt_var(default = NULL),
  pareto_plot_rule                                    = jaspNg::opt_bool(default = FALSE),
  pareto_plot_rule_ci                                 = jaspNg::opt_number(default = 0.8, min = 0.01, max = 99.99),
  pareto_plot_tilt_x_axis_labels                      = jaspNg::opt_bool(default = FALSE),
  pareto_shift_accumulation_line                      = jaspNg::opt_bool(default = FALSE),
  box_plot                                            = jaspNg::opt_bool(default = FALSE),
  box_plot_box_plot                                   = jaspNg::opt_bool(default = TRUE),
  box_plot_violin                                     = jaspNg::opt_bool(default = FALSE),
  box_plot_jitter                                     = jaspNg::opt_bool(default = FALSE),
  box_plot_outlier_label                              = jaspNg::opt_bool(default = FALSE),
  box_plot_colour_palette                             = jaspNg::opt_bool(default = FALSE),
  scatter_plot                                        = jaspNg::opt_bool(default = FALSE),
  scatter_plot_graph_type_above                       = jaspNg::opt_enum(c("density", "histogram", "none"), default = "density"),
  scatter_plot_graph_type_right                       = jaspNg::opt_enum(c("density", "histogram", "none"), default = "density"),
  scatter_plot_legend                                 = jaspNg::opt_bool(default = TRUE),
  scatter_plot_regression_line                        = jaspNg::opt_bool(default = TRUE),
  scatter_plot_regression_line_ci                     = jaspNg::opt_bool(default = TRUE),
  scatter_plot_regression_line_ci_level               = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  scatter_plot_regression_line_type                   = jaspNg::opt_enum(c("linear", "smooth"), default = "linear"),
  density_plot                                        = jaspNg::opt_bool(default = FALSE),
  density_plot_separate                               = jaspNg::opt_var(default = NULL),
  density_plot_transparency                           = jaspNg::opt_number(default = 20.0, min = 0.0, max = 100.0),
  density_plot_type                                   = jaspNg::opt_enum(c("density", "histogram"), default = "density"),
  density_plot_categorical_type                       = jaspNg::opt_enum(c("count", "prop", "condProp"), default = "count"),
  custom_histogram_position                           = jaspNg::opt_enum(c("stack", "dodge", "identity"), default = "stack"),
  heatmap_plot                                        = jaspNg::opt_bool(default = FALSE),
  heatmap_horizontal_axis                             = jaspNg::opt_var(default = NULL, min_levels = 2L),
  heatmap_vertical_axis                               = jaspNg::opt_var(default = NULL, min_levels = 2L),
  heatmap_legend                                      = jaspNg::opt_bool(default = FALSE),
  heatmap_display_value                               = jaspNg::opt_bool(default = FALSE),
  heatmap_display_value_relative_text_size            = jaspNg::opt_number(default = 1.0, min = 0.1),
  heatmap_tile_width_height_ratio                     = jaspNg::opt_number(default = 1.0, min = 0.1),
  heatmap_statistic_continuous                        = jaspNg::opt_enum(c("mean", "median", "identity", "length"), default = "mean"),
  heatmap_statistic_discrete                          = jaspNg::opt_enum(c("mode", "identity", "length"), default = "mode"),
  likert_plot                                         = jaspNg::opt_bool(default = FALSE),
  likert_plot_adjustable_font_size                    = jaspNg::opt_enum(c("normal", "small", "medium", "large"), default = "normal"),
  likert_plot_assume_variables_same_level             = jaspNg::opt_bool(default = FALSE),
  color_palette                                       = jaspNg::opt_enum(c("colorblind", "colorblindAlt", "viridis", "ggplot2", "gray"), default = "colorblind")
)

.is_col_numeric <- function(vec) {
  (is.numeric(vec) || is.integer(vec)) && !is.factor(vec)
}

#' Parse `graphics::stem()` output into structured `(rows, footnote)` for a 3-col JASP table.
.parse_stem_and_leaf <- function(x, scale = 1.0) {
  lines <- utils::capture.output(graphics::stem(x, scale = scale))
  fn_txt <- NULL
  rows <- list()
  for (ln in lines) {
    if (grepl("decimal point", ln, ignore.case = TRUE)) {
      fn_txt <- trimws(ln)
    } else if (grepl("\\|", ln)) {
      parts <- strsplit(ln, "\\|", fixed = FALSE)[[1L]]
      st <- trimws(parts[1L])
      lf <- if (length(parts) >= 2L) trimws(paste(parts[-1L], collapse = "|")) else ""
      rows[[length(rows) + 1L]] <- list(stem = st, sep = "|", leaf = lf)
    }
  }
  list(rows = rows, footnote = fn_txt)
}

#' Descriptive Statistics analysis (`jaspDescriptivesNg`).
#' @export
Descriptives <- jaspNg::jasp_analysis(
  "Descriptives",
  options = DescriptivesOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  if (length(opts$variables) == 0L) {
    report$callout(
      id = "hint",
      content = "Assign one or more variables to compute Descriptive Statistics.",
      level = "info",
      title = "Descriptive Statistics"
    )
    return(report)
  }

  has_split <- !is.null(opts$split_by) && nzchar(opts$split_by)
  cols_needed <- unique(c(
    opts$variables,
    if (has_split) opts$split_by,
    if (!is.null(opts$density_plot_separate) && nzchar(opts$density_plot_separate)) opts$density_plot_separate,
    if (!is.null(opts$pareto_add_count_variable) && nzchar(opts$pareto_add_count_variable)) opts$pareto_add_count_variable,
    if (!is.null(opts$heatmap_horizontal_axis) && nzchar(opts$heatmap_horizontal_axis)) opts$heatmap_horizontal_axis,
    if (!is.null(opts$heatmap_vertical_axis) && nzchar(opts$heatmap_vertical_axis)) opts$heatmap_vertical_axis
  ))
  df <- data$select(cols_needed)$to_data_frame(include_row_id = TRUE)
  rids <- as.integer(df[["__row_id"]])

  split_raw <- if (has_split) df[[opts$split_by]] else NULL
  split_col <- if (has_split) as.character(split_raw) else NULL
  split_lvls <- if (has_split) jaspNg::jasp_factor_levels(split_raw) else NULL
  split_lbl <- if (has_split) data$display_name(opts$split_by) else ""
  n_split_excluded <- if (has_split) sum(is.na(split_col) | !nzchar(split_col)) else 0L

  qtype <- as.integer(opts$quantiles_type)
  pct_vals <- if (isTRUE(opts$percentiles) && length(opts$percentile_values) > 0L) {
    pv <- suppressWarnings(as.numeric(unlist(opts$percentile_values, use.names = FALSE)))
    sort(unique(pv[is.finite(pv) & pv >= 0 & pv <= 100]))
  } else {
    numeric(0)
  }
  eq_probs <- if (isTRUE(opts$quantiles_for_equal_groups) && opts$quantiles_for_equal_groups_number >= 2L) {
    seq_len(opts$quantiles_for_equal_groups_number - 1L) / opts$quantiles_for_equal_groups_number
  } else {
    numeric(0)
  }
  want_any_q <- isTRUE(opts$median) || isTRUE(opts$quartiles) || length(eq_probs) > 0L || length(pct_vals) > 0L

  m_ci_lvl <- .norm_ci_d(opts$mean_ci_level)
  s_ci_lvl <- .norm_ci_d(opts$sd_ci_level)
  v_ci_lvl <- .norm_ci_d(opts$variance_ci_level)

  # Build stat spec definitions (shared between transposed and non-transposed layouts)
  stat_defs <- list()
  add_stat_def <- function(key, label, type = "number", overtitle = NULL) {
    stat_defs[[length(stat_defs) + 1L]] <<- list(key = key, label = label, type = type, overtitle = overtitle)
  }
  if (isTRUE(opts$valid))                    add_stat_def("valid", "Valid", "int")
  if (isTRUE(opts$missing))                  add_stat_def("missing", "Missing", "int")
  if (isTRUE(opts$mode))                     add_stat_def("mode", "Mode", "number")
  if (isTRUE(opts$median))                   add_stat_def("median", "Median", "number")
  if (isTRUE(opts$mean_arithmetic))          add_stat_def("mean", "Mean", "number")
  if (isTRUE(opts$se_mean))                  add_stat_def("se_mean", "Std. Error of Mean", "number")
  if (isTRUE(opts$mean_ci)) {
    ot <- sprintf("%g%% CI Mean", round(m_ci_lvl * 100, 2))
    add_stat_def("mean_ci_lo", "Lower", "number", ot)
    add_stat_def("mean_ci_hi", "Upper", "number", ot)
  }
  if (isTRUE(opts$mean_geometric))           add_stat_def("mean_geo", "Mean (geometric)", "number")
  if (isTRUE(opts$mean_harmonic))            add_stat_def("mean_harm", "Mean (harmonic)", "number")
  if (isTRUE(opts$sd))                       add_stat_def("sd", "Std. Deviation", "number")
  if (isTRUE(opts$sd_ci)) {
    ot <- sprintf("%g%% CI Std. Dev.", round(s_ci_lvl * 100, 2))
    add_stat_def("sd_ci_lo", "Lower", "number", ot)
    add_stat_def("sd_ci_hi", "Upper", "number", ot)
  }
  if (isTRUE(opts$coefficient_of_variation)) add_stat_def("cv", "Coefficient of variation", "number")
  if (isTRUE(opts$mad))                      add_stat_def("mad", "MAD", "number")
  if (isTRUE(opts$mad_robust))               add_stat_def("mad_robust", "MAD robust", "number")
  if (isTRUE(opts$iqr))                      add_stat_def("iqr", "IQR", "number")
  if (isTRUE(opts$variance))                 add_stat_def("variance", "Variance", "number")
  if (isTRUE(opts$variance_ci)) {
    ot <- sprintf("%g%% CI Variance", round(v_ci_lvl * 100, 2))
    add_stat_def("var_ci_lo", "Lower", "number", ot)
    add_stat_def("var_ci_hi", "Upper", "number", ot)
  }
  if (isTRUE(opts$skewness)) {
    add_stat_def("skewness", "Skewness", "number")
    add_stat_def("se_skewness", "Std. Error of Skewness", "number")
  }
  if (isTRUE(opts$kurtosis)) {
    add_stat_def("kurtosis", "Kurtosis", "number")
    add_stat_def("se_kurtosis", "Std. Error of Kurtosis", "number")
  }
  if (isTRUE(opts$shapiro_wilk_test)) {
    add_stat_def("shapiro_w", "Shapiro-Wilk", "number")
    add_stat_def("shapiro_p", "P-value of Shapiro-Wilk", "pvalue")
  }
  if (isTRUE(opts$range))                    add_stat_def("range", "Range", "number")
  if (isTRUE(opts$minimum))                  add_stat_def("min", "Minimum", "number")
  if (isTRUE(opts$maximum))                  add_stat_def("max", "Maximum", "number")
  if (isTRUE(opts$quartiles)) {
    add_stat_def("q25", "25th percentile", "number")
    add_stat_def("q50", "50th percentile", "number")
    add_stat_def("q75", "75th percentile", "number")
  }
  for (ep in eq_probs) {
    ek <- sprintf("eq_%g", round(ep * 100, 4))
    add_stat_def(ek, sprintf("%gth percentile", round(ep * 100, 2)), "number")
  }
  for (pv in pct_vals) {
    pk <- sprintf("pc%g", pv)
    add_stat_def(pk, sprintf("%gth percentile", pv), "number")
  }
  if (isTRUE(opts$sum))                      add_stat_def("sum", "Sum", "number")

  extract_stat_val <- function(st, key) {
    if (startsWith(key, "eq_")) {
      if (key %in% names(st$eq_q)) st$eq_q[[key]] else NA_real_
    } else if (startsWith(key, "pc")) {
      if (key %in% names(st$pct_q)) st$pct_q[[key]] else NA_real_
    } else {
      st[[key]]
    }
  }

  entries <- list()
  numeric_vars <- character(0)
  per_var <- list()

  any_empty_num <- FALSE
  any_mode_multi <- FALSE
  any_nonpos_geo <- FALSE
  any_nonpos_harm <- FALSE
  any_ordinal_qtype <- FALSE
  any_non_numeric <- FALSE

  want_mean_ci_num  <- isTRUE(opts$mean_ci) && !identical(opts$mean_ci_method, "bootstrap")
  want_mean_ci_boot <- isTRUE(opts$mean_ci) && identical(opts$mean_ci_method, "bootstrap")
  want_sd_ci_num    <- isTRUE(opts$sd_ci) && !identical(opts$sd_ci_method, "bootstrap")
  want_sd_ci_boot   <- isTRUE(opts$sd_ci) && identical(opts$sd_ci_method, "bootstrap")
  want_var_ci_num   <- isTRUE(opts$variance_ci) && !identical(opts$variance_ci_method, "bootstrap")
  want_var_ci_boot  <- isTRUE(opts$variance_ci) && identical(opts$variance_ci_method, "bootstrap")
  want_eq_grp       <- isTRUE(opts$quantiles_for_equal_groups)
  eq_grp_n_arg      <- if (want_eq_grp) opts$quantiles_for_equal_groups_number else NULL
  boot_n_arg        <- if (want_mean_ci_boot || want_sd_ci_boot || want_var_ci_boot) opts$ci_bootstrap_samples else NULL

  eval_var_desc <- function(raw_vec, is_num, is_ord, is_unstr, lvls_v) {
    if (isTRUE(is_unstr)) {
      n_tot <- length(raw_vec)
      n_mis <- sum(is.na(raw_vec))
      return(list(
        is_numeric = FALSE,
        valid      = as.integer(n_tot - n_mis),
        missing    = as.integer(n_mis)
      ))
    }
    st <- .compute_var_descriptives(
      raw_vec           = raw_vec,
      is_numeric_var    = is_num,
      is_ordered_var    = is_ord,
      factor_levels     = lvls_v,
      quantiles_type    = qtype,
      want_mode         = opts$mode,
      want_mean_ci      = is_num && want_mean_ci_num,
      mean_ci_level     = if (is_num && want_mean_ci_num) m_ci_lvl else NULL,
      mean_ci_method    = if (is_num && want_mean_ci_num) opts$mean_ci_method else NULL,
      want_sd_ci        = is_num && want_sd_ci_num,
      sd_ci_level       = if (is_num && want_sd_ci_num) s_ci_lvl else NULL,
      sd_ci_method      = if (is_num && want_sd_ci_num) opts$sd_ci_method else NULL,
      want_var_ci       = is_num && want_var_ci_num,
      var_ci_level      = if (is_num && want_var_ci_num) v_ci_lvl else NULL,
      var_ci_method     = if (is_num && want_var_ci_num) opts$variance_ci_method else NULL,
      want_shapiro      = is_num && isTRUE(opts$shapiro_wilk_test),
      want_eq_groups    = want_eq_grp,
      eq_groups_n       = eq_grp_n_arg,
      percentile_vals   = pct_vals,
      want_any_quantile = if (!is_num && isTRUE(is_ord)) want_any_q else NULL
    )
    if (is_num && (want_mean_ci_boot || want_sd_ci_boot || want_var_ci_boot)) {
      x_num <- suppressWarnings(as.numeric(raw_vec))
      x_fin <- x_num[is.finite(x_num)]
      if (want_mean_ci_boot) {
        mci <- .compute_mean_boot_ci_step(x_fin, m_ci_lvl, boot_n_arg)
        st$mean_ci_lo <- mci[1L]; st$mean_ci_hi <- mci[2L]
      }
      if (want_sd_ci_boot) {
        sci <- .compute_sd_boot_ci_step(x_fin, s_ci_lvl, boot_n_arg)
        st$sd_ci_lo <- sci[1L]; st$sd_ci_hi <- sci[2L]
      }
      if (want_var_ci_boot) {
        vci <- .compute_var_boot_ci_step(x_fin, v_ci_lvl, boot_n_arg)
        st$var_ci_lo <- vci[1L]; st$var_ci_hi <- vci[2L]
      }
    }
    st
  }

  for (vi in seq_along(opts$variables)) {
    jaspNg::jasp_check_cancelled()
    v <- opts$variables[vi]
    vlbl <- data$display_name(v)
    vslug <- jaspNg::jasp_slug_id(vlbl)
    col_raw <- df[[v]]
    col_meta <- tryCatch(data$column_meta(v), error = function(e) NULL)
    is_unstr <- if (!is.null(col_meta$measure)) {
      identical(col_meta$measure, "unstructured")
    } else {
      is.character(col_raw) && !is.factor(col_raw)
    }
    is_num <- !is_unstr && .is_col_numeric(col_raw)
    is_ord <- !is_unstr && is.ordered(col_raw)
    lvls_v <- if (!is_num && !is_unstr) jaspNg::jasp_factor_levels(col_raw) else NULL
    if (is_num) numeric_vars <- c(numeric_vars, v) else any_non_numeric <- TRUE
    per_var[[v]] <- list(
      idx = vi, slug = vslug, label = vlbl, raw = col_raw,
      is_num = is_num, is_ord = is_ord, is_unstr = is_unstr, levels = lvls_v
    )

    if (has_split) {
      for (lv in split_lvls) {
        idx <- !is.na(split_col) & split_col == lv
        st <- eval_var_desc(col_raw[idx], is_num, is_ord, is_unstr, lvls_v)
        if (isTRUE(st$empty_num)) any_empty_num <- TRUE
        if (isTRUE(st$mode_multi)) any_mode_multi <- TRUE
        if (isTRUE(opts$mean_geometric) && isTRUE(st$nonpos_geo)) any_nonpos_geo <- TRUE
        if (isTRUE(opts$mean_harmonic) && isTRUE(st$nonpos_harm)) any_nonpos_harm <- TRUE
        if (isTRUE(st$ordinal_qtype_fn)) any_ordinal_qtype <- TRUE
        entries[[length(entries) + 1L]] <- list(var_lbl = vlbl, lvl_lbl = lv, st = st)
      }
    } else {
      st <- eval_var_desc(col_raw, is_num, is_ord, is_unstr, lvls_v)
      if (isTRUE(st$empty_num)) any_empty_num <- TRUE
      if (isTRUE(st$mode_multi)) any_mode_multi <- TRUE
      if (isTRUE(opts$mean_geometric) && isTRUE(st$nonpos_geo)) any_nonpos_geo <- TRUE
      if (isTRUE(opts$mean_harmonic) && isTRUE(st$nonpos_harm)) any_nonpos_harm <- TRUE
      if (isTRUE(st$ordinal_qtype_fn)) any_ordinal_qtype <- TRUE
      entries[[length(entries) + 1L]] <- list(var_lbl = vlbl, lvl_lbl = "", st = st)
    }
  }

  # Main-table footnotes (matching Classic & Python NG)
  main_fns <- character(0)
  if (n_split_excluded > 0L) {
    main_fns <- c(main_fns, sprintf(
      "Excluded %d rows from the analysis that correspond to the missing values of the split-by variable %s.",
      n_split_excluded, split_lbl
    ))
  }
  if (any_empty_num && (isTRUE(opts$minimum) || isTRUE(opts$maximum))) {
    main_fns <- c(main_fns, "The minimum and maximum of an empty set are defined as \u221E and -\u221E respectively.")
  }
  if (any_mode_multi) {
    main_fns <- c(main_fns, "More than one mode exists, only the first is reported.")
  }
  if (any_nonpos_geo) {
    main_fns <- c(main_fns, "Geometric mean is only defined for strictly positive values.")
  }
  if (any_nonpos_harm) {
    main_fns <- c(main_fns, "Harmonic mean is only defined for strictly positive values.")
  }
  if (any_ordinal_qtype) {
    main_fns <- c(main_fns, "For ordinal variables, quantile type 3 was used because the selected type is not supported.")
  }
  main_fn_nodes <- .make_fn_d(main_fns)

  if (isTRUE(opts$descriptives_table_transposed)) {
    # Variables as rows, statistics as columns
    stat_cols <- list(jaspNg::jasp_col("var", "", "string", combine_above = has_split))
    if (has_split) {
      stat_cols <- c(stat_cols, list(jaspNg::jasp_col("level", split_lbl, "string")))
    }
    for (sd_item in stat_defs) {
      stat_cols[[length(stat_cols) + 1L]] <- jaspNg::jasp_col(
        sd_item$key, sd_item$label, sd_item$type, overtitle = sd_item$overtitle
      )
    }
    stat_rows <- lapply(entries, function(ent) {
      r <- list(var = ent$var_lbl)
      if (has_split) r$level <- ent$lvl_lbl
      for (sd_item in stat_defs) {
        r[[sd_item$key]] <- extract_stat_val(ent$st, sd_item$key)
      }
      r
    })
    report$table("stats", "Descriptive Statistics", columns = stat_cols, rows = stat_rows, footnotes = main_fn_nodes)
  } else {
    # Default Classic/Python NG layout: statistics as rows, variables (or variable x split) as columns
    t_cols <- list(jaspNg::jasp_col("stat", "", "string"))
    for (ei in seq_along(entries)) {
      ent <- entries[[ei]]
      ck <- paste0("v", ei)
      c_type <- if (isTRUE(ent$st$is_numeric)) "number" else "string"
      if (has_split) {
        t_cols[[length(t_cols) + 1L]] <- jaspNg::jasp_col(ck, ent$lvl_lbl, c_type, overtitle = ent$var_lbl)
      } else {
        t_cols[[length(t_cols) + 1L]] <- jaspNg::jasp_col(ck, ent$var_lbl, c_type)
      }
    }
    t_rows <- lapply(stat_defs, function(sd_item) {
      row_lbl <- if (!is.null(sd_item$overtitle) && nzchar(sd_item$overtitle)) {
        paste(sd_item$overtitle, sd_item$label)
      } else {
        sd_item$label
      }
      r <- list(stat = row_lbl)
      for (ei in seq_along(entries)) {
        r[[paste0("v", ei)]] <- extract_stat_val(entries[[ei]]$st, sd_item$key)
      }
      r
    })
    report$table("stats", "Descriptive Statistics", columns = t_cols, rows = t_rows, footnotes = main_fn_nodes)
  }

  # Frequency tables (for categorical / low-cardinality variables, with full splitBy support)
  if (isTRUE(opts$frequency_tables)) {
    max_dist <- as.integer(opts$frequency_tables_maximum_distinct_values)
    for (v in opts$variables) {
      pv <- per_var[[v]]
      if (isTRUE(pv$is_unstr)) next
      uvals <- unique(pv$raw[!is.na(pv$raw) & nzchar(as.character(pv$raw))])
      if (!pv$is_num || length(uvals) <= max_dist) {
        lvls_ord <- if (!is.null(pv$levels)) pv$levels else jaspNg::jasp_factor_levels(pv$raw)
        if (has_split) {
          frows <- list()
          for (lv in split_lvls) {
            idx <- !is.na(split_col) & split_col == lv
            sub_rows <- .compute_freq_table(pv$raw[idx], levels_order = lvls_ord)
            for (sr in sub_rows) {
              sr$factor <- lv
              frows[[length(frows) + 1L]] <- sr
            }
          }
          fcols <- list(
            jaspNg::jasp_col("factor", split_lbl, "string", combine_above = TRUE),
            jaspNg::jasp_col("level", pv$label, "string"),
            jaspNg::jasp_col("frequency", "Frequency", "int"),
            jaspNg::jasp_col("percent", "Percent", "number"),
            jaspNg::jasp_col("valid_percent", "Valid Percent", "number"),
            jaspNg::jasp_col("cumulative_percent", "Cumulative Percent", "number")
          )
        } else {
          frows <- .compute_freq_table(pv$raw, levels_order = lvls_ord)
          fcols <- list(
            jaspNg::jasp_col("level", pv$label, "string"),
            jaspNg::jasp_col("frequency", "Frequency", "int"),
            jaspNg::jasp_col("percent", "Percent", "number"),
            jaspNg::jasp_col("valid_percent", "Valid Percent", "number"),
            jaspNg::jasp_col("cumulative_percent", "Cumulative Percent", "number")
          )
        }
        report$table(
          sprintf("freq/%s", pv$slug), sprintf("Frequencies for %s", pv$label),
          columns = fcols, rows = frows
        )
      }
    }
  }

  # Correlation & Covariance matrices
  if ((isTRUE(opts$correlation) || isTRUE(opts$covariance)) && length(numeric_vars) >= 2L) {
    num_lbls <- vapply(numeric_vars, function(x) data$display_name(x), character(1L))
    assoc_cols <- c(
      list(jaspNg::jasp_col("var", "Variable", "string")),
      lapply(seq_along(numeric_vars), function(j) jaspNg::jasp_col(paste0("c", j), num_lbls[j], "number"))
    )
    assoc_rows_from_mat <- function(m, labels) {
      k <- ncol(m)
      rows <- vector("list", k)
      for (i in seq_len(k)) {
        r <- list(var = labels[i])
        for (j in seq_len(k)) {
          r[[paste0("c", j)]] <- as.numeric(m[i, j])
        }
        rows[[i]] <- r
      }
      rows
    }
    emit_assoc <- function(sub_df, tag_suffix = "", title_suffix = "") {
      mat <- do.call(cbind, lapply(numeric_vars, function(cn) as.numeric(sub_df[[cn]])))
      if (isTRUE(opts$correlation)) {
        cmat <- .compute_assoc_matrix(mat, kind = "correlation", use_method = opts$association_matrix_use)
        report$table(paste0("correlation", tag_suffix), paste0("Correlation", title_suffix),
                     columns = assoc_cols, rows = assoc_rows_from_mat(cmat, num_lbls))
      }
      if (isTRUE(opts$covariance)) {
        vmat <- .compute_assoc_matrix(mat, kind = "covariance", use_method = opts$association_matrix_use)
        report$table(paste0("covariance", tag_suffix), paste0("Covariance", title_suffix),
                     columns = assoc_cols, rows = assoc_rows_from_mat(vmat, num_lbls))
      }
    }
    if (has_split) {
      for (li in seq_along(split_lvls)) {
        lv <- split_lvls[li]
        idx <- !is.na(split_col) & split_col == lv
        emit_assoc(df[idx, , drop = FALSE], sprintf("/%d", li), sprintf(" (%s)", lv))
      }
    } else {
      emit_assoc(df)
    }
  }

  # Structured per-split Stem-and-Leaf tables (3 cols: Stem | | Leaf + decimal footnote)
  split_iter <- if (has_split) as.list(split_lvls) else list(NULL)
  if (isTRUE(opts$stem_and_leaf)) {
    stem_cols <- list(
      jaspNg::jasp_col("stem", "Stem", "string"),
      jaspNg::jasp_col("sep", "", "string"),
      jaspNg::jasp_col("leaf", "Leaf", "string")
    )
    for (v in numeric_vars) {
      pv <- per_var[[v]]
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        x <- as.numeric(pv$raw[idx])
        x <- x[is.finite(x)]
        if (length(x) >= 2L) {
          parsed <- .parse_stem_and_leaf(x, scale = opts$stem_and_leaf_scale)
          if (length(parsed$rows) > 0L) {
            tid <- if (is.null(lv)) sprintf("stem/%s", pv$slug) else sprintf("stem/%s_%d", pv$slug, li)
            ttl <- if (is.null(lv)) sprintf("Stem and Leaf \u2014 %s", pv$label) else sprintf("Stem and Leaf \u2014 %s (%s)", pv$label, lv)
            report$table(tid, ttl, columns = stem_cols, rows = parsed$rows, footnotes = .make_fn_d(parsed$footnote))
          }
        }
      }
    }
  }

  # Plots
  qq_ci <- if (isTRUE(opts$qq_plot_ci)) .norm_ci_d(opts$qq_plot_ci_level) else NULL
  cat_vars <- Filter(function(v) !isTRUE(per_var[[v]]$is_num) && !isTRUE(per_var[[v]]$is_unstr), opts$variables)
  pal_name <- opts$color_palette

  for (v in opts$variables) {
    pv <- per_var[[v]]
    if (isTRUE(pv$is_unstr)) next

    # Distribution plots (per split level when splitBy is set)
    if (isTRUE(opts$distribution_plots)) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_distribution(
          pv$raw[idx], pv$label, pv$is_num,
          levels_order = pv$levels,
          show_density = opts$distribution_and_correlation_plot_density,
          show_rug     = opts$distribution_and_correlation_plot_rug_marks,
          bw_type      = opts$distribution_and_correlation_plot_histogram_bin_width_type,
          manual_bins  = opts$distribution_and_correlation_plot_histogram_manual_number_of_bins
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/dist/%s", pv$slug) else sprintf("plots/dist/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Distribution Plot \u2014 %s", pv$label) else sprintf("Distribution Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(
            pid, ptl, spec,
            width = if (pv$is_num) 440L else 460L,
            height = if (pv$is_num) 300L else 320L
          )
        }
      }
    }

    # Q-Q plots (uses jaspGraphsNg default y_label = "Standardized sample quantiles")
    if (isTRUE(opts$qq_plot) && pv$is_num) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        x <- as.numeric(pv$raw)
        ok <- idx & is.finite(x)
        if (sum(ok) >= 3L && stats::sd(x[ok]) > 0) {
          spec <- jaspGraphsNg::jg_qq_plot(
            residuals = x[ok], row_ids = rids[ok], ci_level = qq_ci, selectable = TRUE
          )
          pid <- if (is.null(lv)) sprintf("plots/qq/%s", pv$slug) else sprintf("plots/qq/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Q-Q Plot \u2014 %s", pv$label) else sprintf("Q-Q Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 440L, height = 320L)
        }
      }
    }

    # Boxplots (preserving dataset split factor order & honoring colorPalette)
    if (isTRUE(opts$box_plot) && pv$is_num) {
      x <- as.numeric(pv$raw); ok <- is.finite(x)
      if (has_split) ok <- ok & !is.na(split_col) & nzchar(split_col)
      if (sum(ok) >= 2L) {
        grp <- if (has_split) split_col[ok] else rep("Total", sum(ok))
        spec <- .plot_box_violin(
          x[ok], grp, rids[ok], value_label = pv$label,
          group_label = if (has_split) split_lbl else "Total",
          group_order = if (has_split) split_lvls else "Total",
          color_palette = pal_name,
          show_box = opts$box_plot_box_plot,
          show_violin = opts$box_plot_violin,
          show_jitter = opts$box_plot_jitter,
          label_outliers = opts$box_plot_outlier_label,
          use_color_palette = opts$box_plot_colour_palette,
          quantiles_type = qtype
        )
        if (!is.null(spec)) report$plot(sprintf("plots/box/%s", pv$slug), sprintf("Boxplot \u2014 %s", pv$label), spec, width = 460L, height = 320L)
      }
    }

    # Customizable Frequency plots
    if (isTRUE(opts$density_plot)) {
      sep_v <- if (!is.null(opts$density_plot_separate) && nzchar(opts$density_plot_separate)) opts$density_plot_separate else NULL
      sep_lbl <- if (!is.null(sep_v)) data$display_name(sep_v) else ""
      sep_ord <- if (!is.null(sep_v)) jaspNg::jasp_factor_levels(df[[sep_v]]) else NULL
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_custom_frequency(
          raw_vec        = pv$raw[idx],
          label          = pv$label,
          is_numeric_var = pv$is_num,
          levels_order   = pv$levels,
          sep_vec        = if (!is.null(sep_v)) df[[sep_v]][idx] else NULL,
          sep_label      = sep_lbl,
          sep_order      = sep_ord,
          scale_type     = opts$density_plot_type,
          hist_position  = opts$custom_histogram_position,
          cat_type       = opts$density_plot_categorical_type,
          transparency   = opts$density_plot_transparency,
          color_palette  = pal_name
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/density/%s", pv$slug) else sprintf("plots/density/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Frequency Plot \u2014 %s", pv$label) else sprintf("Frequency Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(
            pid, ptl, spec,
            width = if (pv$is_num) 440L else 460L,
            height = if (pv$is_num) 300L else 320L
          )
        }
      }
    }

    # Dot plots (scale & categorical, preserving factor order)
    if (isTRUE(opts$dot_plot)) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_dot(pv$raw[idx], pv$label, is_numeric_var = pv$is_num, row_ids = rids[idx], levels_order = pv$levels)
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/dot/%s", pv$slug) else sprintf("plots/dot/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Dot Plot \u2014 %s", pv$label) else sprintf("Dot Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 460L, height = 300L)
        }
      }
    }

    # Interval plots (preserving split_lvls order)
    if (isTRUE(opts$interval_plot) && pv$is_num) {
      x <- as.numeric(pv$raw); ok <- is.finite(x)
      if (has_split) ok <- ok & !is.na(split_col) & nzchar(split_col)
      if (sum(ok) >= 2L) {
        lvls <- if (has_split) split_lvls else "Total"
        means <- numeric(0); lo <- numeric(0); hi <- numeric(0); gl <- character(0)
        for (lv in lvls) {
          sub_x <- if (has_split) x[ok & split_col == lv] else x[ok]
          if (length(sub_x) < 2L) next
          ci <- .mean_ci_jasp(sub_x, 0.95, "normalModel")
          gl <- c(gl, lv); means <- c(means, mean(sub_x)); lo <- c(lo, ci[1L]); hi <- c(hi, ci[2L])
        }
        if (length(gl) >= 1L) {
          spec <- jaspGraphsNg::jg_descriptives_interval(
            groups = gl, estimates = means, ci_lower = lo, ci_upper = hi,
            group_label = if (has_split) split_lbl else "Total", value_label = pv$label,
            interval_label = "95% CI", connect_groups = FALSE
          )
          report$plot(sprintf("plots/interval/%s", pv$slug), sprintf("Interval Plot \u2014 %s", pv$label), spec, width = 420L, height = 300L)
        }
      }
    }

    # Pie charts (preserving factor order & honoring colorPalette)
    if (isTRUE(opts$pie_chart) && !pv$is_num) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_pie(pv$raw[idx], pv$label, levels_order = pv$levels, color_palette = pal_name)
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/pie/%s", pv$slug) else sprintf("plots/pie/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Pie Chart \u2014 %s", pv$label) else sprintf("Pie Chart \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 420L, height = 320L)
        }
      }
    }

    # Pareto plots (categorical, per split level)
    if (isTRUE(opts$pareto_plot) && !pv$is_num) {
      c_var <- if (!is.null(opts$pareto_add_count_variable) && nzchar(opts$pareto_add_count_variable)) opts$pareto_add_count_variable else NULL
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_pareto(
          pv$raw[idx], pv$label,
          count_vec   = if (!is.null(c_var)) df[[c_var]][idx] else NULL,
          show_rule   = opts$pareto_plot_rule,
          rule_ci     = opts$pareto_plot_rule_ci,
          shift_line  = opts$pareto_shift_accumulation_line,
          tilt_labels = opts$pareto_plot_tilt_x_axis_labels
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/pareto/%s", pv$slug) else sprintf("plots/pareto/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Pareto Plot \u2014 %s", pv$label) else sprintf("Pareto Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 480L, height = 320L)
        }
      }
    }
  }

  # Correlation matrix plots (upper triangle + diagonal histograms + independent scales)
  if (isTRUE(opts$correlation_plots) && length(numeric_vars) >= 2L) {
    n_lbls <- vapply(numeric_vars, function(x) data$display_name(x), character(1L))
    for (li in seq_along(split_iter)) {
      lv <- split_iter[[li]]
      idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
      spec <- .plot_correlation_matrix(
        df[idx, , drop = FALSE], numeric_vars, n_lbls,
        show_density = opts$distribution_and_correlation_plot_density,
        show_rug     = opts$distribution_and_correlation_plot_rug_marks,
        bw_type      = opts$distribution_and_correlation_plot_histogram_bin_width_type,
        manual_bins  = opts$distribution_and_correlation_plot_histogram_manual_number_of_bins
      )
      if (!is.null(spec)) {
        sz <- min(840L, max(320L, 200L * length(numeric_vars)))
        pid <- if (is.null(lv)) "plots/corr_matrix" else sprintf("plots/corr_matrix_%d", li)
        ptl <- if (is.null(lv)) "Correlation Plot" else sprintf("Correlation Plot (%s)", lv)
        report$plot(pid, ptl, spec, width = sz, height = sz)
      }
    }
  }

  # Scatter plots (preserving split_lvls order & honoring colorPalette)
  if (isTRUE(opts$scatter_plot) && length(numeric_vars) >= 2L) {
    scat_ci_lvl <- .norm_ci_d(opts$scatter_plot_regression_line_ci_level)
    scat_w <- if (has_split && isTRUE(opts$scatter_plot_legend)) 620L else 540L
    for (i in seq_len(length(numeric_vars) - 1L)) {
      for (j in seq.int(i + 1L, length(numeric_vars))) {
        v1 <- numeric_vars[i]; v2 <- numeric_vars[j]
        pv1 <- per_var[[v1]]; pv2 <- per_var[[v2]]
        x1 <- as.numeric(df[[v1]]); x2 <- as.numeric(df[[v2]])
        ok <- is.finite(x1) & is.finite(x2)
        if (has_split) ok <- ok & !is.na(split_col) & nzchar(split_col)
        if (sum(ok) >= 3L) {
          spec <- jaspGraphsNg::jg_scatter(
            x               = x1[ok],
            y               = x2[ok],
            row_ids         = rids[ok],
            groups          = if (has_split) split_col[ok] else NULL,
            group_order     = if (has_split) split_lvls else NULL,
            color_palette   = .normalize_palette(pal_name),
            x_label         = pv1$label,
            y_label         = pv2$label,
            group_label     = if (has_split) split_lbl else "Group",
            selectable      = TRUE,
            show_legend     = isTRUE(opts$scatter_plot_legend),
            regression      = isTRUE(opts$scatter_plot_regression_line),
            regression_type = opts$scatter_plot_regression_line_type,
            regression_ci   = isTRUE(opts$scatter_plot_regression_line_ci),
            ci_level        = scat_ci_lvl,
            plot_above      = opts$scatter_plot_graph_type_above,
            plot_right      = opts$scatter_plot_graph_type_right,
            width           = 460L,
            height          = 340L
          )
          report$plot(
            sprintf("plots/scatter/%s_%s", pv1$slug, pv2$slug),
            sprintf("Scatter Plot \u2014 %s vs %s", pv1$label, pv2$label),
            spec,
            width = scat_w,
            height = 430L
          )
        }
      }
    }
  }

  # Likert plots (diverging centered via jaspGraphsNg::jg_likert)
  if (isTRUE(opts$likert_plot) && length(cat_vars) >= 1L) {
    c_lbls <- vapply(cat_vars, function(x) per_var[[x]]$label, character(1L))
    c_lvls_map <- lapply(cat_vars, function(x) per_var[[x]]$levels)
    names(c_lvls_map) <- cat_vars
    for (li in seq_along(split_iter)) {
      lv <- split_iter[[li]]
      idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
      spec <- .plot_likert(
        df[idx, , drop = FALSE], cat_vars, c_lbls,
        levels_map = c_lvls_map,
        font_size_opt = opts$likert_plot_adjustable_font_size,
        assume_same_level = opts$likert_plot_assume_variables_same_level,
        color_palette = pal_name
      )
      if (!is.null(spec)) {
        pid <- if (is.null(lv)) "plots/likert" else sprintf("plots/likert_%d", li)
        ptl <- if (is.null(lv)) "Likert Plot" else sprintf("Likert Plot (%s)", lv)
        report$plot(pid, ptl, spec, width = 520L, height = max(180L, min(640L, 44L * length(cat_vars) + 60L)))
      }
    }
  }

  # Tile heatmaps (preserving factor orders, discrete mode, ratio/font/palette)
  if (isTRUE(opts$heatmap_plot) &&
      !is.null(opts$heatmap_horizontal_axis) && nzchar(opts$heatmap_horizontal_axis) &&
      !is.null(opts$heatmap_vertical_axis) && nzchar(opts$heatmap_vertical_axis)) {
    h_v <- opts$heatmap_horizontal_axis; v_v <- opts$heatmap_vertical_axis
    h_lbl <- data$display_name(h_v); v_lbl <- data$display_name(v_v)
    h_lvls <- jaspNg::jasp_factor_levels(df[[h_v]])
    v_lvls <- jaspNg::jasp_factor_levels(df[[v_v]])
    for (v in opts$variables) {
      pv <- per_var[[v]]
      stat <- if (pv$is_num) opts$heatmap_statistic_continuous else opts$heatmap_statistic_discrete
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_heatmap(
          pv$raw[idx], df[[h_v]][idx], df[[v_v]][idx],
          val_label = pv$label, h_label = h_lbl, v_label = v_lbl,
          is_numeric_var = pv$is_num, stat = stat,
          val_levels = pv$levels, h_levels = h_lvls, v_levels = v_lvls,
          display_value = opts$heatmap_display_value, show_legend = opts$heatmap_legend,
          tile_ratio = opts$heatmap_tile_width_height_ratio,
          text_rel_size = opts$heatmap_display_value_relative_text_size,
          color_palette = pal_name
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/heatmap/%s", pv$slug) else sprintf("plots/heatmap/%s_%d", pv$slug, li)
          ptl <- if (is.null(lv)) sprintf("Heatmap \u2014 %s", pv$label) else sprintf("Heatmap \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = spec$width %||% 480L, height = spec$height %||% 360L)
        }
      }
    }
  }

  report
}
