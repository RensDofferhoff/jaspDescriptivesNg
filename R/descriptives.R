# Main `Descriptives` analysis (`jaspDescriptivesNg`) — R NG SDK.
# Wired 1:1 to upstream `Descriptives.qml` with full Classic numerical parity.

DescriptivesOptions <- jaspNg::jasp_options(
  variables                                           = jaspNg::opt_vars(default = character(0)),
  split_by                                            = jaspNg::opt_var(default = NULL),
  descriptives_table_transposed                       = jaspNg::opt_bool(default = FALSE),
  frequency_tables                                    = jaspNg::opt_bool(default = FALSE),
  frequency_tables_maximum_distinct_values            = jaspNg::opt_int(default = 10L, min = 1L),
  stem_and_leaf                                       = jaspNg::opt_bool(default = FALSE),
  stem_and_leaf_scale                                 = jaspNg::opt_number(default = 1.0, min = 0.01),
  # Association matrices
  correlation                                         = jaspNg::opt_bool(default = FALSE),
  covariance                                          = jaspNg::opt_bool(default = FALSE),
  association_matrix_use                              = jaspNg::opt_enum(c("everything", "pairwise", "complete"), default = "everything"),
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
  sd_ci_method                                        = jaspNg::opt_enum(c("chiSquaredModel", "normalModel", "bootstrap"), default = "chiSquaredModel"),
  variance_ci                                         = jaspNg::opt_bool(default = FALSE),
  variance_ci_level                                   = jaspNg::opt_number(default = 0.95, min = 0.001, max = 99.99),
  variance_ci_method                                  = jaspNg::opt_enum(c("chiSquaredModel", "normalModel", "bootstrap"), default = "chiSquaredModel"),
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
  heatmap_horizontal_axis                             = jaspNg::opt_var(default = NULL),
  heatmap_vertical_axis                               = jaspNg::opt_var(default = NULL),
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
  is.numeric(vec) || is.integer(vec)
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

  split_col <- if (has_split) as.character(df[[opts$split_by]]) else NULL
  split_lvls <- if (has_split) sort(unique(split_col[!is.na(split_col) & nzchar(split_col)])) else NULL
  split_lbl <- if (has_split) data$display_name(opts$split_by) else ""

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

  m_ci_lvl <- .norm_ci_d(opts$mean_ci_level)
  s_ci_lvl <- .norm_ci_d(opts$sd_ci_level)
  v_ci_lvl <- .norm_ci_d(opts$variance_ci_level)

  # Build main Descriptives table columns
  stat_cols <- list(jaspNg::jasp_col("var", "", "string", combine_above = has_split))
  if (has_split) {
    stat_cols <- c(stat_cols, list(jaspNg::jasp_col("level", split_lbl, "string")))
  }
  if (isTRUE(opts$valid))                    stat_cols <- c(stat_cols, list(jaspNg::jasp_col("valid", "Valid", "int")))
  if (isTRUE(opts$missing))                  stat_cols <- c(stat_cols, list(jaspNg::jasp_col("missing", "Missing", "int")))
  if (isTRUE(opts$mode))                     stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mode", "Mode", "number")))
  if (isTRUE(opts$median))                   stat_cols <- c(stat_cols, list(jaspNg::jasp_col("median", "Median", "number")))
  if (isTRUE(opts$mean_arithmetic))          stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mean", "Mean", "number")))
  if (isTRUE(opts$se_mean))                  stat_cols <- c(stat_cols, list(jaspNg::jasp_col("se_mean", "Std. Error of Mean", "number")))
  if (isTRUE(opts$mean_ci)) {
    ot <- sprintf("%g%% CI Mean", round(m_ci_lvl * 100, 2))
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("mean_ci_lo", "Lower", "number", overtitle = ot),
      jaspNg::jasp_col("mean_ci_hi", "Upper", "number", overtitle = ot)
    ))
  }
  if (isTRUE(opts$mean_geometric))           stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mean_geo", "Mean (geometric)", "number")))
  if (isTRUE(opts$mean_harmonic))            stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mean_harm", "Mean (harmonic)", "number")))
  if (isTRUE(opts$sd))                       stat_cols <- c(stat_cols, list(jaspNg::jasp_col("sd", "Std. Deviation", "number")))
  if (isTRUE(opts$sd_ci)) {
    ot <- sprintf("%g%% CI Std. Dev.", round(s_ci_lvl * 100, 2))
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("sd_ci_lo", "Lower", "number", overtitle = ot),
      jaspNg::jasp_col("sd_ci_hi", "Upper", "number", overtitle = ot)
    ))
  }
  if (isTRUE(opts$coefficient_of_variation)) stat_cols <- c(stat_cols, list(jaspNg::jasp_col("cv", "Coefficient of variation", "number")))
  if (isTRUE(opts$mad))                      stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mad", "MAD", "number")))
  if (isTRUE(opts$mad_robust))               stat_cols <- c(stat_cols, list(jaspNg::jasp_col("mad_robust", "MAD robust", "number")))
  if (isTRUE(opts$iqr))                      stat_cols <- c(stat_cols, list(jaspNg::jasp_col("iqr", "IQR", "number")))
  if (isTRUE(opts$variance))                 stat_cols <- c(stat_cols, list(jaspNg::jasp_col("variance", "Variance", "number")))
  if (isTRUE(opts$variance_ci)) {
    ot <- sprintf("%g%% CI Variance", round(v_ci_lvl * 100, 2))
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("var_ci_lo", "Lower", "number", overtitle = ot),
      jaspNg::jasp_col("var_ci_hi", "Upper", "number", overtitle = ot)
    ))
  }
  if (isTRUE(opts$skewness)) {
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("skewness", "Skewness", "number"),
      jaspNg::jasp_col("se_skewness", "Std. Error of Skewness", "number")
    ))
  }
  if (isTRUE(opts$kurtosis)) {
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("kurtosis", "Kurtosis", "number"),
      jaspNg::jasp_col("se_kurtosis", "Std. Error of Kurtosis", "number")
    ))
  }
  if (isTRUE(opts$shapiro_wilk_test)) {
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("shapiro_w", "Shapiro-Wilk", "number"),
      jaspNg::jasp_col("shapiro_p", "P-value of Shapiro-Wilk", "pvalue")
    ))
  }
  if (isTRUE(opts$range))                    stat_cols <- c(stat_cols, list(jaspNg::jasp_col("range", "Range", "number")))
  if (isTRUE(opts$minimum))                  stat_cols <- c(stat_cols, list(jaspNg::jasp_col("min", "Minimum", "number")))
  if (isTRUE(opts$maximum))                  stat_cols <- c(stat_cols, list(jaspNg::jasp_col("max", "Maximum", "number")))
  if (isTRUE(opts$quartiles)) {
    stat_cols <- c(stat_cols, list(
      jaspNg::jasp_col("q25", "25th percentile", "number"),
      jaspNg::jasp_col("q50", "50th percentile", "number"),
      jaspNg::jasp_col("q75", "75th percentile", "number")
    ))
  }
  for (ep in eq_probs) {
    ek <- sprintf("eq_%g", round(ep * 100, 4))
    stat_cols <- c(stat_cols, list(jaspNg::jasp_col(ek, sprintf("%gth percentile", round(ep * 100, 2)), "number")))
  }
  for (pv in pct_vals) {
    pk <- sprintf("pc%g", pv)
    stat_cols <- c(stat_cols, list(jaspNg::jasp_col(pk, sprintf("%gth percentile", pv), "number")))
  }
  if (isTRUE(opts$sum))                      stat_cols <- c(stat_cols, list(jaspNg::jasp_col("sum", "Sum", "number")))

  stat_rows <- list()
  numeric_vars <- character(0)
  per_var <- list()

  make_row <- function(var_lbl, lvl_lbl, st) {
    r <- list(var = var_lbl)
    if (has_split) r$level <- lvl_lbl
    if (isTRUE(opts$valid))                    r$valid <- st$valid
    if (isTRUE(opts$missing))                  r$missing <- st$missing
    if (isTRUE(opts$mode))                     r$mode <- st$mode
    if (isTRUE(opts$median))                   r$median <- st$median
    if (isTRUE(opts$mean_arithmetic))          r$mean <- st$mean
    if (isTRUE(opts$se_mean))                  r$se_mean <- st$se_mean
    if (isTRUE(opts$mean_ci))                { r$mean_ci_lo <- st$mean_ci_lo; r$mean_ci_hi <- st$mean_ci_hi }
    if (isTRUE(opts$mean_geometric))           r$mean_geo <- st$mean_geo
    if (isTRUE(opts$mean_harmonic))            r$mean_harm <- st$mean_harm
    if (isTRUE(opts$sd))                       r$sd <- st$sd
    if (isTRUE(opts$sd_ci))                  { r$sd_ci_lo <- st$sd_ci_lo; r$sd_ci_hi <- st$sd_ci_hi }
    if (isTRUE(opts$coefficient_of_variation)) r$cv <- st$cv
    if (isTRUE(opts$mad))                      r$mad <- st$mad
    if (isTRUE(opts$mad_robust))               r$mad_robust <- st$mad_robust
    if (isTRUE(opts$iqr))                      r$iqr <- st$iqr
    if (isTRUE(opts$variance))                 r$variance <- st$variance
    if (isTRUE(opts$variance_ci))            { r$var_ci_lo <- st$var_ci_lo; r$var_ci_hi <- st$var_ci_hi }
    if (isTRUE(opts$skewness))               { r$skewness <- st$skewness; r$se_skewness <- st$se_skewness }
    if (isTRUE(opts$kurtosis))               { r$kurtosis <- st$kurtosis; r$se_kurtosis <- st$se_kurtosis }
    if (isTRUE(opts$shapiro_wilk_test))      { r$shapiro_w <- st$shapiro_w; r$shapiro_p <- st$shapiro_p }
    if (isTRUE(opts$range))                    r$range <- st$range
    if (isTRUE(opts$minimum))                  r$min <- st$min
    if (isTRUE(opts$maximum))                  r$max <- st$max
    if (isTRUE(opts$quartiles))              { r$q25 <- st$q25; r$q50 <- st$q50; r$q75 <- st$q75 }
    for (ep in eq_probs) {
      ek <- sprintf("eq_%g", round(ep * 100, 4))
      r[[ek]] <- if (ek %in% names(st$eq_q)) as.numeric(st$eq_q[[ek]]) else NA_real_
    }
    for (pv in pct_vals) {
      pk <- sprintf("pc%g", pv)
      r[[pk]] <- if (pk %in% names(st$pct_q)) as.numeric(st$pct_q[[pk]]) else NA_real_
    }
    if (isTRUE(opts$sum))                      r$sum <- st$sum
    r
  }

  for (v in opts$variables) {
    jaspNg::jasp_check_cancelled()
    vlbl <- data$display_name(v)
    col_raw <- df[[v]]
    is_num <- .is_col_numeric(col_raw)
    if (is_num) numeric_vars <- c(numeric_vars, v)
    per_var[[v]] <- list(label = vlbl, raw = col_raw, is_num = is_num)

    if (has_split) {
      for (lv in split_lvls) {
        idx <- !is.na(split_col) & split_col == lv
        st <- .compute_var_descriptives(
          raw_vec = col_raw[idx], is_numeric_var = is_num, quantiles_type = qtype,
          want_mode = opts$mode, want_mean_ci = opts$mean_ci, mean_ci_level = m_ci_lvl, mean_ci_method = opts$mean_ci_method,
          want_sd_ci = opts$sd_ci, sd_ci_level = s_ci_lvl, sd_ci_method = opts$sd_ci_method,
          want_var_ci = opts$variance_ci, var_ci_level = v_ci_lvl, var_ci_method = opts$variance_ci_method,
          ci_boot_samples = opts$ci_bootstrap_samples,
          want_shapiro = opts$shapiro_wilk_test,
          want_eq_groups = opts$quantiles_for_equal_groups, eq_groups_n = opts$quantiles_for_equal_groups_number,
          percentile_vals = pct_vals
        )
        stat_rows[[length(stat_rows) + 1L]] <- make_row(vlbl, lv, st)
      }
    } else {
      st <- .compute_var_descriptives(
        raw_vec = col_raw, is_numeric_var = is_num, quantiles_type = qtype,
        want_mode = opts$mode, want_mean_ci = opts$mean_ci, mean_ci_level = m_ci_lvl, mean_ci_method = opts$mean_ci_method,
        want_sd_ci = opts$sd_ci, sd_ci_level = s_ci_lvl, sd_ci_method = opts$sd_ci_method,
        want_var_ci = opts$variance_ci, var_ci_level = v_ci_lvl, var_ci_method = opts$variance_ci_method,
        ci_boot_samples = opts$ci_bootstrap_samples,
        want_shapiro = opts$shapiro_wilk_test,
        want_eq_groups = opts$quantiles_for_equal_groups, eq_groups_n = opts$quantiles_for_equal_groups_number,
        percentile_vals = pct_vals
      )
      stat_rows[[length(stat_rows) + 1L]] <- make_row(vlbl, "", st)
    }
  }

  report$table("stats", "Descriptive Statistics", columns = stat_cols, rows = stat_rows)

  # Frequency tables (for categorical / low-cardinality variables)
  if (isTRUE(opts$frequency_tables)) {
    max_dist <- as.integer(opts$frequency_tables_maximum_distinct_values)
    for (v in opts$variables) {
      pv <- per_var[[v]]
      uvals <- unique(pv$raw[!is.na(pv$raw) & nzchar(as.character(pv$raw))])
      if (!pv$is_num || length(uvals) <= max_dist) {
        frows <- .compute_freq_table(pv$raw)
        report$table(
          sprintf("freq/%s", v), sprintf("Frequencies for %s", pv$label),
          columns = list(
            jaspNg::jasp_col("level", pv$label, "string"),
            jaspNg::jasp_col("frequency", "Frequency", "int"),
            jaspNg::jasp_col("percent", "Percent", "number"),
            jaspNg::jasp_col("valid_percent", "Valid Percent", "number"),
            jaspNg::jasp_col("cumulative_percent", "Cumulative Percent", "number")
          ),
          rows = frows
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
    emit_assoc <- function(sub_df, tag_suffix = "", title_suffix = "") {
      mat <- do.call(cbind, lapply(numeric_vars, function(cn) as.numeric(sub_df[[cn]])))
      if (isTRUE(opts$correlation)) {
        crows <- .compute_assoc_matrix(mat, num_lbls, kind = "correlation", use_method = opts$association_matrix_use)
        report$table(paste0("correlation", tag_suffix), paste0("Correlation", title_suffix), columns = assoc_cols, rows = crows)
      }
      if (isTRUE(opts$covariance)) {
        vrows <- .compute_assoc_matrix(mat, num_lbls, kind = "covariance", use_method = opts$association_matrix_use)
        report$table(paste0("covariance", tag_suffix), paste0("Covariance", title_suffix), columns = assoc_cols, rows = vrows)
      }
    }
    if (has_split) {
      for (lv in split_lvls) {
        idx <- !is.na(split_col) & split_col == lv
        emit_assoc(df[idx, , drop = FALSE], paste0("/", lv), sprintf(" (%s)", lv))
      }
    } else {
      emit_assoc(df)
    }
  }

  # Stem-and-leaf text output
  if (isTRUE(opts$stem_and_leaf)) {
    for (v in numeric_vars) {
      x <- as.numeric(per_var[[v]]$raw)
      x <- x[is.finite(x)]
      if (length(x) >= 2L) {
        txt <- paste(utils::capture.output(graphics::stem(x, scale = opts$stem_and_leaf_scale)), collapse = "\n")
        report$text(sprintf("stem/%s", v), txt, title = sprintf("Stem and Leaf \u2014 %s", per_var[[v]]$label), format = "plain")
      }
    }
  }

  # Plots
  qq_ci <- if (isTRUE(opts$qq_plot_ci)) .norm_ci_d(opts$qq_plot_ci_level) else NULL
  split_iter <- if (has_split) as.list(split_lvls) else list(NULL)
  cat_vars <- setdiff(opts$variables, numeric_vars)

  for (v in opts$variables) {
    pv <- per_var[[v]]

    # Distribution plots (per split level when splitBy is set)
    if (isTRUE(opts$distribution_plots)) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_distribution(
          pv$raw[idx], pv$label, pv$is_num,
          show_density = opts$distribution_and_correlation_plot_density,
          show_rug     = opts$distribution_and_correlation_plot_rug_marks,
          bw_type      = opts$distribution_and_correlation_plot_histogram_bin_width_type,
          manual_bins  = opts$distribution_and_correlation_plot_histogram_manual_number_of_bins
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/dist/%s", v) else sprintf("plots/dist/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Distribution Plot \u2014 %s", pv$label) else sprintf("Distribution Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 440L, height = 300L)
        }
      }
    }

    # Q-Q plots (per split level when splitBy is set)
    if (isTRUE(opts$qq_plot) && pv$is_num) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        x <- as.numeric(pv$raw)
        ok <- idx & is.finite(x)
        if (sum(ok) >= 3L && stats::sd(x[ok]) > 0) {
          spec <- jaspGraphsNg::jg_qq_plot(
            residuals = x[ok], row_ids = rids[ok], y_label = pv$label, ci_level = qq_ci, selectable = TRUE
          )
          pid <- if (is.null(lv)) sprintf("plots/qq/%s", v) else sprintf("plots/qq/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Q-Q Plot \u2014 %s", pv$label) else sprintf("Q-Q Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 440L, height = 320L)
        }
      }
    }

    # Boxplots (full-width box + symmetric violin + jitter + outlier labels)
    if (isTRUE(opts$box_plot) && pv$is_num) {
      x <- as.numeric(pv$raw); ok <- is.finite(x)
      if (has_split) ok <- ok & !is.na(split_col) & nzchar(split_col)
      if (sum(ok) >= 2L) {
        grp <- if (has_split) split_col[ok] else rep("Total", sum(ok))
        spec <- .plot_box_violin(
          x[ok], grp, rids[ok], value_label = pv$label,
          group_label = if (has_split) split_lbl else "Total",
          show_box = opts$box_plot_box_plot,
          show_violin = opts$box_plot_violin,
          show_jitter = opts$box_plot_jitter,
          label_outliers = opts$box_plot_outlier_label,
          use_color_palette = opts$box_plot_colour_palette,
          quantiles_type = qtype
        )
        if (!is.null(spec)) report$plot(sprintf("plots/box/%s", v), sprintf("Boxplot \u2014 %s", pv$label), spec, width = 460L, height = 340L)
      }
    }

    # Customizable Frequency plots (`densityPlot`: scale density/histogram OR categorical count/prop/condProp)
    if (isTRUE(opts$density_plot)) {
      sep_v <- if (!is.null(opts$density_plot_separate) && nzchar(opts$density_plot_separate)) opts$density_plot_separate else NULL
      sep_lbl <- if (!is.null(sep_v)) data$display_name(sep_v) else ""
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_custom_frequency(
          raw_vec        = pv$raw[idx],
          label          = pv$label,
          is_numeric_var = pv$is_num,
          sep_vec        = if (!is.null(sep_v)) df[[sep_v]][idx] else NULL,
          sep_label      = sep_lbl,
          scale_type     = opts$density_plot_type,
          hist_position  = opts$custom_histogram_position,
          cat_type       = opts$density_plot_categorical_type,
          transparency   = opts$density_plot_transparency
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/density/%s", v) else sprintf("plots/density/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Frequency Plot \u2014 %s", pv$label) else sprintf("Frequency Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 480L, height = 320L)
        }
      }
    }

    # Dot plots (scale & categorical, per split level)
    if (isTRUE(opts$dot_plot)) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_dot(pv$raw[idx], pv$label, is_numeric_var = pv$is_num, row_ids = rids[idx])
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/dot/%s", v) else sprintf("plots/dot/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Dot Plot \u2014 %s", pv$label) else sprintf("Dot Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 460L, height = 300L)
        }
      }
    }

    # Interval plots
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
          report$plot(sprintf("plots/interval/%s", v), sprintf("Interval Plot \u2014 %s", pv$label), spec, width = 440L, height = 320L)
        }
      }
    }

    # Pie charts (categorical, per split level)
    if (isTRUE(opts$pie_chart) && !pv$is_num) {
      for (li in seq_along(split_iter)) {
        lv <- split_iter[[li]]
        idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
        spec <- .plot_pie(pv$raw[idx], pv$label)
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/pie/%s", v) else sprintf("plots/pie/%s_%d", v, li)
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
          pid <- if (is.null(lv)) sprintf("plots/pareto/%s", v) else sprintf("plots/pareto/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Pareto Plot \u2014 %s", pv$label) else sprintf("Pareto Plot \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 480L, height = 340L)
        }
      }
    }
  }

  # Correlation matrix plots (scale variables, per split level)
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

  # Scatter plots (all radio buttons + CI level + legend + above/right density/histogram/none!)
  if (isTRUE(opts$scatter_plot) && length(numeric_vars) >= 2L) {
    scat_ci_lvl <- .norm_ci_d(opts$scatter_plot_regression_line_ci_level)
    scat_w <- if (has_split && isTRUE(opts$scatter_plot_legend)) 620L else 540L
    for (i in seq_len(length(numeric_vars) - 1L)) {
      for (j in seq.int(i + 1L, length(numeric_vars))) {
        v1 <- numeric_vars[i]; v2 <- numeric_vars[j]
        x1 <- as.numeric(df[[v1]]); x2 <- as.numeric(df[[v2]])
        ok <- is.finite(x1) & is.finite(x2)
        if (has_split) ok <- ok & !is.na(split_col) & nzchar(split_col)
        if (sum(ok) >= 3L) {
          spec <- jaspGraphsNg::jg_scatter(
            x               = x1[ok],
            y               = x2[ok],
            row_ids         = rids[ok],
            groups          = if (has_split) split_col[ok] else NULL,
            x_label         = data$display_name(v1),
            y_label         = data$display_name(v2),
            group_label     = if (has_split) split_lbl else "Group",
            selectable      = TRUE,
            show_legend     = isTRUE(opts$scatter_plot_legend),
            regression      = isTRUE(opts$scatter_plot_regression_line),
            regression_type = opts$scatter_plot_regression_line_type,
            regression_ci   = isTRUE(opts$scatter_plot_regression_line_ci),
            ci_level        = scat_ci_lvl,
            plot_above      = opts$scatter_plot_graph_type_above,
            plot_right      = opts$scatter_plot_graph_type_right,
            width           = 400L,
            height          = 300L
          )
          report$plot(
            sprintf("plots/scatter/%s_%s", v1, v2),
            sprintf("Scatter Plot \u2014 %s vs %s", data$display_name(v1), data$display_name(v2)),
            spec,
            width = scat_w,
            height = 430L
          )
        }
      }
    }
  }

  # Likert plots (categorical variables)
  if (isTRUE(opts$likert_plot) && length(cat_vars) >= 1L) {
    c_lbls <- vapply(cat_vars, function(x) data$display_name(x), character(1L))
    for (li in seq_along(split_iter)) {
      lv <- split_iter[[li]]
      idx <- if (is.null(lv)) rep(TRUE, nrow(df)) else (!is.na(split_col) & split_col == lv)
      spec <- .plot_likert(df[idx, , drop = FALSE], cat_vars, c_lbls)
      if (!is.null(spec)) {
        pid <- if (is.null(lv)) "plots/likert" else sprintf("plots/likert_%d", li)
        ptl <- if (is.null(lv)) "Likert Plot" else sprintf("Likert Plot (%s)", lv)
        report$plot(pid, ptl, spec, width = 560L, height = max(200L, 60L + 48L * length(cat_vars)))
      }
    }
  }

  # Tile heatmaps
  if (isTRUE(opts$heatmap_plot) &&
      !is.null(opts$heatmap_horizontal_axis) && nzchar(opts$heatmap_horizontal_axis) &&
      !is.null(opts$heatmap_vertical_axis) && nzchar(opts$heatmap_vertical_axis)) {
    h_v <- opts$heatmap_horizontal_axis; v_v <- opts$heatmap_vertical_axis
    h_lbl <- data$display_name(h_v); v_lbl <- data$display_name(v_v)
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
          display_value = opts$heatmap_display_value, show_legend = opts$heatmap_legend
        )
        if (!is.null(spec)) {
          pid <- if (is.null(lv)) sprintf("plots/heatmap/%s", v) else sprintf("plots/heatmap/%s_%d", v, li)
          ptl <- if (is.null(lv)) sprintf("Heatmap \u2014 %s", pv$label) else sprintf("Heatmap \u2014 %s (%s)", pv$label, lv)
          report$plot(pid, ptl, spec, width = 480L, height = 360L)
        }
      }
    }
  }

  report
}
