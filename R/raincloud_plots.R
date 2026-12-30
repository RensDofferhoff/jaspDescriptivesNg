# NEO JASP Raincloud Plots analysis (`raincloudPlots`) — R NG port of Official `jaspDescriptives`.
# 1:1 parity with `raincloudPlots.qml` and Python `jasp_descriptives/raincloud_plots.py`.

RaincloudPlotsOptions <- jaspNg::jasp_options(
  # Variables
  dependent_variables         = jaspNg::opt_vars(default = character(0), min_numeric_levels = 2L),
  primary_factor              = jaspNg::opt_var(default = NULL, min_levels = 2L),
  secondary_factor            = jaspNg::opt_var(default = NULL, min_levels = 2L),
  covariate                   = jaspNg::opt_var(default = NULL),
  observation_id              = jaspNg::opt_var(default = NULL),
  # General
  color_palette               = jaspNg::opt_string(default = "colorblind"),
  covariate_palette           = jaspNg::opt_string(default = "viridis"),
  color_anyway                = jaspNg::opt_bool(default = TRUE),
  show_legend                 = jaspNg::opt_bool(default = FALSE),
  horizontal                  = jaspNg::opt_bool(default = FALSE),
  table                       = jaspNg::opt_bool(default = FALSE),
  table_box_statistics        = jaspNg::opt_bool(default = TRUE),
  # Cloud elements
  show_vio                    = jaspNg::opt_bool(default = TRUE),
  show_box                    = jaspNg::opt_bool(default = TRUE),
  show_point                  = jaspNg::opt_bool(default = TRUE),
  vio_nudge                   = jaspNg::opt_number(default = 0.15),
  vio_height                  = jaspNg::opt_number(default = 0.7, min = 0.01),
  vio_opacity                 = jaspNg::opt_proportion(default = 0.5),
  vio_outline                 = jaspNg::opt_enum(c("colorPalette", "black", "none"), default = "colorPalette"),
  vio_outline_width           = jaspNg::opt_number(default = 1.0, min = 0.0),
  vio_smoothing               = jaspNg::opt_any(default = 1.0),
  box_nudge                   = jaspNg::opt_number(default = 0.0),
  box_width                   = jaspNg::opt_number(default = 0.1, min = 0.0),
  box_padding                 = jaspNg::opt_number(default = 0.1, min = 0.0),
  box_opacity                 = jaspNg::opt_proportion(default = 0.5),
  box_outline                 = jaspNg::opt_enum(c("colorPalette", "black", "none"), default = "colorPalette"),
  box_outline_width           = jaspNg::opt_number(default = 1.0, min = 0.0),
  point_nudge                 = jaspNg::opt_number(default = 0.19),
  point_spread                = jaspNg::opt_number(default = 0.065, min = 0.0),
  point_size                  = jaspNg::opt_number(default = 2.5, min = 0.0),
  point_opacity               = jaspNg::opt_proportion(default = 0.5),
  jitter                      = jaspNg::opt_bool(default = FALSE),
  observation_id_line_opacity = jaspNg::opt_proportion(default = 0.25),
  observation_id_line_width   = jaspNg::opt_number(default = 1.0, min = 0.0),
  # Axes, caption, plot size
  custom_axis_limits          = jaspNg::opt_bool(default = FALSE),
  lower_axis_limit            = jaspNg::opt_number(default = 0.0),
  upper_axis_limit            = jaspNg::opt_number(default = 1000.0),
  show_caption                = jaspNg::opt_bool(default = TRUE),
  width_plot                  = jaspNg::opt_int(default = 600L, min = 100L, max = 2400L),
  height_plot                 = jaspNg::opt_int(default = 350L, min = 100L, max = 2400L),
  plot_width                  = jaspNg::opt_int(default = 480L, min = 100L, max = 2400L),
  plot_height                 = jaspNg::opt_int(default = 320L, min = 100L, max = 2400L),
  # Advanced: means & intervals
  mean                        = jaspNg::opt_bool(default = FALSE),
  mean_position               = jaspNg::opt_enum(c("likeBox", "onAxisTicks"), default = "likeBox"),
  mean_size                   = jaspNg::opt_number(default = 6.0, min = 0.0),
  mean_lines                  = jaspNg::opt_bool(default = FALSE),
  mean_lines_opacity          = jaspNg::opt_proportion(default = 0.5),
  mean_lines_width            = jaspNg::opt_number(default = 1.0, min = 0.0),
  mean_interval               = jaspNg::opt_bool(default = FALSE),
  mean_interval_option        = jaspNg::opt_enum(c("ci", "se", "sd"), default = "ci"),
  mean_ci_width               = jaspNg::opt_ci(default = 0.95),
  # Advanced: custom clouds table
  number_of_clouds            = jaspNg::opt_int(default = 1L, min = 1L),
  custom_sides                = jaspNg::opt_bool(default = FALSE),
  mean_interval_custom        = jaspNg::opt_bool(default = FALSE),
  custom_colors               = jaspNg::opt_bool(default = FALSE),
  customization_table         = jaspNg::opt_list(default = list()),
  # Invisible QML alignment placeholders in raincloudPlots.qml
  placeholder1                = jaspNg::opt_number(default = 0.0),
  placeholder2                = jaspNg::opt_number(default = 0.0),
  placeholder3                = jaspNg::opt_number(default = 0.0),
  placeholder4                = jaspNg::opt_number(default = 0.0),
  placeholder5                = jaspNg::opt_number(default = 0.0),
  placeholder6                = jaspNg::opt_number(default = 0.0),
  placeholder7                = jaspNg::opt_number(default = 0.0),
  placeholder8                = jaspNg::opt_number(default = 0.0)
)

# ── Customization Table Parser ───────────────────────────────────────────────

.parse_raincloud_custom_table <- function(raw_table) {
  empty <- list(sides = character(0), lowers = numeric(0), uppers = numeric(0), colors = character(0))
  if (is.null(raw_table) || length(raw_table) == 0L) return(empty)
  if (!is.list(raw_table)) return(empty)

  col_values <- function(col_entry) {
    if (is.list(col_entry) && !is.null(names(col_entry)) && ("values" %in% names(col_entry))) {
      vals <- col_entry$values
      if (is.list(vals)) return(lapply(vals, jaspNg::jasp_unwrap_scalar))
      return(as.list(vals))
    }
    if (is.list(col_entry)) return(lapply(col_entry, jaspNg::jasp_unwrap_scalar))
    as.list(col_entry)
  }

  # Standard JASP TableView format: 4 column lists `list(list(values = ...), ...)`
  if (length(raw_table) >= 4L &&
      all(vapply(raw_table[1:4], function(el) is.list(el) && !is.null(names(el)) && ("values" %in% names(el)), logical(1L)))) {
    c0 <- col_values(raw_table[[1L]])
    c1 <- col_values(raw_table[[2L]])
    c2 <- col_values(raw_table[[3L]])
    c3 <- col_values(raw_table[[4L]])
    sides <- vapply(c0, function(x) {
      s <- tolower(trimws(.coerce_single_str(x, "R")))
      if (startsWith(s, "l")) "l" else "r"
    }, character(1L))
    lowers <- vapply(c1, function(x) .coerce_opt_float(x, 0.0), numeric(1L))
    uppers <- vapply(c2, function(x) .coerce_opt_float(x, 0.0), numeric(1L))
    colors <- vapply(c3, function(x) {
      jaspGraphsNg::jg_sanitize_css_color(.coerce_single_str(x, "#00A9E6"), fallback = "#00A9E6")
    }, character(1L))
    return(list(sides = sides, lowers = lowers, uppers = uppers, colors = colors))
  }

  # Row-oriented fallback: `list(list(Orientation = "L", "Lower Limit" = 0, ...), ...)`
  if (all(vapply(raw_table, function(r) is.list(r) && !is.null(names(r)), logical(1L)))) {
    sides <- character(length(raw_table))
    lowers <- numeric(length(raw_table))
    uppers <- numeric(length(raw_table))
    colors <- character(length(raw_table))
    for (i in seq_along(raw_table)) {
      r <- raw_table[[i]]
      s_raw <- r[["Orientation"]] %||% r[["side"]] %||% "R"
      s <- tolower(trimws(.coerce_single_str(s_raw, "R")))
      sides[i] <- if (startsWith(s, "l")) "l" else "r"
      lowers[i] <- .coerce_opt_float(r[["Lower Limit"]] %||% r[["lower"]] %||% 0.0, 0.0)
      uppers[i] <- .coerce_opt_float(r[["Upper Limit"]] %||% r[["upper"]] %||% 0.0, 0.0)
      c_raw <- r[["Color"]] %||% r[["color"]] %||% "#00A9E6"
      colors[i] <- jaspGraphsNg::jg_sanitize_css_color(.coerce_single_str(c_raw, "#00A9E6"), fallback = "#00A9E6")
    }
    return(list(sides = sides, lowers = lowers, uppers = uppers, colors = colors))
  }

  empty
}

# ── Per-Cloud Statistics & Cousineau-Morey Within-Subject Intervals ──────────

.tukey_box_stats <- function(vals) {
  vals <- as.numeric(vals)
  vals <- vals[is.finite(vals)]
  if (length(vals) == 0L) {
    return(c(ymin = NA_real_, q1 = NA_real_, median = NA_real_, q3 = NA_real_, ymax = NA_real_))
  }
  qs <- unname(stats::quantile(vals, probs = c(0.25, 0.50, 0.75), type = 7L, names = FALSE))
  iqr <- qs[3L] - qs[1L]
  in_lo <- vals[vals >= qs[1L] - 1.5 * iqr]
  in_hi <- vals[vals <= qs[3L] + 1.5 * iqr]
  ymin <- if (length(in_lo) > 0L) min(qs[1L], min(in_lo)) else qs[1L]
  ymax <- if (length(in_hi) > 0L) max(qs[3L], max(in_hi)) else qs[3L]
  c(ymin = ymin, q1 = qs[1L], median = qs[2L], q3 = qs[3L], ymax = ymax)
}

.raincloud_combi_key <- function(p, s) paste(p, s, sep = "\x1f")

.compute_raincloud_intervals <- function(y, prim, sec, obs_ids, combis,
                                         has_primary, has_secondary,
                                         interval_option = c("ci", "se", "sd"),
                                         ci_width = 0.95) {
  interval_option <- match.arg(interval_option)
  n_tot <- length(y)
  keys <- vapply(combis, function(c_el) .raincloud_combi_key(c_el[1L], c_el[2L]), character(1L))
  obs_keys <- paste(prim, sec, sep = "\x1f")

  within_prim <- FALSE
  within_sec <- FALSE
  if (!is.null(obs_ids) && length(obs_ids) == n_tot && n_tot > 0L) {
    if (isTRUE(has_primary)) {
      by_id <- split(prim, obs_ids)
      within_prim <- any(vapply(by_id, function(v) length(unique(v)) > 1L, logical(1L)))
    }
    if (isTRUE(has_secondary)) {
      by_id_s <- split(sec, obs_ids)
      within_sec <- any(vapply(by_id_s, function(v) length(unique(v)) > 1L, logical(1L)))
    }
  }
  is_within <- isTRUE(within_prim) || isTRUE(within_sec)

  res <- list()
  if (!is_within) {
    for (k in keys) {
      arr <- y[obs_keys == k]
      n <- length(arr)
      if (n == 0L) {
        res[[k]] <- list(mean = NA_real_, sd = NA_real_, se = NA_real_, lo = NA_real_, hi = NA_real_)
        next
      }
      ms <- jaspStatsNg::js_safe_mean_and_std(arr, ddof = 1L)
      mu <- ms$mean
      sd_v <- if (n > 1L) ms$sd else NA_real_
      se_v <- if (n > 1L && is.finite(sd_v)) sd_v / sqrt(n) else NA_real_
      hw <- if (identical(interval_option, "sd")) {
        sd_v
      } else if (identical(interval_option, "se")) {
        se_v
      } else if (n > 1L && is.finite(se_v)) {
        stats::qt(0.5 + 0.5 * ci_width, df = n - 1L) * se_v
      } else {
        NA_real_
      }
      res[[k]] <- list(
        mean = mu,
        sd   = sd_v,
        se   = se_v,
        lo   = if (is.finite(hw)) mu - hw else NA_real_,
        hi   = if (is.finite(hw)) mu + hw else NA_real_
      )
    }
    return(res)
  }

  # Cousineau-Morey (2008) within-subject normalization
  between_key <- function(pv, sv) {
    parts <- character(0)
    if (isTRUE(has_primary) && !isTRUE(within_prim)) parts <- c(parts, pv)
    if (isTRUE(has_secondary) && !isTRUE(within_sec)) parts <- c(parts, sv)
    paste(parts, collapse = "\x1e")
  }
  within_key <- function(pv, sv) {
    parts <- character(0)
    if (isTRUE(has_primary) && isTRUE(within_prim)) parts <- c(parts, pv)
    if (isTRUE(has_secondary) && isTRUE(within_sec)) parts <- c(parts, sv)
    paste(parts, collapse = "\x1e")
  }

  w_cells <- unique(vapply(combis, function(c_el) within_key(c_el[1L], c_el[2L]), character(1L)))
  k_within <- max(2L, length(w_cells))
  morey_corr <- sqrt(k_within / (k_within - 1.0))

  b_keys <- vapply(seq_len(n_tot), function(i) between_key(prim[i], sec[i]), character(1L))
  subj_keys <- paste(b_keys, obs_ids, sep = "\x1d")
  subj_means <- tapply(y, subj_keys, jaspStatsNg::js_safe_mean)
  between_means <- tapply(y, b_keys, jaspStatsNg::js_safe_mean)
  y_norm <- y - as.numeric(subj_means[subj_keys]) + as.numeric(between_means[b_keys])

  for (k in keys) {
    sel <- (obs_keys == k)
    raw_arr <- y[sel]
    norm_arr <- y_norm[sel]
    n <- length(raw_arr)
    if (n == 0L) {
      res[[k]] <- list(mean = NA_real_, sd = NA_real_, se = NA_real_, lo = NA_real_, hi = NA_real_)
      next
    }
    mu <- jaspStatsNg::js_safe_mean(raw_arr)
    sd_adj <- if (n > 1L) jaspStatsNg::js_safe_std(norm_arr, ddof = 1L) * morey_corr else NA_real_
    se_adj <- if (n > 1L && is.finite(sd_adj)) sd_adj / sqrt(n) else NA_real_
    hw <- if (identical(interval_option, "sd")) {
      sd_adj
    } else if (identical(interval_option, "se")) {
      se_adj
    } else if (n > 1L && is.finite(se_adj)) {
      stats::qt(0.5 + 0.5 * ci_width, df = n - 1L) * se_adj
    } else {
      NA_real_
    }
    res[[k]] <- list(
      mean = mu,
      sd   = sd_adj,
      se   = se_adj,
      lo   = if (is.finite(hw)) mu - hw else NA_real_,
      hi   = if (is.finite(hw)) mu + hw else NA_real_
    )
  }
  res
}

# ── Per-Variable Data Preparation ────────────────────────────────────────────

.prepare_raincloud_frame <- function(sub, dv, primary_factor, secondary_factor,
                                     covariate, covariate_type_decl, observation_id) {
  df_all <- sub$to_data_frame(include_row_id = TRUE)
  n_original <- nrow(df_all)

  has_prim <- nzchar(primary_factor) && (primary_factor %in% names(df_all))
  has_sec  <- nzchar(secondary_factor) && (secondary_factor %in% names(df_all))
  has_cov  <- nzchar(covariate) && (covariate %in% names(df_all))
  has_obs  <- nzchar(observation_id) && (observation_id %in% names(df_all))

  prim_order <- if (has_prim) jaspNg::jasp_factor_levels(df_all[[primary_factor]]) else "Total"
  sec_order  <- if (has_sec) jaspNg::jasp_factor_levels(df_all[[secondary_factor]]) else "none"

  cov_is_numeric <- FALSE
  cov_order <- character(0)
  if (has_cov) {
    cov_meta <- .safe_col_meta(sub, covariate)
    cov_is_numeric <- .is_numeric_vec(df_all[[covariate]], meta = cov_meta, decl_type = covariate_type_decl)
    if (!cov_is_numeric) {
      cov_order <- jaspNg::jasp_factor_levels(df_all[[covariate]])
    }
  }

  keep_fac <- rep(TRUE, n_original)
  for (col in c(primary_factor, secondary_factor, covariate, observation_id)) {
    if (!nzchar(col) || !(col %in% names(df_all))) next
    v <- df_all[[col]]
    if (is.double(v)) {
      keep_fac <- keep_fac & !is.na(v) & is.finite(v)
    } else if (is.character(v)) {
      keep_fac <- keep_fac & !is.na(v) & nzchar(v)
    } else {
      keep_fac <- keep_fac & !is.na(v)
    }
  }
  df_fac <- df_all[keep_fac, , drop = FALSE]
  n_after_factor <- nrow(df_fac)

  dv_num <- .vec_to_numeric_float(df_fac[[dv]], meta = .safe_col_meta(sub, dv))
  ok_dv <- !is.na(dv_num) & is.finite(dv_num)
  df_clean <- df_fac[ok_dv, , drop = FALSE]
  y_vals <- dv_num[ok_dv]
  n_excluded_var <- n_after_factor - nrow(df_clean)

  row_ids   <- as.integer(df_clean[["__row_id"]])
  prim_vals <- if (has_prim) as.character(df_clean[[primary_factor]]) else rep("Total", nrow(df_clean))
  sec_vals  <- if (has_sec) as.character(df_clean[[secondary_factor]]) else rep("none", nrow(df_clean))
  obs_vals  <- if (has_obs) as.character(df_clean[[observation_id]]) else NULL

  cov_num_vals <- NULL
  cov_str_vals <- NULL
  if (has_cov) {
    if (cov_is_numeric) {
      cov_num_vals <- .vec_to_numeric_float(df_clean[[covariate]], meta = .safe_col_meta(sub, covariate))
    } else {
      cov_str_vals <- as.character(df_clean[[covariate]])
    }
  }

  # Append any observed levels not in metadata without alphabetical sorting
  extra_p <- setdiff(unique(prim_vals), prim_order)
  if (length(extra_p) > 0L) prim_order <- c(prim_order, extra_p)
  extra_s <- setdiff(unique(sec_vals), sec_order)
  if (length(extra_s) > 0L) sec_order <- c(sec_order, extra_s)

  obs_pair_keys <- unique(paste(prim_vals, sec_vals, sep = "\x1f"))
  prim_present <- prim_order[prim_order %in% unique(prim_vals)]
  sec_present  <- sec_order[sec_order %in% unique(sec_vals)]

  combis <- list()
  for (p in prim_present) {
    for (s in sec_present) {
      if (.raincloud_combi_key(p, s) %in% obs_pair_keys) {
        combis[[length(combis) + 1L]] <- c(p, s)
      }
    }
  }

  list(
    n_original     = n_original,
    n_after_factor = n_after_factor,
    n_excluded_var = n_excluded_var,
    y              = y_vals,
    row_ids        = row_ids,
    prim           = prim_vals,
    sec            = sec_vals,
    obs_ids        = obs_vals,
    cov_is_numeric = cov_is_numeric,
    cov_num        = cov_num_vals,
    cov_str        = cov_str_vals,
    cov_order      = cov_order,
    prim_levels    = prim_present,
    sec_levels     = sec_present,
    combis         = combis
  )
}

# ── Per-Variable Cached `jasp_step` Workers ──────────────────────────────────

.compute_raincloud_stats_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(sub,
           dv,
           primary_factor,
           secondary_factor,
           covariate,
           covariate_type_decl,
           observation_id,
           want_box_stats,
           want_mean,
           want_mean_interval,
           want_mean_interval_custom,
           mean_interval_option,
           mean_ci_width,
           number_of_clouds,
           custom_lowers,
           custom_uppers) {
    prep <- .prepare_raincloud_frame(
      sub, dv, primary_factor, secondary_factor, covariate, covariate_type_decl, observation_id
    )
    combis <- prep$combis
    y      <- prep$y
    prim   <- prep$prim
    sec    <- prep$sec

    if (length(y) == 0L || length(combis) == 0L) {
      return(list(
        empty              = TRUE,
        n_after_factor     = prep$n_after_factor,
        n_excluded_var     = prep$n_excluded_var,
        n_clouds           = 0L,
        rows               = list(),
        custom_interval_ok = FALSE
      ))
    }

    n_clouds <- length(combis)
    intervals <- NULL
    custom_interval_ok <- FALSE
    if (isTRUE(want_mean_interval_custom)) {
      if (as.integer(number_of_clouds) == n_clouds &&
          length(custom_lowers) >= n_clouds &&
          length(custom_uppers) >= n_clouds) {
        custom_interval_ok <- TRUE
      }
    } else if (isTRUE(want_mean_interval) || isTRUE(want_mean)) {
      intervals <- .compute_raincloud_intervals(
        y               = y,
        prim            = prim,
        sec             = sec,
        obs_ids         = prep$obs_ids,
        combis          = combis,
        has_primary     = nzchar(primary_factor),
        has_secondary   = nzchar(secondary_factor),
        interval_option = mean_interval_option,
        ci_width        = mean_ci_width
      )
    }

    rows <- list()
    prev_p <- NULL
    for (c_idx in seq_len(n_clouds)) {
      p_lvl <- combis[[c_idx]][1L]
      s_lvl <- combis[[c_idx]][2L]
      g_vals <- y[prim == p_lvl & sec == s_lvl]
      row <- list(
        primaryFactor = if (!is.null(prev_p) && identical(p_lvl, prev_p)) "" else p_lvl,
        n             = as.integer(length(g_vals))
      )
      prev_p <- p_lvl
      if (nzchar(secondary_factor)) row$secondaryFactor <- s_lvl
      if (isTRUE(want_box_stats)) {
        bs <- .tukey_box_stats(g_vals)
        row$ymin   <- unname(bs["ymin"])
        row$lower  <- unname(bs["q1"])
        row$middle <- unname(bs["median"])
        row$upper  <- unname(bs["q3"])
        row$ymax   <- unname(bs["ymax"])
      }
      if (isTRUE(want_mean)) {
        row$mean <- if (length(g_vals) > 0L) jaspStatsNg::js_safe_mean(g_vals) else NA_real_
      }
      if (isTRUE(want_mean) && isTRUE(want_mean_interval_custom)) {
        if (isTRUE(custom_interval_ok)) {
          row$lowerBound <- as.numeric(custom_lowers[c_idx])
          row$upperBound <- as.numeric(custom_uppers[c_idx])
        } else {
          row$lowerBound <- NA_real_
          row$upperBound <- NA_real_
        }
      } else if (isTRUE(want_mean) && isTRUE(want_mean_interval) && !is.null(intervals)) {
        iv <- intervals[[.raincloud_combi_key(p_lvl, s_lvl)]]
        if (identical(mean_interval_option, "ci")) {
          row$lowerBound <- iv$lo
          row$upperBound <- iv$hi
        } else if (identical(mean_interval_option, "se")) {
          row$se <- iv$se
        } else if (identical(mean_interval_option, "sd")) {
          row$sd <- iv$sd
        }
      }
      rows[[length(rows) + 1L]] <- row
    }

    list(
      empty              = FALSE,
      n_after_factor     = prep$n_after_factor,
      n_excluded_var     = prep$n_excluded_var,
      n_clouds           = n_clouds,
      rows               = rows,
      custom_interval_ok = custom_interval_ok
    )
  }

.build_raincloud_plot_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(sub,
           dv,
           primary_factor,
           secondary_factor,
           covariate,
           covariate_type_decl,
           observation_id,
           color_palette,
           covariate_palette,
           color_anyway,
           show_legend,
           horizontal,
           show_vio,
           show_box,
           show_point,
           vio_nudge,
           vio_height,
           vio_opacity,
           vio_outline,
           vio_outline_width,
           vio_smoothing,
           box_nudge,
           box_width,
           box_padding,
           box_opacity,
           box_outline,
           box_outline_width,
           point_nudge,
           point_spread,
           point_size,
           point_opacity,
           jitter,
           obs_line_opacity,
           obs_line_width,
           custom_axis_limits,
           lower_axis_limit,
           upper_axis_limit,
           show_caption,
           width_plot,
           height_plot,
           show_mean,
           mean_position,
           mean_size,
           mean_lines,
           mean_lines_opacity,
           mean_lines_width,
           mean_interval,
           mean_interval_option,
           mean_ci_width,
           mean_interval_custom,
           number_of_clouds,
           custom_sides_flag,
           custom_colors_flag,
           custom_sides_vals,
           custom_lowers,
           custom_uppers,
           custom_colors_vals) {
    prep <- .prepare_raincloud_frame(
      sub, dv, primary_factor, secondary_factor, covariate, covariate_type_decl, observation_id
    )
    combis      <- prep$combis
    prim_levels <- prep$prim_levels
    sec_levels  <- prep$sec_levels
    y           <- prep$y
    prim        <- prep$prim
    sec         <- prep$sec
    rids        <- prep$row_ids
    obs_ids     <- prep$obs_ids

    has_prim <- nzchar(primary_factor)
    has_sec  <- nzchar(secondary_factor)
    has_cov  <- nzchar(covariate)

    dv_label   <- sub$display_name(dv)
    prim_label <- if (has_prim) sub$display_name(primary_factor) else "Total"
    sec_label  <- if (has_sec) sub$display_name(secondary_factor) else ""
    cov_label  <- if (has_cov) sub$display_name(covariate) else ""

    if (length(y) == 0L || length(combis) == 0L) {
      return(list(error = sprintf("No finite observations available for '%s'.", dv_label)))
    }

    n_clouds <- length(combis)
    use_fill_color <- isTRUE(has_sec) || isTRUE(color_anyway)
    fill_is_secondary <- isTRUE(has_sec)
    fill_domain <- if (fill_is_secondary) sec_levels else prim_levels
    fill_title  <- if (fill_is_secondary) sec_label else prim_label

    use_custom_colors <- isTRUE(custom_colors_flag) && !has_sec &&
      (as.integer(number_of_clouds) == n_clouds) && (length(custom_colors_vals) >= n_clouds)
    err_custom_colors <- isTRUE(custom_colors_flag) && !has_sec && (as.integer(number_of_clouds) != n_clouds)

    fill_scale <- if (use_fill_color) {
      if (use_custom_colors) {
        jaspGraphsNg::jg_discrete_color_scale(fill_domain, custom_colors = custom_colors_vals[seq_len(n_clouds)])
      } else {
        jaspGraphsNg::jg_discrete_color_scale(fill_domain, palette_name = color_palette)
      }
    } else {
      jaspGraphsNg::vl_scale(domain = fill_domain, range = rep("#595959", max(1L, length(fill_domain))))
    }

    if (isTRUE(custom_sides_flag) && (as.integer(number_of_clouds) == n_clouds) && (length(custom_sides_vals) >= n_clouds)) {
      sides <- ifelse(custom_sides_vals[seq_len(n_clouds)] == "l", "l", "r")
      err_custom_sides <- FALSE
    } else {
      sides <- rep("r", n_clouds)
      err_custom_sides <- isTRUE(custom_sides_flag)
    }

    eff_show_box <- isTRUE(show_box) && !(isTRUE(mean_interval) || isTRUE(mean_interval_custom))
    intervals_map <- list()
    custom_interval_ok <- FALSE
    if (isTRUE(show_mean) && isTRUE(mean_interval_custom)) {
      if (as.integer(number_of_clouds) == n_clouds &&
          length(custom_lowers) >= n_clouds &&
          length(custom_uppers) >= n_clouds) {
        custom_interval_ok <- TRUE
        for (c_idx in seq_len(n_clouds)) {
          k <- .raincloud_combi_key(combis[[c_idx]][1L], combis[[c_idx]][2L])
          intervals_map[[k]] <- list(lo = as.numeric(custom_lowers[c_idx]), hi = as.numeric(custom_uppers[c_idx]))
        }
      }
    } else if (isTRUE(show_mean) && isTRUE(mean_interval)) {
      intervals_map <- .compute_raincloud_intervals(
        y               = y,
        prim            = prim,
        sec             = sec,
        obs_ids         = obs_ids,
        combis          = combis,
        has_primary     = has_prim,
        has_secondary   = has_sec,
        interval_option = mean_interval_option,
        ci_width        = mean_ci_width
      )
    }

    prim_to_idx <- stats::setNames(seq.int(0L, length.out = length(prim_levels)), prim_levels)
    sec_at_prim <- stats::setNames(vector("list", length(prim_levels)), prim_levels)
    for (p in prim_levels) sec_at_prim[[p]] <- character(0)
    for (c_el in combis) sec_at_prim[[c_el[1L]]] <- c(sec_at_prim[[c_el[1L]]], c_el[2L])

    y_span <- if (length(y) > 1L) max(y) - min(y) else 1.0
    y_jit_amp <- 0.015 * (if (is.finite(y_span) && y_span > 0.0) y_span else 1.0)

    vio_parts     <- list()
    box_parts     <- list()
    whisker_parts <- list()
    cap_parts     <- list()
    pt_parts      <- list()
    id_line_parts <- list()
    mean_parts    <- list()
    iv_cap_parts  <- list()
    all_pos_vals  <- as.numeric(seq.int(0L, length.out = length(prim_levels)))

    jaspNg::jasp_with_seed(42L, {
      for (c_idx in seq_len(n_clouds)) {
        p_lvl <- combis[[c_idx]][1L]
        s_lvl <- combis[[c_idx]][2L]
        p_idx <- unname(prim_to_idx[[p_lvl]])
        sec_list_p <- sec_at_prim[[p_lvl]]
        m_sec <- max(1L, length(sec_list_p))
        s_pos_in_prim <- match(s_lvl, sec_list_p) - 1L
        dir_sign <- if (identical(sides[c_idx], "r")) 1.0 else -1.0
        fill_grp <- if (fill_is_secondary) s_lvl else p_lvl
        cloud_id <- sprintf("%d_%s_%s", c_idx, p_lvl, s_lvl)

        dodge <- if (m_sec > 1L) {
          step <- max(0.05, min(0.28, box_width)) * (1.0 + 0.5 * min(box_padding, 1.0))
          (s_pos_in_prim - 0.5 * (m_sec - 1L)) * (step / max(1.0, m_sec * 0.55))
        } else {
          0.0
        }

        mask_indices <- which(prim == p_lvl & sec == s_lvl)
        g_vals <- y[mask_indices]
        if (length(g_vals) == 0L) next

        # 1. Half-violin KDE
        if (isTRUE(show_vio) && length(g_vals) >= 2L && (max(g_vals) - min(g_vals)) > 0.0) {
          bw <- jaspGraphsNg::jg_bw_nrd0(g_vals) * vio_smoothing
          kd <- jaspGraphsNg::jg_fft_kde(g_vals, n_grid = 128L, bw = bw, cut = 1.5)
          xg <- kd$x; dg <- kd$y
          lo_v <- min(g_vals); hi_v <- max(g_vals)
          in_r <- (xg >= lo_v) & (xg <= hi_v)
          if (sum(in_r) >= 4L) {
            xg <- xg[in_r]; dg <- dg[in_r]
          }
          pk <- max(dg)
          if (!is.finite(pk) || pk <= 0.0) pk <- 1.0
          scale_h <- max(0.05, min(0.45, 0.45 * vio_height))
          base_pos <- as.numeric(p_idx) + dir_sign * vio_nudge
          top_pos  <- base_pos + dir_sign * (dg / pk) * scale_h
          vio_parts[[length(vio_parts) + 1L]] <- data.frame(
            cloud     = rep(cloud_id, length(xg)),
            group     = rep(fill_grp, length(xg)),
            primary   = rep(p_lvl, length(xg)),
            secondary = rep(s_lvl, length(xg)),
            value     = xg,
            pos_base  = rep(base_pos, length(xg)),
            pos_top   = top_pos,
            stringsAsFactors = FALSE
          )
          all_pos_vals <- c(all_pos_vals, base_pos, base_pos + dir_sign * scale_h)
        }

        # 2. Boxplot + orthogonal whisker caps
        box_center <- as.numeric(p_idx) + dir_sign * box_nudge + dodge
        bw_half <- max(0.015, min(0.18, 0.5 * box_width / max(1.0, m_sec * 0.75)))
        if (eff_show_box) {
          bs <- .tukey_box_stats(g_vals)
          box_parts[[length(box_parts) + 1L]] <- data.frame(
            cloud     = cloud_id,
            group     = fill_grp,
            primary   = p_lvl,
            secondary = s_lvl,
            pos       = box_center,
            pos_lo    = box_center - bw_half,
            pos_hi    = box_center + bw_half,
            ymin      = unname(bs["ymin"]),
            q1        = unname(bs["q1"]),
            median    = unname(bs["median"]),
            q3        = unname(bs["q3"]),
            ymax      = unname(bs["ymax"]),
            stringsAsFactors = FALSE
          )
          whisker_parts[[length(whisker_parts) + 1L]] <- data.frame(
            group = c(fill_grp, fill_grp),
            pos   = c(box_center, box_center),
            v_lo  = c(unname(bs["ymin"]), unname(bs["q3"])),
            v_hi  = c(unname(bs["q1"]), unname(bs["ymax"])),
            stringsAsFactors = FALSE
          )
          cap_half <- bw_half * 0.75
          cap_parts[[length(cap_parts) + 1L]] <- data.frame(
            group = c(fill_grp, fill_grp),
            p_lo  = c(box_center - cap_half, box_center - cap_half),
            p_hi  = c(box_center + cap_half, box_center + cap_half),
            val   = c(unname(bs["ymin"]), unname(bs["ymax"])),
            stringsAsFactors = FALSE
          )
          all_pos_vals <- c(all_pos_vals, box_center - bw_half, box_center + bw_half)
        }

        # 3. Points & observation ID connecting lines
        pt_nudge_eff <- if (isTRUE(custom_sides_flag)) 0.0 else -point_nudge
        pt_center <- as.numeric(p_idx) + pt_nudge_eff
        if (isTRUE(show_point)) {
          n_m <- length(mask_indices)
          jit_x <- if (point_spread > 0.0) stats::runif(n_m, -point_spread, point_spread) else numeric(n_m)
          jit_y <- if (isTRUE(jitter)) stats::runif(n_m, -y_jit_amp, y_jit_amp) else numeric(n_m)
          all_pos_vals <- c(all_pos_vals, pt_center - point_spread, pt_center + point_spread)
          px <- pt_center + jit_x
          py <- g_vals + jit_y
          pt_df_c <- data.frame(
            `_row_id` = as.integer(rids[mask_indices]),
            group     = rep(fill_grp, n_m),
            primary   = rep(p_lvl, n_m),
            secondary = rep(s_lvl, n_m),
            pos       = px,
            value     = py,
            raw_value = g_vals,
            check.names = FALSE,
            stringsAsFactors = FALSE
          )
          if (has_cov) {
            if (isTRUE(prep$cov_is_numeric) && !is.null(prep$cov_num)) {
              pt_df_c$cov <- as.numeric(prep$cov_num[mask_indices])
            } else if (!is.null(prep$cov_str)) {
              pt_df_c$cov <- as.character(prep$cov_str[mask_indices])
            }
          }
          pt_parts[[length(pt_parts) + 1L]] <- pt_df_c
          if (!is.null(obs_ids) && has_prim) {
            id_line_parts[[length(id_line_parts) + 1L]] <- data.frame(
              obs_id      = as.character(obs_ids[mask_indices]),
              primary_idx = rep(as.integer(p_idx), n_m),
              group       = rep(fill_grp, n_m),
              pos         = px,
              value       = py,
              stringsAsFactors = FALSE
            )
          }
        }

        # 4. Mean & Mean Interval
        if (isTRUE(show_mean)) {
          mu <- jaspStatsNg::js_safe_mean(g_vals)
          mean_pos <- if (identical(mean_position, "likeBox")) box_center else as.numeric(p_idx)
          iv <- intervals_map[[.raincloud_combi_key(p_lvl, s_lvl)]]
          iv_lo <- if (!is.null(iv) && is.finite(iv$lo)) iv$lo else NA_real_
          iv_hi <- if (!is.null(iv) && is.finite(iv$hi)) iv$hi else NA_real_
          mean_parts[[length(mean_parts) + 1L]] <- data.frame(
            group       = fill_grp,
            primary     = p_lvl,
            primary_idx = as.integer(p_idx),
            secondary   = s_lvl,
            pos         = mean_pos,
            mean        = mu,
            lo          = iv_lo,
            hi          = iv_hi,
            stringsAsFactors = FALSE
          )
          if (is.finite(iv_lo) && is.finite(iv_hi)) {
            cap_h <- max(0.02, min(0.15, 0.5 * box_width))
            iv_cap_parts[[length(iv_cap_parts) + 1L]] <- data.frame(
              group = c(fill_grp, fill_grp),
              p_lo  = c(mean_pos - cap_h, mean_pos - cap_h),
              p_hi  = c(mean_pos + cap_h, mean_pos + cap_h),
              val   = c(iv_lo, iv_hi),
              stringsAsFactors = FALSE
            )
          }
          all_pos_vals <- c(all_pos_vals, mean_pos)
        }
      }
    })

    pos_lo <- min(-0.5, min(all_pos_vals) - 0.12)
    pos_hi <- max(length(prim_levels) - 0.5, max(all_pos_vals) + 0.12)
    pos_scale <- jaspGraphsNg::vl_scale(domain = c(pos_lo, pos_hi), zero = FALSE)

    grp_axis <- if (has_prim) {
      tick_vals <- seq.int(0L, length.out = length(prim_levels))
      jaspGraphsNg::vl_axis(
        values    = tick_vals,
        labelExpr = jaspGraphsNg::jg_build_label_expr(prim_levels),
        grid      = FALSE,
        title     = prim_label
      )
    } else {
      jaspGraphsNg::vl_axis(values = numeric(0), labels = FALSE, ticks = FALSE, grid = FALSE, title = prim_label)
    }

    warning_axis_limits <- FALSE
    if (isTRUE(custom_axis_limits) && is.finite(lower_axis_limit) && is.finite(upper_axis_limit) && upper_axis_limit > lower_axis_limit) {
      val_scale <- jaspGraphsNg::vl_scale(domain = c(lower_axis_limit, upper_axis_limit), zero = FALSE)
      warning_axis_limits <- (min(y) < lower_axis_limit) || (max(y) > upper_axis_limit)
    } else {
      val_scale <- jaspGraphsNg::vl_scale(zero = FALSE)
    }

    want_fill_legend <- isTRUE(use_fill_color) && (isTRUE(fill_is_secondary) || isTRUE(show_legend))
    fill_legend <- if (want_fill_legend) jaspGraphsNg::vl_legend(title = fill_title) else NULL

    make_fill_enc <- function() {
      if (isTRUE(use_fill_color)) {
        jaspGraphsNg::vl_n("group", title = fill_title, sort = fill_domain, scale = fill_scale, legend = fill_legend)
      } else {
        jaspGraphsNg::vl_value("#7F7F7F")
      }
    }
    make_color_enc <- function() {
      if (isTRUE(use_fill_color)) {
        jaspGraphsNg::vl_n("group", title = fill_title, sort = fill_domain, scale = fill_scale, legend = fill_legend)
      } else {
        jaspGraphsNg::vl_value("#222222")
      }
    }
    make_stroke_enc <- function(outline_mode) {
      if (identical(outline_mode, "none")) return(jaspGraphsNg::vl_value(NULL))
      if (identical(outline_mode, "black") || !isTRUE(use_fill_color)) return(jaspGraphsNg::vl_value("#222222"))
      jaspGraphsNg::vl_n("group", title = fill_title, sort = fill_domain, scale = fill_scale, legend = fill_legend)
    }
    make_pos_enc <- function(field, with_axis = FALSE) {
      if (isTRUE(with_axis)) {
        jaspGraphsNg::vl_q(field, axis = grp_axis, scale = pos_scale, title = prim_label)
      } else {
        jaspGraphsNg::vl_q(field, scale = pos_scale, title = prim_label)
      }
    }
    make_val_enc <- function(field) {
      jaspGraphsNg::vl_q(field, scale = val_scale, title = dv_label)
    }

    layers <- list()
    axis_attached <- FALSE

    # Layer 1: ID connecting lines
    if (length(id_line_parts) > 0L && obs_line_opacity > 0.0) {
      id_df <- do.call(rbind, id_line_parts)
      id_df <- id_df[order(id_df$obs_id, id_df$primary_idx), , drop = FALSE]
      col_id <- if (isTRUE(fill_is_secondary) && !has_cov) make_color_enc() else jaspGraphsNg::vl_value("#444444")
      ch_id <- jaspGraphsNg::vl_chart(id_df) |>
        jaspGraphsNg::vl_mark_line(opacity = obs_line_opacity, strokeWidth = max(0.5, obs_line_width), clip = TRUE)
      if (isTRUE(horizontal)) {
        ch_id <- ch_id |> jaspGraphsNg::vl_encode(
          x      = make_val_enc("value"),
          y      = make_pos_enc("pos", with_axis = !axis_attached),
          detail = jaspGraphsNg::vl_n("obs_id"),
          order  = jaspGraphsNg::vl_q("primary_idx"),
          color  = col_id
        )
      } else {
        ch_id <- ch_id |> jaspGraphsNg::vl_encode(
          x      = make_pos_enc("pos", with_axis = !axis_attached),
          y      = make_val_enc("value"),
          detail = jaspGraphsNg::vl_n("obs_id"),
          order  = jaspGraphsNg::vl_q("primary_idx"),
          color  = col_id
        )
      }
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- ch_id
    }

    # Layer 2: Half-violin area + separate outline line (VL6 Rule #5)
    if (length(vio_parts) > 0L) {
      vio_df <- do.call(rbind, vio_parts)
      ol_col <- if (identical(vio_outline, "black") || !isTRUE(use_fill_color)) {
        jaspGraphsNg::vl_value("#222222")
      } else if (!has_cov) {
        make_color_enc()
      } else {
        jaspGraphsNg::vl_value("#444444")
      }

      if (isTRUE(horizontal)) {
        layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(vio_df) |>
          jaspGraphsNg::vl_mark_area(opacity = vio_opacity, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x      = make_val_enc("value"),
            y      = make_pos_enc("pos_base", with_axis = !axis_attached),
            y2     = jaspGraphsNg::vl_field("pos_top"),
            detail = jaspGraphsNg::vl_n("cloud"),
            fill   = make_fill_enc()
          )
        axis_attached <- TRUE
        if (!identical(vio_outline, "none") && vio_outline_width > 0.0) {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(vio_df) |>
            jaspGraphsNg::vl_mark_line(strokeWidth = max(0.5, vio_outline_width), clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x      = make_val_enc("value"),
              y      = make_pos_enc("pos_top", with_axis = FALSE),
              detail = jaspGraphsNg::vl_n("cloud"),
              order  = jaspGraphsNg::vl_q("value"),
              color  = ol_col
            )
        }
      } else {
        layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(vio_df) |>
          jaspGraphsNg::vl_mark_area(orient = "horizontal", opacity = vio_opacity, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x      = make_pos_enc("pos_base", with_axis = !axis_attached),
            x2     = jaspGraphsNg::vl_field("pos_top"),
            y      = make_val_enc("value"),
            detail = jaspGraphsNg::vl_n("cloud"),
            fill   = make_fill_enc()
          )
        axis_attached <- TRUE
        if (!identical(vio_outline, "none") && vio_outline_width > 0.0) {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(vio_df) |>
            jaspGraphsNg::vl_mark_line(strokeWidth = max(0.5, vio_outline_width), clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x      = make_pos_enc("pos_top", with_axis = FALSE),
              y      = make_val_enc("value"),
              detail = jaspGraphsNg::vl_n("cloud"),
              order  = jaspGraphsNg::vl_q("value"),
              color  = ol_col
            )
        }
      }
    }

    # Layer 3: Boxplot (whisker stems, caps, IQR rect, median rule)
    if (length(box_parts) > 0L) {
      box_df <- do.call(rbind, box_parts)
      wh_df  <- do.call(rbind, whisker_parts)
      cap_df <- do.call(rbind, cap_parts)
      b_lw <- max(0.6, box_outline_width)
      use_box_color <- identical(box_outline, "colorPalette") && isTRUE(use_fill_color) && !has_cov
      box_stroke_val <- if (use_box_color) make_color_enc() else jaspGraphsNg::vl_value("#222222")

      if (!identical(box_outline, "none")) {
        if (isTRUE(horizontal)) {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(wh_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = b_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_val_enc("v_lo"),
              x2    = jaspGraphsNg::vl_field("v_hi"),
              y     = make_pos_enc("pos", with_axis = !axis_attached),
              color = box_stroke_val
            )
          axis_attached <- TRUE
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cap_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = b_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_val_enc("val"),
              y     = make_pos_enc("p_lo", with_axis = FALSE),
              y2    = jaspGraphsNg::vl_field("p_hi"),
              color = box_stroke_val
            )
        } else {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(wh_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = b_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_pos_enc("pos", with_axis = !axis_attached),
              y     = make_val_enc("v_lo"),
              y2    = jaspGraphsNg::vl_field("v_hi"),
              color = box_stroke_val
            )
          axis_attached <- TRUE
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(cap_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = b_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_pos_enc("p_lo", with_axis = FALSE),
              x2    = jaspGraphsNg::vl_field("p_hi"),
              y     = make_val_enc("val"),
              color = box_stroke_val
            )
        }
      }

      box_tooltips <- list(
        jaspGraphsNg::vl_tooltip("primary:N", title = prim_label),
        jaspGraphsNg::vl_tooltip("q1:Q", format = ".3f", title = "25th Percentile"),
        jaspGraphsNg::vl_tooltip("median:Q", format = ".3f", title = "Median"),
        jaspGraphsNg::vl_tooltip("q3:Q", format = ".3f", title = "75th Percentile")
      )
      if (has_sec) {
        box_tooltips <- append(box_tooltips, list(jaspGraphsNg::vl_tooltip("secondary:N", title = sec_label)), after = 1L)
      }

      rect_stroke <- if (identical(box_outline, "none")) {
        NULL
      } else if (!has_cov || identical(box_outline, "black")) {
        make_stroke_enc(box_outline)
      } else {
        jaspGraphsNg::vl_value("#222222")
      }
      med_col <- if (!identical(box_outline, "none")) box_stroke_val else jaspGraphsNg::vl_value("#222222")

      if (isTRUE(horizontal)) {
        rect_ch <- jaspGraphsNg::vl_chart(box_df) |>
          jaspGraphsNg::vl_mark_rect(opacity = box_opacity, strokeWidth = if (!identical(box_outline, "none")) b_lw else 0, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x       = make_val_enc("q1"),
            x2      = jaspGraphsNg::vl_field("q3"),
            y       = make_pos_enc("pos_lo", with_axis = !axis_attached),
            y2      = jaspGraphsNg::vl_field("pos_hi"),
            fill    = make_fill_enc(),
            stroke  = rect_stroke,
            tooltip = box_tooltips
          )
        med_ch <- jaspGraphsNg::vl_chart(box_df) |>
          jaspGraphsNg::vl_mark_rule(strokeWidth = max(1.5, b_lw + 0.8), clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x     = make_val_enc("median"),
            y     = make_pos_enc("pos_lo", with_axis = FALSE),
            y2    = jaspGraphsNg::vl_field("pos_hi"),
            color = med_col
          )
      } else {
        rect_ch <- jaspGraphsNg::vl_chart(box_df) |>
          jaspGraphsNg::vl_mark_rect(opacity = box_opacity, strokeWidth = if (!identical(box_outline, "none")) b_lw else 0, clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x       = make_pos_enc("pos_lo", with_axis = !axis_attached),
            x2      = jaspGraphsNg::vl_field("pos_hi"),
            y       = make_val_enc("q1"),
            y2      = jaspGraphsNg::vl_field("q3"),
            fill    = make_fill_enc(),
            stroke  = rect_stroke,
            tooltip = box_tooltips
          )
        med_ch <- jaspGraphsNg::vl_chart(box_df) |>
          jaspGraphsNg::vl_mark_rule(strokeWidth = max(1.5, b_lw + 0.8), clip = TRUE) |>
          jaspGraphsNg::vl_encode(
            x     = make_pos_enc("pos_lo", with_axis = FALSE),
            x2    = jaspGraphsNg::vl_field("pos_hi"),
            y     = make_val_enc("median"),
            color = med_col
          )
      }
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- rect_ch
      layers[[length(layers) + 1L]] <- med_ch
    }

    # Layer 4: Raw observation points with `_row_id` + `jasp_select`
    if (length(pt_parts) > 0L) {
      pt_df <- do.call(rbind, pt_parts)
      pt_area <- max(8.0, min(200.0, as.numeric(point_size)^2 * 6.0))
      pt_tooltips <- list(
        jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
        jaspGraphsNg::vl_tooltip("primary:N", title = prim_label),
        jaspGraphsNg::vl_tooltip("raw_value:Q", format = ".3f", title = dv_label)
      )
      if (has_sec) {
        pt_tooltips <- append(pt_tooltips, list(jaspGraphsNg::vl_tooltip("secondary:N", title = sec_label)), after = 2L)
      }
      if (has_cov) {
        pt_tooltips[[length(pt_tooltips) + 1L]] <- if (isTRUE(prep$cov_is_numeric)) {
          jaspGraphsNg::vl_tooltip("cov:Q", format = ".3f", title = cov_label)
        } else {
          jaspGraphsNg::vl_tooltip("cov:N", title = cov_label)
        }
      }

      pt_col <- if (has_cov) {
        if (isTRUE(prep$cov_is_numeric)) {
          scheme <- jaspGraphsNg::jg_resolve_continuous_scheme(covariate_palette)
          jaspGraphsNg::vl_q("cov", title = cov_label, scale = jaspGraphsNg::vl_scale(scheme = scheme),
                             legend = jaspGraphsNg::vl_legend(title = cov_label))
        } else {
          obs_cov <- unique(prep$cov_str %||% character(0))
          cov_dom <- prep$cov_order[prep$cov_order %in% obs_cov]
          extra_c <- setdiff(obs_cov, cov_dom)
          if (length(extra_c) > 0L) cov_dom <- c(cov_dom, extra_c)
          jaspGraphsNg::vl_n(
            "cov",
            title  = cov_label,
            sort   = cov_dom,
            scale  = jaspGraphsNg::jg_discrete_color_scale(cov_dom, palette_name = covariate_palette),
            legend = jaspGraphsNg::vl_legend(title = cov_label)
          )
        }
      } else if (isTRUE(use_fill_color)) {
        make_color_enc()
      } else {
        jaspGraphsNg::vl_value("#333333")
      }

      pt_op <- jaspGraphsNg::vl_cond("jasp_select", max(0.05, point_opacity), max(0.04, point_opacity * 0.25))
      pt_ch <- jaspGraphsNg::vl_chart(pt_df) |>
        jaspGraphsNg::vl_mark_circle(size = pt_area, clip = TRUE)
      if (isTRUE(horizontal)) {
        pt_ch <- pt_ch |> jaspGraphsNg::vl_encode(
          x       = make_val_enc("value"),
          y       = make_pos_enc("pos", with_axis = !axis_attached),
          color   = pt_col,
          opacity = pt_op,
          tooltip = pt_tooltips
        )
      } else {
        pt_ch <- pt_ch |> jaspGraphsNg::vl_encode(
          x       = make_pos_enc("pos", with_axis = !axis_attached),
          y       = make_val_enc("value"),
          color   = pt_col,
          opacity = pt_op,
          tooltip = pt_tooltips
        )
      }
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- pt_ch |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    }

    # Layer 5: Mean lines, mean intervals, and mean diamond markers
    if (length(mean_parts) > 0L) {
      mean_df <- do.call(rbind, mean_parts)
      if (isTRUE(mean_lines) && length(prim_levels) > 1L) {
        ml_col <- if (has_sec && !has_cov) make_color_enc() else jaspGraphsNg::vl_value("#222222")
        ml_ch <- jaspGraphsNg::vl_chart(mean_df) |>
          jaspGraphsNg::vl_mark_line(opacity = mean_lines_opacity, strokeWidth = max(0.8, mean_lines_width), clip = TRUE)
        if (isTRUE(horizontal)) {
          ml_ch <- ml_ch |> jaspGraphsNg::vl_encode(
            x      = make_val_enc("mean"),
            y      = make_pos_enc("pos", with_axis = !axis_attached),
            order  = jaspGraphsNg::vl_q("primary_idx"),
            detail = if (has_sec) jaspGraphsNg::vl_n("secondary") else NULL,
            color  = ml_col
          )
        } else {
          ml_ch <- ml_ch |> jaspGraphsNg::vl_encode(
            x      = make_pos_enc("pos", with_axis = !axis_attached),
            y      = make_val_enc("mean"),
            order  = jaspGraphsNg::vl_q("primary_idx"),
            detail = if (has_sec) jaspGraphsNg::vl_n("secondary") else NULL,
            color  = ml_col
          )
        }
        axis_attached <- TRUE
        layers[[length(layers) + 1L]] <- ml_ch
      }

      iv_ok <- is.finite(mean_df$lo) & is.finite(mean_df$hi)
      if (any(iv_ok)) {
        iv_df <- mean_df[iv_ok, , drop = FALSE]
        iv_lw <- max(1.0, box_outline_width)
        iv_col <- if (isTRUE(use_fill_color) && !has_cov) make_color_enc() else jaspGraphsNg::vl_value("#222222")
        if (isTRUE(horizontal)) {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(iv_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = iv_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_val_enc("lo"),
              x2    = jaspGraphsNg::vl_field("hi"),
              y     = make_pos_enc("pos", with_axis = !axis_attached),
              color = iv_col
            )
          axis_attached <- TRUE
          if (length(iv_cap_parts) > 0L) {
            layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(do.call(rbind, iv_cap_parts)) |>
              jaspGraphsNg::vl_mark_rule(strokeWidth = iv_lw, clip = TRUE) |>
              jaspGraphsNg::vl_encode(
                x     = make_val_enc("val"),
                y     = make_pos_enc("p_lo", with_axis = FALSE),
                y2    = jaspGraphsNg::vl_field("p_hi"),
                color = iv_col
              )
          }
        } else {
          layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(iv_df) |>
            jaspGraphsNg::vl_mark_rule(strokeWidth = iv_lw, clip = TRUE) |>
            jaspGraphsNg::vl_encode(
              x     = make_pos_enc("pos", with_axis = !axis_attached),
              y     = make_val_enc("lo"),
              y2    = jaspGraphsNg::vl_field("hi"),
              color = iv_col
            )
          axis_attached <- TRUE
          if (length(iv_cap_parts) > 0L) {
            layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(do.call(rbind, iv_cap_parts)) |>
              jaspGraphsNg::vl_mark_rule(strokeWidth = iv_lw, clip = TRUE) |>
              jaspGraphsNg::vl_encode(
                x     = make_pos_enc("p_lo", with_axis = FALSE),
                x2    = jaspGraphsNg::vl_field("p_hi"),
                y     = make_val_enc("val"),
                color = iv_col
              )
          }
        }
      }

      m_area <- max(36.0, min(320.0, as.numeric(mean_size)^2 * 3.5))
      m_fill <- if (isTRUE(use_fill_color)) make_fill_enc() else jaspGraphsNg::vl_value("#111111")
      m_tt <- list(
        jaspGraphsNg::vl_tooltip("primary:N", title = prim_label),
        jaspGraphsNg::vl_tooltip("mean:Q", format = ".3f", title = "Mean")
      )
      m_ch <- jaspGraphsNg::vl_chart(mean_df) |>
        jaspGraphsNg::vl_mark_point(shape = "diamond", filled = TRUE, size = m_area, opacity = 1.0, clip = TRUE)
      if (isTRUE(horizontal)) {
        m_ch <- m_ch |> jaspGraphsNg::vl_encode(
          x       = make_val_enc("mean"),
          y       = make_pos_enc("pos", with_axis = !axis_attached),
          fill    = m_fill,
          tooltip = m_tt
        )
      } else {
        m_ch <- m_ch |> jaspGraphsNg::vl_encode(
          x       = make_pos_enc("pos", with_axis = !axis_attached),
          y       = make_val_enc("mean"),
          fill    = m_fill,
          tooltip = m_tt
        )
      }
      axis_attached <- TRUE
      layers[[length(layers) + 1L]] <- m_ch
    }

    if (length(layers) == 0L) {
      return(list(error = sprintf("No cloud elements selected to display for '%s'.", dv_label)))
    }

    chart <- jaspGraphsNg::vl_layer(layers) |>
      jaspGraphsNg::vl_properties(width = as.integer(width_plot), height = as.integer(height_plot))
    if (has_cov) {
      chart <- chart |>
        jaspGraphsNg::vl_resolve_scale(fill = "shared", color = "independent") |>
        jaspGraphsNg::vl_resolve_legend(fill = "shared", color = "independent")
    } else {
      chart <- chart |>
        jaspGraphsNg::vl_resolve_scale(fill = "shared", color = "shared") |>
        jaspGraphsNg::vl_resolve_legend(fill = "shared", color = "shared")
    }

    caption_parts <- character(0)
    if (isTRUE(show_caption)) {
      if (prep$n_excluded_var > 0L) {
        caption_parts <- c(caption_parts, sprintf("Not shown are %d observations due to missing data.", prep$n_excluded_var))
      }
      if (isTRUE(mean_interval_custom)) {
        if (isTRUE(custom_interval_ok)) {
          caption_parts <- c(caption_parts, "Interval around mean is custom.")
        } else {
          caption_parts <- c(caption_parts, "Warning: Specified number of clouds does not match clouds in plot for custom interval.")
        }
      } else if (isTRUE(show_mean) && isTRUE(mean_interval)) {
        if (identical(mean_interval_option, "se")) {
          caption_parts <- c(caption_parts, "Interval around mean represents \u00b1 1 standard error.")
        } else if (identical(mean_interval_option, "sd")) {
          caption_parts <- c(caption_parts, "Interval around mean represents \u00b1 1 standard deviation.")
        } else {
          caption_parts <- c(caption_parts, sprintf("Interval around mean represents %g%% confidence interval.", mean_ci_width * 100))
        }
      }
      if (isTRUE(jitter)) {
        caption_parts <- c(caption_parts, "Points are slightly jittered from their true values.")
      }
      if (isTRUE(warning_axis_limits)) {
        caption_parts <- c(caption_parts, "Warning: Some observations lie outside the custom axis limits and are clipped.")
      }
      if (isTRUE(err_custom_sides)) {
        caption_parts <- c(caption_parts, "Warning: Specified number of clouds does not match clouds in plot; reverted to default 'R' orientation.")
      }
      if (isTRUE(err_custom_colors)) {
        caption_parts <- c(caption_parts, "Warning: Specified number of clouds does not match clouds in plot; ignoring custom colors.")
      }
    }

    list(
      chart   = chart,
      caption = if (length(caption_parts) > 0L) paste(caption_parts, collapse = " ") else NULL,
      width   = as.integer(width_plot),
      height  = as.integer(height_plot)
    )
  }

# ── Main `jasp_analysis` Entry Point ─────────────────────────────────────────

#' Raincloud Plots analysis (`jaspDescriptivesNg`).
#' @export
raincloudPlots <- jaspNg::jasp_analysis(
  "raincloudPlots",
  options    = RaincloudPlotsOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  dvs <- opts$dependent_variables
  prim_fac <- opts$primary_factor %||% ""
  sec_fac  <- opts$secondary_factor %||% ""
  cov_var  <- opts$covariate %||% ""
  obs_var  <- opts$observation_id %||% ""

  ready <- length(dvs) > 0L && (!nzchar(obs_var) || nzchar(prim_fac))
  if (!ready) {
    if (nzchar(obs_var) && !nzchar(prim_fac)) {
      report$callout(
        id      = "raincloud_id_requires_primary",
        content = "Assign a Primary Factor to connect observations by ID.",
        level   = "info",
        title   = "Raincloud Plots"
      )
    } else if (isTRUE(opts$table)) {
      cols <- list(jaspNg::jasp_col("primaryFactor", "Primary Factor", "string"))
      if (nzchar(sec_fac)) cols[[length(cols) + 1L]] <- jaspNg::jasp_col("secondaryFactor", "Secondary Factor", "string")
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("n", "N", "int")
      if (isTRUE(opts$table_box_statistics)) {
        cols <- c(cols, list(
          jaspNg::jasp_col("ymin", "Lower Whisker", "number"),
          jaspNg::jasp_col("lower", "25th Percentile", "number"),
          jaspNg::jasp_col("middle", "Median", "number"),
          jaspNg::jasp_col("upper", "75th Percentile", "number"),
          jaspNg::jasp_col("ymax", "Upper Whisker", "number")
        ))
      }
      report$table(id = "raincloud_stats_preview", title = "Statistics", columns = cols, rows = list())
    }
    return(report)
  }

  ct <- .parse_raincloud_custom_table(opts$customization_table)
  cov_type_decl <- jaspNg::jasp_qml_type(opts, "covariate", default = "") %||% ""
  vio_sm <- .normalize_smoothing(opts$vio_smoothing, default = 1.0)

  eff_custom_sides  <- if (isTRUE(opts$custom_sides)) ct$sides else character(0)
  eff_custom_lowers <- if (isTRUE(opts$mean_interval_custom)) ct$lowers else numeric(0)
  eff_custom_uppers <- if (isTRUE(opts$mean_interval_custom)) ct$uppers else numeric(0)
  eff_custom_colors <- if (isTRUE(opts$custom_colors) && !nzchar(sec_fac)) ct$colors else character(0)
  eff_n_clouds <- if (isTRUE(opts$custom_sides) || isTRUE(opts$mean_interval_custom) ||
                      (isTRUE(opts$custom_colors) && !nzchar(sec_fac))) {
    as.integer(opts$number_of_clouds)
  } else {
    0L
  }

  extra_cols <- c(prim_fac, sec_fac, cov_var, obs_var)
  extra_cols <- extra_cols[nzchar(extra_cols)]

  # Loop over dependentVariables OUTSIDE jasp_step() with per-variable projection for CAS granularity
  for (v_idx in seq_along(dvs)) {
    jaspNg::jasp_check_cancelled()
    dv <- dvs[v_idx]
    proj_cols <- unique(c(dv, extra_cols))
    sub <- data$select(proj_cols)
    dv_disp <- data$display_name(dv)
    plot_id <- jaspNg::jasp_safe_slug_id("raincloud_plot", dv_disp, v_idx - 1L)

    out <- .build_raincloud_plot_step(
      sub                  = sub,
      dv                   = dv,
      primary_factor       = prim_fac,
      secondary_factor     = sec_fac,
      covariate            = cov_var,
      covariate_type_decl  = cov_type_decl,
      observation_id       = obs_var,
      color_palette        = opts$color_palette,
      covariate_palette    = if (nzchar(cov_var)) opts$covariate_palette else "",
      color_anyway         = opts$color_anyway,
      show_legend          = opts$show_legend,
      horizontal           = opts$horizontal,
      show_vio             = opts$show_vio,
      show_box             = opts$show_box,
      show_point           = opts$show_point,
      vio_nudge            = opts$vio_nudge,
      vio_height           = opts$vio_height,
      vio_opacity          = opts$vio_opacity,
      vio_outline          = opts$vio_outline,
      vio_outline_width    = opts$vio_outline_width,
      vio_smoothing        = vio_sm,
      box_nudge            = opts$box_nudge,
      box_width            = opts$box_width,
      box_padding          = opts$box_padding,
      box_opacity          = opts$box_opacity,
      box_outline          = opts$box_outline,
      box_outline_width    = opts$box_outline_width,
      point_nudge          = opts$point_nudge,
      point_spread         = opts$point_spread,
      point_size           = opts$point_size,
      point_opacity        = opts$point_opacity,
      jitter               = opts$jitter,
      obs_line_opacity     = if (nzchar(obs_var)) opts$observation_id_line_opacity else 0.0,
      obs_line_width       = if (nzchar(obs_var)) opts$observation_id_line_width else 0.0,
      custom_axis_limits   = opts$custom_axis_limits,
      lower_axis_limit     = if (isTRUE(opts$custom_axis_limits)) opts$lower_axis_limit else 0.0,
      upper_axis_limit     = if (isTRUE(opts$custom_axis_limits)) opts$upper_axis_limit else 0.0,
      show_caption         = opts$show_caption,
      width_plot           = opts$width_plot,
      height_plot          = opts$height_plot,
      show_mean            = opts$mean,
      mean_position        = if (isTRUE(opts$mean)) opts$mean_position else "likeBox",
      mean_size            = if (isTRUE(opts$mean)) opts$mean_size else 0.0,
      mean_lines           = if (isTRUE(opts$mean)) isTRUE(opts$mean_lines) else FALSE,
      mean_lines_opacity   = if (isTRUE(opts$mean) && isTRUE(opts$mean_lines)) opts$mean_lines_opacity else 0.0,
      mean_lines_width     = if (isTRUE(opts$mean) && isTRUE(opts$mean_lines)) opts$mean_lines_width else 0.0,
      mean_interval        = if (isTRUE(opts$mean)) isTRUE(opts$mean_interval) else FALSE,
      mean_interval_option = if (isTRUE(opts$mean) && isTRUE(opts$mean_interval)) opts$mean_interval_option else "ci",
      mean_ci_width        = if (isTRUE(opts$mean) && isTRUE(opts$mean_interval) && identical(opts$mean_interval_option, "ci")) opts$mean_ci_width else 0.95,
      mean_interval_custom = if (isTRUE(opts$mean)) isTRUE(opts$mean_interval_custom) else FALSE,
      number_of_clouds     = eff_n_clouds,
      custom_sides_flag    = opts$custom_sides,
      custom_colors_flag   = isTRUE(opts$custom_colors) && !nzchar(sec_fac),
      custom_sides_vals    = eff_custom_sides,
      custom_lowers        = eff_custom_lowers,
      custom_uppers        = eff_custom_uppers,
      custom_colors_vals   = eff_custom_colors
    )

    if (!is.null(out$error)) {
      report$callout(id = paste0(plot_id, "_err"), content = out$error, level = "warning", title = dv_disp)
    } else {
      report$plot(
        id            = plot_id,
        title         = dv_disp,
        spec_or_chart = out$chart,
        caption       = out$caption,
        width         = out$width,
        height        = out$height
      )
    }
  }

  # Optional per-variable statistics tables (also per-variable CAS cached)
  if (isTRUE(opts$table)) {
    for (v_idx in seq_along(dvs)) {
      jaspNg::jasp_check_cancelled()
      dv <- dvs[v_idx]
      proj_cols <- unique(c(dv, extra_cols))
      sub <- data$select(proj_cols)
      dv_disp <- data$display_name(dv)
      tbl_id <- jaspNg::jasp_safe_slug_id("raincloud_stats", dv_disp, v_idx - 1L)

      st <- .compute_raincloud_stats_step(
        sub                       = sub,
        dv                        = dv,
        primary_factor            = prim_fac,
        secondary_factor          = sec_fac,
        covariate                 = cov_var,
        covariate_type_decl       = cov_type_decl,
        observation_id            = obs_var,
        want_box_stats            = opts$table_box_statistics,
        want_mean                 = opts$mean,
        want_mean_interval        = if (isTRUE(opts$mean)) isTRUE(opts$mean_interval) else FALSE,
        want_mean_interval_custom = if (isTRUE(opts$mean)) isTRUE(opts$mean_interval_custom) else FALSE,
        mean_interval_option      = if (isTRUE(opts$mean) && isTRUE(opts$mean_interval)) opts$mean_interval_option else "ci",
        mean_ci_width             = if (isTRUE(opts$mean) && isTRUE(opts$mean_interval) && identical(opts$mean_interval_option, "ci")) opts$mean_ci_width else 0.95,
        number_of_clouds          = eff_n_clouds,
        custom_lowers             = eff_custom_lowers,
        custom_uppers             = eff_custom_uppers
      )

      cols <- list(jaspNg::jasp_col("primaryFactor", "Primary Factor", "string"))
      if (nzchar(sec_fac)) cols[[length(cols) + 1L]] <- jaspNg::jasp_col("secondaryFactor", "Secondary Factor", "string")
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("n", "N", "int")
      if (isTRUE(opts$table_box_statistics)) {
        cols <- c(cols, list(
          jaspNg::jasp_col("ymin", "Lower Whisker", "number"),
          jaspNg::jasp_col("lower", "25th Percentile", "number"),
          jaspNg::jasp_col("middle", "Median", "number"),
          jaspNg::jasp_col("upper", "75th Percentile", "number"),
          jaspNg::jasp_col("ymax", "Upper Whisker", "number")
        ))
      }
      if (isTRUE(opts$mean)) {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("mean", "Mean", "number")
      }
      if (isTRUE(opts$mean) && (isTRUE(opts$mean_interval) || isTRUE(opts$mean_interval_custom)) &&
          (isTRUE(opts$mean_interval_custom) || identical(opts$mean_interval_option, "ci"))) {
        over <- if (isTRUE(opts$mean_interval_custom)) {
          "Custom Interval"
        } else {
          sprintf("%g%% CI for Mean", opts$mean_ci_width * 100)
        }
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("lowerBound", "Lower", "number", overtitle = over)
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("upperBound", "Upper", "number", overtitle = over)
      } else if (isTRUE(opts$mean) && isTRUE(opts$mean_interval) && identical(opts$mean_interval_option, "se")) {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("se", "Standard Error", "number")
      } else if (isTRUE(opts$mean) && isTRUE(opts$mean_interval) && identical(opts$mean_interval_option, "sd")) {
        cols[[length(cols) + 1L]] <- jaspNg::jasp_col("sd", "Standard Deviation", "number")
      }

      fn_parts <- sprintf("N_Total = %d.", st$n_after_factor)
      if (st$n_excluded_var > 0L) {
        fn_parts <- c(fn_parts, sprintf("This excludes %d observations due to missing data.", st$n_excluded_var))
      }
      if (isTRUE(opts$mean) && isTRUE(opts$mean_interval_custom)) {
        fn_parts <- c(fn_parts, "Interval around mean is custom.")
      } else if (isTRUE(opts$mean) && isTRUE(opts$mean_interval) && identical(opts$mean_interval_option, "ci")) {
        fn_parts <- c(fn_parts, sprintf("Interval around mean represents %g%% confidence interval.", opts$mean_ci_width * 100))
      }

      report$table(
        id        = tbl_id,
        title     = dv_disp,
        columns   = cols,
        rows      = st$rows,
        footnotes = list(jaspNg::jasp_footnote(id = paste0(tbl_id, "_note"), text = paste(fn_parts, collapse = " ")))
      )
    }
  }

  report
}
