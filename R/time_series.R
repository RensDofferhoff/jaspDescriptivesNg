# NEO JASP Time Series Descriptives (`DescriptivesTimeSeries`) — R NG port of Official `jaspDescriptives`.
# 1:1 parity with `DescriptivesTimeSeriesForm.qml` and Python `jasp_descriptives/time_series.py`.

DescriptivesTimeSeriesOptions <- jaspNg::jasp_options(
  dependent                     = jaspNg::opt_var(default = NULL),
  time                          = jaspNg::opt_var(default = NULL),
  descriptives_table_transposed = jaspNg::opt_bool(default = FALSE),
  # Filtering
  filter                        = jaspNg::opt_bool(default = FALSE),
  filter_by                     = jaspNg::opt_enum(c("row", "time", "date"), default = "row"),
  row_start                     = jaspNg::opt_any(default = 1L),
  row_end                       = jaspNg::opt_any(default = 100L),
  time_start                    = jaspNg::opt_any(default = 1.0),
  time_end                      = jaspNg::opt_any(default = 100.0),
  date_start                    = jaspNg::opt_string(default = ""),
  date_end                      = jaspNg::opt_string(default = ""),
  # Time series plot
  time_series_plot              = jaspNg::opt_bool(default = TRUE),
  time_series_plot_type         = jaspNg::opt_enum(c("points", "line", "both"), default = "both"),
  time_series_plot_distribution = jaspNg::opt_enum(c("density", "histogram", "none"), default = "none"),
  # Lag plot
  lag_plot                      = jaspNg::opt_bool(default = FALSE),
  lag_plot_lag                  = jaspNg::opt_int(default = 1L, min = 1L),
  lag_plot_regression_line      = jaspNg::opt_bool(default = TRUE),
  lag_plot_regression_type      = jaspNg::opt_enum(c("smooth", "linear"), default = "smooth"),
  lag_plot_regression_ci        = jaspNg::opt_bool(default = TRUE),
  lag_plot_regression_ci_level  = jaspNg::opt_ci(default = 0.95),
  # ACF
  acf                           = jaspNg::opt_bool(default = FALSE),
  acf_na_action                 = jaspNg::opt_enum(c("listwise", "longest"), default = "listwise"),
  acf_max_lag                   = jaspNg::opt_int(default = 10L, min = 1L),
  acf_zero_lag                  = jaspNg::opt_bool(default = FALSE),
  acf_ci                        = jaspNg::opt_bool(default = TRUE),
  acf_ci_level                  = jaspNg::opt_ci(default = 0.95),
  acf_ci_type                   = jaspNg::opt_enum(c("whiteNoise", "movingAverage"), default = "whiteNoise"),
  # PACF
  pacf                          = jaspNg::opt_bool(default = FALSE),
  pacf_na_action                = jaspNg::opt_enum(c("listwise", "longest"), default = "listwise"),
  pacf_max_lag                  = jaspNg::opt_int(default = 10L, min = 1L),
  pacf_ci                       = jaspNg::opt_bool(default = TRUE),
  pacf_ci_level                 = jaspNg::opt_ci(default = 0.95),
  # Wrapper sizing
  plot_width                    = jaspNg::opt_int(default = 480L, min = 100L, max = 2400L),
  plot_height                   = jaspNg::opt_int(default = 320L, min = 100L, max = 2400L)
)

.TS_STAT_DEFS <- list(
  list(key = "valid",   label = "Valid",                  type = "int"),
  list(key = "missing", label = "Missing",                type = "int"),
  list(key = "mean",    label = "Mean",                   type = "number"),
  list(key = "sd",      label = "Std. Deviation",         type = "number"),
  list(key = "var",     label = "Variance",               type = "number"),
  list(key = "range",   label = "Range",                  type = "number"),
  list(key = "min",     label = "Minimum",                type = "number"),
  list(key = "max",     label = "Maximum",                type = "number"),
  list(key = "start",   label = "Start",                  type = "number"),
  list(key = "end",     label = "End",                    type = "number"),
  list(key = "ar",      label = "Lag 1 Autocorrelation",  type = "number")
)

.ts_complete_series <- function(y, missing_values = c("listwise", "longest")) {
  missing_values <- match.arg(missing_values)
  arr <- as.numeric(y)
  n_total <- length(arr)
  if (any(is.infinite(arr))) {
    return(list(
      y       = numeric(0),
      indices = integer(0),
      error   = "The series contains infinite values. Resolve these values before calculating this output.",
      note    = NULL
    ))
  }
  obs_mask <- !is.na(arr)
  obs_idx <- which(obs_mask)
  if (length(obs_idx) == 0L) {
    return(list(
      y       = numeric(0),
      indices = integer(0),
      error   = "The selected series contains no observed values.",
      note    = NULL
    ))
  }

  if (length(obs_idx) == n_total) {
    indices <- seq_len(n_total)
  } else if (identical(missing_values, "listwise")) {
    indices <- obs_idx
  } else {
    best_start <- 1L
    best_len <- 0L
    cur_start <- 1L
    cur_len <- 0L
    for (i in seq_len(n_total)) {
      if (isTRUE(obs_mask[i])) {
        if (cur_len == 0L) cur_start <- i
        cur_len <- cur_len + 1L
        if (cur_len > best_len) {
          best_start <- cur_start
          best_len <- cur_len
        }
      } else {
        cur_len <- 0L
      }
    }
    indices <- if (best_len > 0L) seq.int(best_start, best_start + best_len - 1L) else integer(0)
  }

  if (length(indices) < 2L) {
    return(list(
      y       = numeric(0),
      indices = integer(0),
      error   = "The selected observations contain fewer than two values. Select a range with more observed values.",
      note    = NULL
    ))
  }
  vals <- arr[indices]
  if (all(vals == vals[1L]) || (max(vals) - min(vals)) == 0.0) {
    return(list(
      y       = numeric(0),
      indices = integer(0),
      error   = "The selected observations contain no variation. This calculation requires varying observations.",
      note    = NULL
    ))
  }

  note <- NULL
  if (length(indices) != n_total) {
    if (identical(missing_values, "listwise")) {
      note <- sprintf(
        "Missing observations were omitted for this calculation (%d of %d observations retained), so the remaining observations are treated as consecutive time steps and any internal gaps are ignored.",
        length(indices), n_total
      )
    } else {
      note <- sprintf(
        "This calculation uses %d of %d observation steps: steps %d to %d in analysis order. The data and saved values are unchanged.",
        length(indices), n_total, indices[1L], indices[length(indices)]
      )
    }
  }
  list(y = vals, indices = indices, error = NULL, note = note)
}

.ts_bartlett_bounds <- function(r_pos, n, ci_level = 0.95) {
  r_arr <- as.numeric(r_pos)
  if (length(r_arr) == 0L) return(numeric(0))
  z <- stats::qnorm(0.5 + 0.5 * ci_level)
  prec_sq <- if (length(r_arr) == 1L) {
    0.0
  } else {
    c(0.0, cumsum(r_arr[-length(r_arr)]^2))
  }
  z * sqrt((1.0 + 2.0 * prec_sq) / as.double(n))
}

.ts_scale_for_acf <- function(y) {
  mu <- jaspStatsNg::js_safe_mean(y)
  d <- y - mu
  sc <- max(abs(d))
  if (!is.finite(sc) || sc == 0.0) return(NULL)
  d / sc
}

.ts_semantic_header <- function(meta, title) {
  if (is.null(meta) || !is.list(meta)) return(title)
  sem <- tolower(trimws(as.character(meta$semantic %||% "")[1L]))
  dt  <- tolower(trimws(as.character(meta$data_type %||% "")[1L]))
  if (sem %in% c("currency", "percent", "unit", "fixed", "scientific") || dt %in% c("duration", "time", "time64")) {
    ax <- jaspGraphsNg::vl_axis_format_for_meta(meta, title = title)
    if (!is.null(ax$title) && nzchar(ax$title)) return(as.character(ax$title))
  }
  title
}

# ── Cached `jasp_step` Workers ───────────────────────────────────────────────

.prepare_time_series_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(sub,
           dependent,
           time_col,
           do_filter,
           filter_by,
           row_start_raw,
           row_end_raw,
           time_start_raw,
           time_end_raw,
           date_start_raw,
           date_end_raw) {
    df <- sub$to_data_frame(include_row_id = TRUE)
    n <- nrow(df)
    if (n == 0L) {
      return(list(empty = TRUE, notes = list(), error = NULL))
    }

    dep_meta <- .safe_col_meta(sub, dependent)
    y_vec <- .vec_to_numeric_float(df[[dependent]], meta = dep_meta)
    base_rids <- as.integer(df[["__row_id"]])
    row_nums <- base_rids + 1L

    notes <- list()
    time_fallback <- FALSE
    is_date <- FALSE

    has_time <- !is.null(time_col) && nzchar(time_col) && (time_col %in% names(df))
    if (has_time) {
      interp <- jaspNg::jasp_parse_time_axis(df[[time_col]])
    } else {
      interp <- list(
        t                = as.double(seq_len(n)),
        is_date          = FALSE,
        status           = "row",
        affected_rows    = integer(0),
        reason           = NULL,
        date_conventions = character(0)
      )
    }

    t_vals <- as.double(interp$t)
    status <- as.character(interp$status)

    if (status %in% c("invalid", "ambiguous")) {
      time_fallback <- TRUE
      reason <- interp$reason %||% ""
      msg <- if (identical(reason, "yearMonth")) {
        paste0(
          "Warning: Time could represent decimal numbers or year.month dates, giving conflicting orders or ties. ",
          "Time was ignored, and the analysis used spreadsheet row order. Use a numeric (Scale) variable for ",
          "decimal indices, or dates in year-month-day order (YYYY-MM-DD). Leave Time empty to use spreadsheet row order."
        )
      } else if (identical(reason, "missing")) {
        paste0(
          "Warning: Time contains missing or non-finite values. Time was ignored, and the analysis used spreadsheet ",
          "row order. Select a complete numeric variable or one containing complete, unambiguous dates, or leave ",
          "Time empty to use spreadsheet row order."
        )
      } else if (identical(reason, "inconsistent")) {
        paste0(
          "Warning: Time contains inconsistent day/month ordering. Time was ignored, and the analysis used ",
          "spreadsheet row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for ",
          "1 October 2020, or leave Time empty to use spreadsheet row order."
        )
      } else if (identical(status, "ambiguous")) {
        paste0(
          "Warning: The date format in Time is ambiguous. Time was ignored, and the analysis used spreadsheet ",
          "row order. Use dates in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for 1 October 2020, ",
          "or leave Time empty to use spreadsheet row order."
        )
      } else {
        paste0(
          "Warning: The selected Time variable contains values that cannot be interpreted as numbers or dates. ",
          "Time was ignored, and the analysis used spreadsheet row order. Select a numeric variable or one ",
          "containing unambiguous dates, or leave Time empty to use spreadsheet row order."
        )
      }
      affected <- as.integer(interp$affected_rows)
      if (length(affected) > 0L && length(affected) < n) {
        sample_rows <- paste(row_nums[affected[seq_len(min(5L, length(affected)))]], collapse = ", ")
        msg <- sprintf("%s Affected spreadsheet rows (first few): %s.", msg, sample_rows)
      }
      notes[[length(notes) + 1L]] <- list(
        id    = "time_warning",
        title = "Warning: Time ignored",
        level = "warning",
        text  = msg
      )
    } else if (status %in% c("numeric", "date")) {
      is_date <- identical(status, "date")
      convs <- as.character(interp$date_conventions)
      if (length(convs) > 0L) {
        desc_map <- c(
          ymd = "year-month-day (YYYY-MM-DD), for example 2020-01-10 as 10 January 2020",
          dmy = "day-month-year (DD-MM-YYYY), for example 10-01-2020 as 10 January 2020",
          mdy = "month-day-year (MM-DD-YYYY), for example 01-10-2020 as 10 January 2020"
        )
        desc_parts <- unname(desc_map[convs[convs %in% names(desc_map)]])
        desc_txt <- paste(desc_parts, collapse = "; ")
        note_txt <- if (length(convs) == 1L) {
          sprintf("Time was interpreted in %s.", desc_txt)
        } else {
          sprintf("Dates in Time were interpreted using these date orders: %s.", desc_txt)
        }
        notes[[length(notes) + 1L]] <- list(
          id    = "time_interpretation",
          title = "Date interpretation",
          level = "info",
          text  = note_txt
        )
      }

      if (length(unique(t_vals)) < length(t_vals)) {
        notes[[length(notes) + 1L]] <- list(
          id    = "time_ties",
          title = "Repeated time values",
          level = "info",
          text  = paste0(
            "Time contains repeated values. Spreadsheet row order is retained within tied values. ",
            "Tied observations are analysed as successive steps in that order."
          )
        )
      }

      if (n >= 2L && any(diff(t_vals) < 0.0)) {
        ord <- order(t_vals, seq_len(n))
        t_vals    <- t_vals[ord]
        y_vec     <- y_vec[ord]
        row_nums  <- row_nums[ord]
        base_rids <- base_rids[ord]
        notes[[length(notes) + 1L]] <- list(
          id    = "time_sorting",
          title = "Time ordering",
          level = "info",
          text  = "Observations were sorted by Time for this analysis."
        )
      }
    }

    if (isTRUE(do_filter)) {
      end_exclusive <- FALSE
      if (identical(filter_by, "row")) {
        f_vals <- as.double(row_nums)
        rs_u <- jaspNg::jasp_unwrap_scalar(row_start_raw)
        re_u <- jaspNg::jasp_unwrap_scalar(row_end_raw)
        if (is.null(rs_u) || length(rs_u) == 0L || identical(trimws(as.character(rs_u)[1L]), "")) {
          start_v <- min(f_vals)
        } else {
          start_v <- suppressWarnings(as.numeric(rs_u)[1L])
          if (is.na(start_v) || !is.finite(start_v)) {
            return(list(empty = TRUE, notes = notes, error = "Filter limits must be valid, finite values."))
          }
        }
        if (is.null(re_u) || length(re_u) == 0L || identical(trimws(as.character(re_u)[1L]), "")) {
          end_v <- max(f_vals)
        } else {
          end_v <- suppressWarnings(as.numeric(re_u)[1L])
          if (is.na(end_v) || !is.finite(end_v)) {
            return(list(empty = TRUE, notes = notes, error = "Filter limits must be valid, finite values."))
          }
        }
      } else {
        if (isTRUE(time_fallback) || !isTRUE(has_time)) {
          return(list(
            empty = TRUE,
            notes = notes,
            error = paste0(
              "Filtering by Time requires a usable numeric or date variable assigned to Time. ",
              "Select an appropriate Time variable, choose Row number to filter spreadsheet rows, ",
              "or disable filtering."
            )
          ))
        }
        f_vals <- t_vals
        if (identical(filter_by, "time")) {
          if (isTRUE(is_date)) {
            return(list(
              empty = TRUE,
              notes = notes,
              error = paste0(
                "The selected Time variable contains dates. Choose Date to filter it, ",
                "or assign a numeric variable to Time."
              )
            ))
          }
          ts_u <- jaspNg::jasp_unwrap_scalar(time_start_raw)
          te_u <- jaspNg::jasp_unwrap_scalar(time_end_raw)
          if (is.null(ts_u) || length(ts_u) == 0L || identical(trimws(as.character(ts_u)[1L]), "")) {
            start_v <- min(f_vals)
          } else {
            start_v <- suppressWarnings(as.numeric(ts_u)[1L])
            if (is.na(start_v) || !is.finite(start_v)) {
              return(list(empty = TRUE, notes = notes, error = "Filter limits must be valid, finite values."))
            }
          }
          if (is.null(te_u) || length(te_u) == 0L || identical(trimws(as.character(te_u)[1L]), "")) {
            end_v <- max(f_vals)
          } else {
            end_v <- suppressWarnings(as.numeric(te_u)[1L])
            if (is.na(end_v) || !is.finite(end_v)) {
              return(list(empty = TRUE, notes = notes, error = "Filter limits must be valid, finite values."))
            }
          }
        } else {
          if (!isTRUE(is_date)) {
            return(list(
              empty = TRUE,
              notes = notes,
              error = "Assign a date variable to Time, or choose Time index to filter the selected numeric variable."
            ))
          }
          start_v <- min(f_vals)
          end_v <- max(f_vals)
          ds <- trimws(.coerce_single_str(date_start_raw, ""))
          de <- trimws(.coerce_single_str(date_end_raw, ""))
          if (nzchar(ds)) {
            p_s <- jaspNg::jasp_parse_time_axis(ds, strict_date = TRUE)
            if (!identical(p_s$status, "date") || length(p_s$t) != 1L) {
              return(list(
                empty = TRUE,
                notes = notes,
                error = paste0(
                  "Enter Start in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for ",
                  "1 October 2020. For a specific time, use YYYY-MM-DD HH:MM:SS."
                )
              ))
            }
            start_v <- as.double(p_s$t[1L])
          }
          if (nzchar(de)) {
            p_e <- jaspNg::jasp_parse_time_axis(de, strict_date = TRUE)
            if (!identical(p_e$status, "date") || length(p_e$t) != 1L) {
              return(list(
                empty = TRUE,
                notes = notes,
                error = paste0(
                  "Enter End in year-month-day order (YYYY-MM-DD), for example 2020-10-01 for ",
                  "1 October 2020. For a specific time, use YYYY-MM-DD HH:MM:SS."
                )
              ))
            }
            end_v <- as.double(p_e$t[1L])
            end_exclusive <- !grepl("[T ]", de, perl = TRUE)
            if (isTRUE(end_exclusive)) {
              end_v <- end_v + 86400.0
            }
          }
        }
      }

      if (!is.finite(start_v) || !is.finite(end_v)) {
        return(list(empty = TRUE, notes = notes, error = "Filter limits must be valid, finite values."))
      }
      if (end_v < start_v || (isTRUE(end_exclusive) && end_v == start_v)) {
        return(list(
          empty = TRUE,
          notes = notes,
          error = "The 'End' value of the filter should be larger/later than the 'Start' value."
        ))
      }

      sel_idx <- which(f_vals >= start_v & (if (isTRUE(end_exclusive)) f_vals < end_v else f_vals <= end_v))
      if (length(sel_idx) == 0L) {
        err <- if (identical(filter_by, "time")) {
          sprintf(
            "No observations have Time values between %g and %g. The selected Time variable ranges from %g to %g. Adjust the limits, or choose Row number to filter spreadsheet rows.",
            start_v, end_v, min(f_vals), max(f_vals)
          )
        } else if (identical(filter_by, "date")) {
          sprintf(
            "No observations have dates within the selected range. The selected Time variable ranges from %s to %s (UTC). Adjust the date limits, or choose Row number to filter spreadsheet rows.",
            jaspNg::jasp_format_time_value(min(f_vals), is_date = TRUE, format = "display"),
            jaspNg::jasp_format_time_value(max(f_vals), is_date = TRUE, format = "display")
          )
        } else {
          "The selected filter contains no observations. Adjust the filter limits."
        }
        return(list(empty = TRUE, notes = notes, error = err))
      }

      if (identical(filter_by, "row") && isTRUE(has_time) && !isTRUE(time_fallback) &&
          length(sel_idx) >= 2L && any(diff(sel_idx) != 1L)) {
        notes[[length(notes) + 1L]] <- list(
          id    = "time_filter_warning",
          title = "Warning: Filtering",
          level = "warning",
          text  = paste0(
            "Warning: The selected spreadsheet rows skip observations within Time order. ",
            "The selected observations are analysed as successive steps. ",
            "Use a Time or date filter to select a continuous block in Time order."
          )
        )
      }

      t_vals    <- t_vals[sel_idx]
      y_vec     <- y_vec[sel_idx]
      row_nums  <- row_nums[sel_idx]
      base_rids <- base_rids[sel_idx]
    }

    list(
      empty     = (length(y_vec) == 0L),
      error     = NULL,
      notes     = notes,
      y         = y_vec,
      t         = t_vals,
      is_date   = is_date,
      row_nums  = row_nums,
      base_rids = base_rids
    )
  }

.compute_ts_descriptives_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(y_vec) {
    arr <- as.numeric(y_vec)
    n_total <- length(arr)
    valid_arr <- arr[!is.na(arr)]
    n_valid <- length(valid_arr)
    n_missing <- n_total - n_valid

    if (n_valid == 0L) {
      return(list(
        valid = 0L, missing = as.integer(n_missing),
        mean = NA_real_, sd = NA_real_, var = NA_real_,
        range = NA_real_, min = NA_real_, max = NA_real_,
        start = NA_real_, end = NA_real_, ar = NA_real_
      ))
    }

    min_y <- min(valid_arr)
    max_y <- max(valid_arr)
    has_inf <- any(is.infinite(valid_arr))
    ms <- if (!has_inf) jaspStatsNg::js_safe_mean_and_std(valid_arr, ddof = 1L) else list(mean = NA_real_, sd = NA_real_)
    mean_y <- ms$mean
    sd_y <- if (n_valid >= 2L && !has_inf) ms$sd else NA_real_
    var_y <- if (n_valid >= 2L && !has_inf) jaspStatsNg::js_safe_var(valid_arr, ddof = 1L) else NA_real_
    range_y <- if (is.finite(min_y) && is.finite(max_y)) max_y - min_y else NA_real_
    start_y <- valid_arr[1L]
    end_y <- valid_arr[n_valid]

    ar1 <- NA_real_
    if (n_total >= 3L) {
      y_curr <- arr[-1L]
      y_prev <- arr[-n_total]
      ok <- is.finite(y_curr) & is.finite(y_prev)
      if (sum(ok) >= 2L) {
        ar1 <- jaspStatsNg::js_safe_cor(y_curr[ok], y_prev[ok], method = "pearson")
      }
    }

    list(
      valid   = as.integer(n_valid),
      missing = as.integer(n_missing),
      mean    = as.numeric(mean_y),
      sd      = as.numeric(sd_y),
      var     = as.numeric(var_y),
      range   = as.numeric(range_y),
      min     = as.numeric(min_y),
      max     = as.numeric(max_y),
      start   = as.numeric(start_y),
      end     = as.numeric(end_y),
      ar      = as.numeric(ar1)
    )
  }

.build_ts_plot_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(y_vec,
           t_vec,
           base_rids,
           is_date,
           y_label,
           x_label,
           plot_type,
           distribution,
           width = 660L,
           height = 320L,
           time_meta = NULL,
           dep_meta = NULL) {
    if (sum(is.finite(y_vec)) < 1L) {
      return(list(error = sprintf("No finite observations to plot for '%s'.", y_label)))
    }
    chart <- jaspGraphsNg::jg_time_series(
      t            = t_vec,
      y            = y_vec,
      row_ids      = base_rids,
      is_date      = isTRUE(is_date),
      time_meta    = time_meta,
      y_meta       = dep_meta,
      x_label      = x_label,
      y_label      = y_label,
      plot_type    = plot_type,
      distribution = distribution,
      selectable   = TRUE,
      width        = as.integer(width),
      height       = as.integer(height)
    )
    list(chart = chart, width = as.integer(width), height = as.integer(height))
  }

.build_lag_plot_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(y_vec,
           base_rids,
           y_label,
           lag,
           add_regression,
           regression_type,
           add_ci,
           ci_level,
           width = 440L,
           height = 380L,
           dep_meta = NULL) {
    n <- length(y_vec)
    lag_i <- as.integer(lag)
    if (lag_i >= n) {
      return(list(error = sprintf(
        "The specified lag, %d, is too large given the %d observations in the data. Please choose a smaller lag.",
        lag_i, n
      )))
    }
    idx_curr <- seq.int(lag_i + 1L, n)
    idx_lag  <- idx_curr - lag_i
    x_raw <- y_vec[idx_lag]
    y_raw <- y_vec[idx_curr]
    ok <- is.finite(x_raw) & is.finite(y_raw)
    if (sum(ok) < 2L) {
      return(list(error = sprintf("Fewer than 2 complete lagged pairs available at lag %d.", lag_i)))
    }
    x_vals <- x_raw[ok]
    y_vals <- y_raw[ok]
    rids   <- base_rids[idx_curr[ok]]

    smoother_xy <- NULL
    if (isTRUE(add_regression)) {
      fit <- .fit_smoother_1d(
        x_vals, y_vals,
        method   = if (identical(regression_type, "linear")) "lm" else "loess",
        ci_level = ci_level
      )
      if (!is.null(fit)) {
        smoother_xy <- if (isTRUE(add_ci)) {
          list(fit$x, fit$y, fit$lo, fit$hi)
        } else {
          list(fit$x, fit$y)
        }
      }
    }

    chart <- jaspGraphsNg::jg_lag_plot(
      x_lag       = x_vals,
      y_curr      = y_vals,
      lag         = lag_i,
      y_title     = y_label,
      smoother_xy = smoother_xy,
      row_ids     = rids,
      selectable  = TRUE,
      y_meta      = dep_meta,
      width       = as.integer(width),
      height      = as.integer(height)
    )
    list(chart = chart, width = as.integer(width), height = as.integer(height))
  }

.build_acf_pacf_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(y_vec,
           kind = c("ACF", "PACF"),
           max_lag,
           zero_lag,
           show_ci,
           ci_level,
           ci_type,
           missing_values,
           width = 480L,
           height = 320L) {
    kind <- match.arg(kind)
    prep <- .ts_complete_series(y_vec, missing_values = missing_values)
    if (!is.null(prep$error)) {
      return(list(error = prep$error, note = NULL))
    }

    y <- prep$y
    n_used <- length(y)
    eff_lag <- min(max(1L, as.integer(max_lag)), n_used - 1L)
    y_scaled <- .ts_scale_for_acf(y)
    if (is.null(y_scaled)) {
      return(list(
        error = "Autocorrelation could not be calculated for the selected observations. Select a longer complete range with varying values.",
        note  = NULL
      ))
    }

    if (identical(kind, "ACF")) {
      acf_obj <- stats::acf(y_scaled, lag.max = eff_lag, plot = FALSE)
      lags_all <- as.integer(round(as.numeric(acf_obj$lag)))
      vals_all <- as.numeric(acf_obj$acf)
      if (!all(is.finite(vals_all))) {
        return(list(
          error = "Autocorrelation could not be calculated for the selected observations. Select a longer complete range with varying values.",
          note  = NULL
        ))
      }
      pos_mask <- lags_all > 0L
      pos_lags <- lags_all[pos_mask]
      pos_vals <- vals_all[pos_mask]
      if (isTRUE(zero_lag)) {
        lags <- lags_all
        vals <- vals_all
      } else {
        lags <- pos_lags
        vals <- pos_vals
      }
    } else {
      pacf_obj <- stats::pacf(y_scaled, lag.max = eff_lag, plot = FALSE)
      lags <- as.integer(round(as.numeric(pacf_obj$lag)))
      vals <- as.numeric(pacf_obj$acf)
      if (length(vals) == 0L || !all(is.finite(vals))) {
        return(list(
          error = "Autocorrelation could not be calculated for the selected observations. Select a longer complete range with varying values.",
          note  = NULL
        ))
      }
      pos_lags <- lags
      pos_vals <- vals
    }

    eff_ci_type <- if (identical(kind, "PACF")) "whiteNoise" else ci_type
    band_lags <- numeric(0)
    band_upper <- numeric(0)
    band_lower <- numeric(0)
    if (isTRUE(show_ci) && length(lags) > 0L) {
      if (identical(eff_ci_type, "whiteNoise")) {
        bound <- stats::qnorm(0.5 + 0.5 * ci_level) / sqrt(as.double(n_used))
        band_lags  <- as.numeric(lags)
        band_upper <- rep(bound, length(band_lags))
        band_lower <- rep(-bound, length(band_lags))
      } else {
        se_pos <- .ts_bartlett_bounds(pos_vals, n_used, ci_level)
        band_lags  <- as.numeric(pos_lags)
        band_upper <- se_pos
        band_lower <- -se_pos
      }
    }

    has_band <- isTRUE(show_ci) && length(band_lags) > 0L
    chart <- jaspGraphsNg::jg_acf_pacf(
      lags     = lags,
      values   = vals,
      ci_upper = if (has_band) band_upper else NULL,
      ci_lower = if (has_band) band_lower else NULL,
      ci_lags  = if (has_band) band_lags else NULL,
      y_title  = kind,
      show_ci  = has_band,
      style    = "stem",
      width    = as.integer(width),
      height   = as.integer(height)
    )

    list(
      chart      = chart,
      note       = prep$note,
      lags       = as.integer(lags),
      values     = as.numeric(vals),
      band_lags  = band_lags,
      band_upper = band_upper,
      band_lower = band_lower,
      width      = as.integer(width),
      height     = as.integer(height)
    )
  }

# ── Main `jasp_analysis` Entry Point ─────────────────────────────────────────

#' Time Series Descriptives analysis (`jaspDescriptivesNg`).
#' @export
DescriptivesTimeSeries <- jaspNg::jasp_analysis(
  "DescriptivesTimeSeries",
  options    = DescriptivesTimeSeriesOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  dep <- opts$dependent
  if (is.null(dep) || !nzchar(dep)) {
    if (!isTRUE(opts$descriptives_table_transposed)) {
      report$table(
        id      = "ts_descriptives",
        title   = "Descriptive Statistics",
        columns = list(jaspNg::jasp_col("stat", "", "string")),
        rows    = lapply(.TS_STAT_DEFS, function(sd_item) list(stat = sd_item$label))
      )
    } else {
      cols <- c(
        list(jaspNg::jasp_col("variable", "", "string")),
        lapply(.TS_STAT_DEFS, function(sd_item) jaspNg::jasp_col(sd_item$key, sd_item$label, sd_item$type))
      )
      report$table(
        id      = "ts_descriptives",
        title   = "Descriptive Statistics",
        columns = cols,
        rows    = list()
      )
    }
    return(report)
  }

  time_col <- if (!is.null(opts$time) && nzchar(opts$time)) opts$time else ""
  proj_cols <- unique(c(dep, if (nzchar(time_col)) time_col))
  sub <- data$select(proj_cols)
  dep_disp  <- data$display_name(dep)
  time_disp <- if (nzchar(time_col)) data$display_name(time_col) else "t"

  dep_meta_raw  <- .safe_col_meta(data, dep)
  time_meta_raw <- if (nzchar(time_col)) .safe_col_meta(data, time_col) else NULL

  dep_sem <- tolower(trimws(as.character(dep_meta_raw$semantic %||% "")[1L]))
  dep_dt  <- tolower(trimws(as.character(dep_meta_raw$data_type %||% "")[1L]))
  dep_meta_pass <- if (!is.null(dep_meta_raw) &&
                       (dep_sem %in% c("currency", "percent", "unit", "fixed", "scientific") ||
                        dep_dt %in% c("duration", "time", "time64"))) {
    dep_meta_raw
  } else {
    NULL
  }

  time_dt <- tolower(trimws(as.character(time_meta_raw$data_type %||% "")[1L]))
  time_meta_pass <- if (!is.null(time_meta_raw) && time_dt %in% c("date", "date32", "date64", "datetime", "timestamp")) {
    time_meta_raw
  } else {
    NULL
  }

  dep_fmt_spec <- if (!is.null(dep_meta_raw) &&
                      (dep_sem %in% c("currency", "percent", "unit") || identical(dep_dt, "duration"))) {
    jaspNg::jasp_format_spec_from_meta(dep_meta_raw)
  } else {
    NULL
  }

  do_filter <- isTRUE(opts$filter)
  f_by <- if (do_filter) opts$filter_by else "row"

  prep <- .prepare_time_series_step(
    sub            = sub,
    dependent      = dep,
    time_col       = time_col,
    do_filter      = do_filter,
    filter_by      = f_by,
    row_start_raw  = if (do_filter && identical(f_by, "row")) opts$row_start else "",
    row_end_raw    = if (do_filter && identical(f_by, "row")) opts$row_end else "",
    time_start_raw = if (do_filter && identical(f_by, "time")) opts$time_start else "",
    time_end_raw   = if (do_filter && identical(f_by, "time")) opts$time_end else "",
    date_start_raw = if (do_filter && identical(f_by, "date")) opts$date_start else "",
    date_end_raw   = if (do_filter && identical(f_by, "date")) opts$date_end else ""
  )

  for (note in prep$notes %||% list()) {
    report$callout(
      id      = note$id,
      content = note$text,
      level   = note$level %||% "info",
      title   = note$title
    )
  }

  if (!is.null(prep$error)) {
    report$callout(
      id      = "ts_filter_error",
      content = prep$error,
      level   = "error",
      title   = "Time Series Descriptives"
    )
    return(report)
  }

  if (isTRUE(prep$empty)) {
    report$callout(
      id      = "ts_empty",
      content = "No observations available for Time Series Descriptives.",
      level   = "warning",
      title   = "Time Series Descriptives"
    )
    return(report)
  }

  y_vec     <- prep$y
  t_vec     <- prep$t
  is_date   <- isTRUE(prep$is_date)
  base_rids <- prep$base_rids

  # 1. Descriptive Statistics Table
  stats_out <- .compute_ts_descriptives_step(y_vec)
  value_scale_keys <- c("mean", "sd", "range", "min", "max", "start", "end")
  dep_col_header <- .ts_semantic_header(dep_meta_pass, dep_disp)

  if (!isTRUE(opts$descriptives_table_transposed)) {
    report$table(
      id      = "ts_descriptives",
      title   = "Descriptive Statistics",
      columns = list(
        jaspNg::jasp_col("stat", "", "string"),
        jaspNg::jasp_col("val", dep_col_header, "number")
      ),
      rows    = lapply(.TS_STAT_DEFS, function(sd_item) {
        list(stat = sd_item$label, val = stats_out[[sd_item$key]])
      })
    )
  } else {
    cols_nt <- c(
      list(jaspNg::jasp_col("variable", "", "string")),
      lapply(.TS_STAT_DEFS, function(sd_item) {
        jaspNg::jasp_col(
          key         = sd_item$key,
          label       = sd_item$label,
          type        = sd_item$type,
          format_spec = if (!is.null(dep_fmt_spec) && (sd_item$key %in% value_scale_keys)) dep_fmt_spec else NULL
        )
      })
    )
    row_nt <- list(variable = dep_disp)
    for (sd_item in .TS_STAT_DEFS) row_nt[[sd_item$key]] <- stats_out[[sd_item$key]]
    report$table(
      id      = "ts_descriptives",
      title   = "Descriptive Statistics",
      columns = cols_nt,
      rows    = list(row_nt)
    )
  }

  # 2. Time Series Plot
  if (isTRUE(opts$time_series_plot)) {
    ts_out <- .build_ts_plot_step(
      y_vec        = y_vec,
      t_vec        = t_vec,
      base_rids    = base_rids,
      is_date      = is_date,
      y_label      = dep_disp,
      x_label      = if (nzchar(time_col)) time_disp else "t",
      plot_type    = opts$time_series_plot_type,
      distribution = opts$time_series_plot_distribution,
      width        = 660L,
      height       = 320L,
      time_meta    = time_meta_pass,
      dep_meta     = dep_meta_pass
    )
    if (!is.null(ts_out$error)) {
      report$callout(id = "ts_plot_err", content = ts_out$error, level = "warning", title = "Time Series Plot")
    } else {
      report$plot(
        id            = "ts_plot",
        title         = "Time Series Plot",
        spec_or_chart = ts_out$chart,
        width         = ts_out$width,
        height        = ts_out$height
      )
    }
  }

  # 3. Lag Plot
  if (isTRUE(opts$lag_plot)) {
    reg_on <- isTRUE(opts$lag_plot_regression_line)
    lag_out <- .build_lag_plot_step(
      y_vec           = y_vec,
      base_rids       = base_rids,
      y_label         = dep_disp,
      lag             = opts$lag_plot_lag,
      add_regression  = reg_on,
      regression_type = if (reg_on) opts$lag_plot_regression_type else "smooth",
      add_ci          = if (reg_on) isTRUE(opts$lag_plot_regression_ci) else FALSE,
      ci_level        = if (reg_on && isTRUE(opts$lag_plot_regression_ci)) opts$lag_plot_regression_ci_level else 0.95,
      width           = 440L,
      height          = 380L,
      dep_meta        = dep_meta_pass
    )
    if (!is.null(lag_out$error)) {
      report$callout(id = "ts_lag_err", content = lag_out$error, level = "warning", title = "Lag Plot")
    } else {
      report$plot(
        id            = "ts_lag_plot",
        title         = "Lag Plot",
        spec_or_chart = lag_out$chart,
        width         = lag_out$width,
        height        = lag_out$height
      )
    }
  }

  # 4. Autocorrelation Function (ACF)
  if (isTRUE(opts$acf)) {
    acf_ci_on <- isTRUE(opts$acf_ci)
    acf_out <- .build_acf_pacf_step(
      y_vec          = y_vec,
      kind           = "ACF",
      max_lag        = opts$acf_max_lag,
      zero_lag       = isTRUE(opts$acf_zero_lag),
      show_ci        = acf_ci_on,
      ci_level       = if (acf_ci_on) opts$acf_ci_level else 0.95,
      ci_type        = if (acf_ci_on) opts$acf_ci_type else "whiteNoise",
      missing_values = opts$acf_na_action,
      width          = 480L,
      height         = 320L
    )
    if (!is.null(acf_out$error)) {
      report$callout(id = "ts_acf_err", content = acf_out$error, level = "warning", title = "Autocorrelation Function")
    } else {
      report$plot(
        id            = "ts_acf_plot",
        title         = "Autocorrelation Function",
        spec_or_chart = acf_out$chart,
        caption       = acf_out$note,
        width         = acf_out$width,
        height        = acf_out$height
      )
      if (!is.null(acf_out$note)) {
        report$callout(id = "ts_acf_note", content = acf_out$note, level = "info", title = "ACF Missing Values")
      }
    }
  }

  # 5. Partial Autocorrelation Function (PACF)
  if (isTRUE(opts$pacf)) {
    pacf_ci_on <- isTRUE(opts$pacf_ci)
    pacf_out <- .build_acf_pacf_step(
      y_vec          = y_vec,
      kind           = "PACF",
      max_lag        = opts$pacf_max_lag,
      zero_lag       = FALSE,
      show_ci        = pacf_ci_on,
      ci_level       = if (pacf_ci_on) opts$pacf_ci_level else 0.95,
      ci_type        = "whiteNoise",
      missing_values = opts$pacf_na_action,
      width          = 480L,
      height         = 320L
    )
    if (!is.null(pacf_out$error)) {
      report$callout(id = "ts_pacf_err", content = pacf_out$error, level = "warning", title = "Partial Autocorrelation Function")
    } else {
      report$plot(
        id            = "ts_pacf_plot",
        title         = "Partial Autocorrelation Function",
        spec_or_chart = pacf_out$chart,
        caption       = pacf_out$note,
        width         = pacf_out$width,
        height        = pacf_out$height
      )
      if (!is.null(pacf_out$note)) {
        report$callout(id = "ts_pacf_note", content = pacf_out$note, level = "info", title = "PACF Missing Values")
      }
    }
  }

  report
}
