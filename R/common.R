# Shared internal helpers for `jaspDescriptivesNg` (factor levels, parsers, smoothers, VL6 helpers).

`%||%` <- function(a, b) if (is.null(a)) b else a

.coerce_single_str <- function(val, default = "") {
  u <- jaspNg::jasp_unwrap_scalar(val)
  if (is.list(u)) u <- unlist(u, use.names = FALSE)
  jaspNg::jasp_cell_str(u, default = default)
}

.coerce_opt_float <- function(val, default = NA_real_) {
  u <- jaspNg::jasp_unwrap_scalar(val)
  if (is.list(u)) u <- unlist(u, use.names = FALSE)
  if (length(u) == 0L) return(default)
  jaspNg::jasp_cell_num(u[1L], allow_nan = FALSE, allow_inf = FALSE) %||% default
}

.coerce_opt_int <- function(val, default = NA_integer_) {
  u <- jaspNg::jasp_unwrap_scalar(val)
  if (is.list(u)) u <- unlist(u, use.names = FALSE)
  if (length(u) == 0L) return(default)
  jaspNg::jasp_cell_int(u[1L]) %||% default
}

#' Normalize QML violin smoothing PercentField (`100` -> `1.0`, `33` -> `0.33`, or already `0.33`/`1.0`).
.normalize_smoothing <- function(val, default = 1.0) {
  f <- .coerce_opt_float(val, default = default)
  if (!is.finite(f) || f <= 0.0) return(default)
  if (f > 5.0) f <- f / 100.0
  max(0.05, min(10.0, f))
}

#' Safely parse R-style numeric strings like `'0.25, 0.5, 0.75'` or `'c(1, 2, 3)'` without `eval`.
.parse_r_numeric_vec <- function(raw) {
  if (is.null(raw) || length(raw) == 0L) return(numeric(0))
  if (is.numeric(raw) || is.integer(raw)) {
    v <- as.numeric(raw)
    return(v[is.finite(v)])
  }
  if (is.list(raw)) {
    out <- unlist(lapply(raw, .parse_r_numeric_vec), use.names = FALSE)
    return(as.numeric(out))
  }
  s <- trimws(.coerce_single_str(raw, ""))
  if (!nzchar(s)) return(numeric(0))
  if (grepl("^c\\s*\\(.*\\)$", s, ignore.case = TRUE, perl = TRUE)) {
    s <- sub("^c\\s*\\((.*)\\)$", "\\1", s, ignore.case = TRUE, perl = TRUE)
  }
  toks <- strsplit(trimws(s), "[\\s,;]+", perl = TRUE)[[1L]]
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0L) return(numeric(0))
  vals <- jaspNg::jasp_to_numeric(toks)
  vals[is.finite(vals)]
}

#' Parse comma-separated strings (e.g., Plot IDs or custom colors).
.parse_csv_str_list <- function(raw) {
  s <- trimws(.coerce_single_str(raw, ""))
  if (!nzchar(s)) return(character(0))
  trimws(strsplit(s, ",", fixed = TRUE)[[1L]])
}

.is_temporal_vec <- function(vec, meta = NULL, decl_type = "") {
  if (inherits(vec, c("Date", "POSIXct", "POSIXlt"))) return(TRUE)
  if (!is.null(meta) && is.list(meta)) {
    dt <- tolower(trimws(as.character(meta$data_type %||% "")[1L]))
    if (dt %in% c("date", "date32", "date64", "datetime", "timestamp")) return(TRUE)
  }
  decl <- tolower(trimws(as.character(decl_type %||% "")[1L]))
  decl %in% c("date", "datetime", "timestamp", "temporal")
}

.is_numeric_vec <- function(vec, meta = NULL, decl_type = "") {
  if (.is_temporal_vec(vec, meta = meta, decl_type = decl_type)) return(FALSE)
  decl <- tolower(trimws(as.character(decl_type %||% "")[1L]))
  if (decl %in% c("nominal", "ordinal", "categorical", "factor", "string")) return(FALSE)
  if (decl %in% c("scale", "continuous", "numeric")) {
    if (is.numeric(vec) || is.integer(vec) || inherits(vec, c("difftime", "hms"))) return(TRUE)
    if (is.factor(vec) || is.character(vec)) {
      num_try <- suppressWarnings(as.numeric(as.character(vec)))
      return(any(is.finite(num_try)))
    }
  }
  if (!is.null(meta) && is.list(meta)) {
    m <- tolower(trimws(as.character(meta$measure %||% "")[1L]))
    if (m %in% c("nominal", "ordinal", "unstructured")) return(FALSE)
    if (identical(m, "scale")) return(is.numeric(vec) || is.integer(vec) || inherits(vec, c("difftime", "hms")))
  }
  (is.numeric(vec) || is.integer(vec) || inherits(vec, c("difftime", "hms"))) && !is.factor(vec)
}

.vec_to_epoch_seconds <- function(vec) {
  if (inherits(vec, "Date")) return(as.double(vec) * 86400.0)
  if (inherits(vec, "POSIXt")) return(as.double(as.POSIXct(vec)))
  parsed <- jaspNg::jasp_parse_time_axis(vec)
  as.double(parsed$t)
}

.vec_to_numeric_float <- function(vec, meta = NULL) {
  if (inherits(vec, "difftime")) {
    secs <- as.numeric(vec, units = "secs")
    du <- if (is.list(meta) && !is.null(meta$duration_unit)) tolower(trimws(as.character(meta$duration_unit)[1L])) else "s"
    return(switch(du, ms = secs * 1000.0, min = secs / 60.0, h = secs / 3600.0, d = secs / 86400.0, secs))
  }
  jaspNg::jasp_to_numeric(vec)
}

.vec_to_str <- function(vec) {
  if (inherits(vec, "Date")) return(ifelse(is.na(vec), NA_character_, format(vec, "%Y-%m-%d")))
  if (inherits(vec, "POSIXt")) return(ifelse(is.na(vec), NA_character_, format(as.POSIXct(vec), "%Y-%m-%d %H:%M:%S", tz = "UTC")))
  as.character(vec)
}

#' Return canonical JASP factor level order (never alphabetically scrambled).
.ordered_levels_for_col <- function(vec, levels_order = NULL, observed_only = FALSE, sort_extra = FALSE) {
  lvls <- if (!is.null(levels_order) && length(levels_order) > 0L) {
    as.character(levels_order)
  } else {
    jaspNg::jasp_factor_levels(vec)
  }
  raw_s <- .vec_to_str(vec)
  obs <- unique(raw_s[!is.na(raw_s) & nzchar(raw_s)])
  if (length(lvls) == 0L) return(if (isTRUE(sort_extra)) sort(obs) else obs)
  base_lvls <- if (isTRUE(observed_only)) lvls[lvls %in% obs] else lvls
  extra <- setdiff(obs, base_lvls)
  if (isTRUE(sort_extra)) extra <- sort(extra)
  c(base_lvls, extra)
}

#' Tukey boxplot five-number summary `(ymin, q1, median, q3, ymax)` with configurable fence coefficient.
.tukey_box_stats <- function(vals, coef = 1.5, qtype = 7L) {
  vals <- as.numeric(vals)
  vals <- vals[is.finite(vals)]
  if (length(vals) == 0L) {
    return(c(ymin = NA_real_, q1 = NA_real_, median = NA_real_, q3 = NA_real_, ymax = NA_real_))
  }
  qs <- unname(stats::quantile(vals, probs = c(0.25, 0.50, 0.75), type = as.integer(qtype), names = FALSE))
  iqr <- qs[3L] - qs[1L]
  in_lo <- vals[vals >= qs[1L] - coef * iqr]
  in_hi <- vals[vals <= qs[3L] + coef * iqr]
  ymin <- if (length(in_lo) > 0L) min(qs[1L], min(in_lo)) else qs[1L]
  ymax <- if (length(in_hi) > 0L) max(qs[3L], max(in_hi)) else qs[3L]
  c(ymin = ymin, q1 = qs[1L], median = qs[2L], q3 = qs[3L], ymax = ymax)
}

.safe_col_meta <- function(ds_or_view, col) {
  if (is.null(col) || !nzchar(col)) return(NULL)
  tryCatch(ds_or_view$column_meta(col), error = function(e) NULL)
}

#' Scale-invariant 1D smoother (`loess`/`smooth`, `lm`/`regression`/`linear`, `quadratic`, `cubic`)
#' using R `stats::loess` and `stats::lm` with safe rescaling and pointwise t-CI.
#' Returns `list(x = numeric(), y = numeric(), lo = numeric(), hi = numeric())` or `NULL`.
.fit_smoother_1d <- function(x, y, method = "loess", ci_level = 0.95, n_grid = 80L, span = 0.75) {
  x_arr <- as.numeric(x)
  y_arr <- as.numeric(y)
  if (length(x_arr) != length(y_arr)) return(NULL)
  ok <- is.finite(x_arr) & is.finite(y_arr)
  x_arr <- x_arr[ok]
  y_arr <- y_arr[ok]
  n <- length(x_arr)
  if (n < 2L) return(NULL)

  x_min <- min(x_arr)
  x_max <- max(x_arr)
  if (!is.finite(x_min) || !is.finite(x_max) || x_max <= x_min) return(NULL)

  m <- tolower(trimws(as.character(method)[1L]))
  if (identical(m, "none")) return(NULL)

  x_grid <- seq(x_min, x_max, length.out = as.integer(n_grid))
  n_uniq <- length(unique(x_arr))

  # Rescale to O(1) for numerical stability across extreme floating-point magnitudes
  x_mid <- 0.5 * (x_min + x_max)
  x_half <- 0.5 * (x_max - x_min)
  xs <- (x_arr - x_mid) / x_half
  xg <- (x_grid - x_mid) / x_half

  y_mid <- jaspStatsNg::js_safe_mean(y_arr)
  if (!is.finite(y_mid)) y_mid <- 0.5 * (min(y_arr) + max(y_arr))
  y_sc <- max(abs(y_arr - y_mid))
  if (!is.finite(y_sc) || y_sc == 0.0) {
    y_const <- rep(y_mid, length(x_grid))
    return(list(x = x_grid, y = y_const, lo = y_const, hi = y_const))
  }
  ys <- (y_arr - y_mid) / y_sc

  if (m %in% c("loess", "smooth", "gam")) {
    if (n >= 4L && n_uniq >= 3L) {
      deg_l <- if (n >= 6L && n_uniq >= 4L) 2L else 1L
      lo_res <- tryCatch(
        jaspNg::jasp_with_sandbox_guards(single_core = FALSE, null_device = FALSE, suppress_warnings = TRUE, {
          fit_lo <- stats::loess(
            ys ~ xs,
            span = span,
            degree = deg_l,
            control = stats::loess.control(surface = "direct")
          )
          pr <- stats::predict(fit_lo, newdata = data.frame(xs = xg), se = TRUE)
          fit_v <- as.numeric(pr$fit)
          se_v  <- as.numeric(pr$se.fit)
          df_l  <- as.numeric(pr$df)
          if (!is.finite(df_l) || df_l < 1.0) df_l <- max(1.0, n - 3.0)
          if (all(is.finite(fit_v))) {
            se_v[!is.finite(se_v)] <- 0.0
            crit <- stats::qt(0.5 + 0.5 * ci_level, df = df_l)
            yh <- y_mid + fit_v * y_sc
            hw <- crit * se_v * y_sc
            list(x = x_grid, y = yh, lo = yh - hw, hi = yh + hw)
          } else {
            NULL
          }
        }),
        error = function(e) NULL
      )
      if (!is.null(lo_res)) return(lo_res)
    }
    m <- "lm"
  }

  deg <- 1L
  if (identical(m, "quadratic")) deg <- min(2L, n_uniq - 1L)
  if (identical(m, "cubic")) deg <- min(3L, n_uniq - 1L)

  df_fit <- data.frame(ys = ys, xs = xs)
  form_lm <- if (deg == 1L) {
    ys ~ xs
  } else if (deg == 2L) {
    ys ~ xs + I(xs^2)
  } else {
    ys ~ xs + I(xs^2) + I(xs^3)
  }
  lm_out <- jaspNg::jasp_with_sandbox_guards(single_core = FALSE, null_device = FALSE, suppress_warnings = TRUE, {
    fit_lm <- stats::lm(form_lm, data = df_fit)
    list(fit = fit_lm, pr = stats::predict(fit_lm, newdata = data.frame(xs = xg), se.fit = TRUE))
  })
  fit_lm <- lm_out$fit
  pr <- lm_out$pr
  fit_v <- as.numeric(pr$fit)
  if (!all(is.finite(fit_v))) return(NULL)
  yh <- y_mid + fit_v * y_sc
  if (n <= deg + 1L) {
    return(list(x = x_grid, y = yh, lo = yh, hi = yh))
  }
  se_v <- as.numeric(pr$se.fit)
  se_v[!is.finite(se_v)] <- 0.0
  df_res <- max(1L, as.integer(fit_lm$df.residual))
  crit <- stats::qt(0.5 + 0.5 * ci_level, df = df_res)
  hw <- crit * se_v * y_sc
  list(x = x_grid, y = yh, lo = yh - hw, hi = yh + hw)
}

#' Recursively strip `params` and selection `condition` blocks when embedding specs in multi-panel grids.
.strip_selection_params <- function(spec) {
  if (inherits(spec, "jasp_vl_spec")) spec <- unclass(spec)
  if (!is.list(spec) || is.data.frame(spec)) return(spec)

  is_asis <- inherits(spec, "AsIs")
  nms <- names(spec)
  if (is.null(nms)) {
    res <- lapply(spec, .strip_selection_params)
    return(if (is_asis) I(res) else res)
  }

  out <- list()
  for (k in nms) {
    if (identical(k, "params")) next
    v <- spec[[k]]
    if (is.list(v) && !is.data.frame(v) && !is.null(names(v)) && ("condition" %in% names(v))) {
      cond_raw <- v[["condition"]]
      cond_list <- if (is.list(cond_raw) && !is.null(names(cond_raw))) {
        list(cond_raw)
      } else if (is.list(cond_raw)) {
        unclass(cond_raw)
      } else {
        list()
      }
      param_conds <- Filter(function(c_el) is.list(c_el) && ("param" %in% names(c_el)), cond_list)
      if (length(param_conds) > 0L) {
        first <- param_conds[[1L]]
        if (identical(first[["empty"]], FALSE) && ("value" %in% names(v))) {
          out[[k]] <- list(value = v[["value"]])
        } else {
          keep_nms <- setdiff(names(first), c("param", "empty"))
          if (length(keep_nms) > 0L) {
            out[[k]] <- .strip_selection_params(first[keep_nms])
          } else if ("value" %in% names(v)) {
            out[[k]] <- list(value = v[["value"]])
          }
        }
        next
      }
    }
    if (is.null(v)) {
      out[k] <- list(NULL)
    } else {
      out[[k]] <- .strip_selection_params(v)
    }
  }
  if (is_asis) I(out) else out
}
