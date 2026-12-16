# Statistical engine for `jaspDescriptivesNg` — exact Classic `jaspDescriptives` parity.

.norm_ci_d <- function(v) {
  v <- as.numeric(v)[1L]
  if (is.finite(v) && v > 1.0 && v < 100.0) v / 100.0 else v
}

.make_fn_d <- function(texts) {
  if (is.null(texts) || length(texts) == 0L) return(NULL)
  texts <- as.character(unlist(texts, use.names = FALSE))
  texts <- texts[nzchar(texts)]
  if (length(texts) == 0L) return(NULL)
  lapply(seq_along(texts), function(i) jaspNg::jasp_footnote(paste0("fn", i), texts[i]))
}

#' Continuous mode via KDE peak (matches Classic `.descriptivesComputeModeContinuous`).
.mode_continuous <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n == 0L) return(NA_real_)
  if (n == 1L) return(x[1L])
  if (stats::sd(x) == 0) return(x[1L])
  bw <- stats::bw.nrd0(x)
  if (!is.finite(bw) || bw <= 0) return(x[1L])
  grid_n <- 32768L
  fn <- stats::density(x, bw = bw, n = grid_n)
  z <- seq_len(grid_n - 1L)
  re <- z[diff(fn$y) > 0]
  if (length(re) == 0L) return(as.numeric(fn$x[which.max(fn$y)]))
  z2 <- seq_along(re)
  se <- z2[diff(re) > 1L]
  posic <- re[se]
  if (re[length(re)] < (grid_n - 1L)) posic <- c(posic, re[length(re)])
  if (length(posic) == 0L) return(as.numeric(fn$x[which.max(fn$y)]))
  as.numeric(fn$x[posic[which.max(fn$y[posic])]])
}

#' Discrete mode (most frequent non-NA value; smallest/first tie).
.mode_discrete <- function(vals) {
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L) return(list(value = NA_character_, multi = FALSE))
  tbl <- table(vals)
  mx <- max(tbl)
  winners <- names(tbl)[tbl == mx]
  list(value = winners[1L], multi = length(winners) > 1L)
}

#' SPSS / Joanes & Gill (1998) Type 2 skewness + SE (matches Classic jaspDescriptives).
.skewness_jasp <- function(x) {
  n <- length(x)
  if (n < 3L) return(list(val = NA_real_, se = NA_real_))
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(list(val = NA_real_, se = NA_real_))
  m <- mean(x)
  g1 <- (n / ((n - 1) * (n - 2))) * sum(((x - m) / s)^3)
  se <- sqrt((6 * n * (n - 1)) / ((n - 2) * (n + 1) * (n + 3)))
  list(val = as.numeric(g1), se = as.numeric(se))
}

#' SPSS / Joanes & Gill (1998) Type 2 excess kurtosis + SE (matches Classic jaspDescriptives).
.kurtosis_jasp <- function(x) {
  n <- length(x)
  if (n < 4L) return(list(val = NA_real_, se = NA_real_))
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(list(val = NA_real_, se = NA_real_))
  m <- mean(x)
  g2 <- ((n * (n + 1)) / ((n - 1) * (n - 2) * (n - 3))) * sum(((x - m) / s)^4) -
        (3 * (n - 1)^2) / ((n - 2) * (n - 3))
  se_sk <- sqrt((6 * n * (n - 1)) / ((n - 2) * (n + 1) * (n + 3)))
  se <- sqrt((4 * (n^2 - 1) * se_sk^2) / ((n - 3) * (n + 5)))
  list(val = as.numeric(g2), se = as.numeric(se))
}

.mean_ci_jasp <- function(x, level = 0.95, method = "oneSampleTTest", n_boot = 1000L) {
  n <- length(x)
  if (n < 2L) return(c(NA_real_, NA_real_))
  m <- mean(x)
  se <- stats::sd(x) / sqrt(n)
  alpha <- 1 - level
  if (identical(method, "normalModel")) {
    z <- stats::qnorm(1 - alpha / 2)
    c(m - z * se, m + z * se)
  } else if (identical(method, "bootstrap")) {
    set.seed(1L)
    nb <- max(100L, min(as.integer(n_boot), 10000L))
    bm <- replicate(nb, mean(sample(x, n, replace = TRUE)))
    as.numeric(stats::quantile(bm, probs = c(alpha / 2, 1 - alpha / 2), names = FALSE))
  } else {
    tc <- stats::qt(1 - alpha / 2, df = n - 1L)
    c(m - tc * se, m + tc * se)
  }
}

.var_ci_jasp <- function(x, level = 0.95, method = "chiSquaredModel", n_boot = 1000L) {
  n <- length(x)
  if (n < 2L) return(c(NA_real_, NA_real_))
  v <- stats::var(x)
  if (!is.finite(v) || v <= 0) return(c(NA_real_, NA_real_))
  alpha <- 1 - level
  if (identical(method, "normalModel")) {
    se_v <- v * sqrt(2 / (n - 1))
    z <- stats::qnorm(1 - alpha / 2)
    c(max(0, v - z * se_v), v + z * se_v)
  } else if (identical(method, "bootstrap")) {
    set.seed(1L)
    nb <- max(100L, min(as.integer(n_boot), 10000L))
    bv <- replicate(nb, stats::var(sample(x, n, replace = TRUE)))
    as.numeric(stats::quantile(bv, probs = c(alpha / 2, 1 - alpha / 2), names = FALSE))
  } else {
    df <- n - 1L
    c(df * v / stats::qchisq(1 - alpha / 2, df = df),
      df * v / stats::qchisq(alpha / 2, df = df))
  }
}

.sd_ci_jasp <- function(x, level = 0.95, method = "chiSquaredModel", n_boot = 1000L) {
  if (identical(method, "bootstrap")) {
    n <- length(x)
    if (n < 2L) return(c(NA_real_, NA_real_))
    set.seed(1L)
    nb <- max(100L, min(as.integer(n_boot), 10000L))
    alpha <- 1 - level
    bs <- replicate(nb, stats::sd(sample(x, n, replace = TRUE)))
    as.numeric(stats::quantile(bs, probs = c(alpha / 2, 1 - alpha / 2), names = FALSE))
  } else {
    vc <- .var_ci_jasp(x, level = level, method = method, n_boot = n_boot)
    sqrt(pmax(0, vc))
  }
}

.compute_var_descriptives <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(raw_vec, is_numeric_var, quantiles_type = 7L,
           want_mode = FALSE, want_mean_ci = FALSE, mean_ci_level = 0.95, mean_ci_method = "oneSampleTTest",
           want_sd_ci = FALSE, sd_ci_level = 0.95, sd_ci_method = "chiSquaredModel",
           want_var_ci = FALSE, var_ci_level = 0.95, var_ci_method = "chiSquaredModel",
           ci_boot_samples = 1000L,
           want_shapiro = FALSE, want_eq_groups = FALSE, eq_groups_n = 4L,
           percentile_vals = numeric(0)) {
    n_tot <- length(raw_vec)
    if (!isTRUE(is_numeric_var)) {
      valid_vals <- raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))]
      n_valid <- length(valid_vals)
      n_miss <- n_tot - n_valid
      md <- if (isTRUE(want_mode)) .mode_discrete(valid_vals) else list(value = NA_character_, multi = FALSE)
      return(list(
        is_numeric = FALSE,
        valid = n_valid, missing = n_miss,
        mode = md$value, mode_multi = md$multi,
        median = NA_real_, mean = NA_real_, se_mean = NA_real_,
        mean_ci_lo = NA_real_, mean_ci_hi = NA_real_,
        mean_geo = NA_real_, mean_harm = NA_real_,
        sd = NA_real_, sd_ci_lo = NA_real_, sd_ci_hi = NA_real_,
        cv = NA_real_, mad = NA_real_, mad_robust = NA_real_, iqr = NA_real_,
        variance = NA_real_, var_ci_lo = NA_real_, var_ci_hi = NA_real_,
        skewness = NA_real_, se_skewness = NA_real_,
        kurtosis = NA_real_, se_kurtosis = NA_real_,
        shapiro_w = NA_real_, shapiro_p = NA_real_,
        range = NA_real_, min = NA_real_, max = NA_real_, sum = NA_real_,
        q25 = NA_real_, q50 = NA_real_, q75 = NA_real_,
        eq_q = numeric(0), pct_q = numeric(0)
      ))
    }

    x_num <- suppressWarnings(as.numeric(raw_vec))
    n_miss <- sum(is.na(x_num))
    x <- x_num[!is.na(x_num)]
    x_fin <- x[is.finite(x)]
    n_valid <- length(x)
    n_fin <- length(x_fin)

    m_arith <- if (n_fin > 0L) mean(x_fin) else NA_real_
    s_val   <- if (n_fin > 1L) stats::sd(x_fin) else NA_real_
    v_val   <- if (n_fin > 1L) stats::var(x_fin) else NA_real_
    se_val  <- if (n_fin > 1L) s_val / sqrt(n_fin) else NA_real_
    cv_val  <- if (is.finite(m_arith) && m_arith != 0 && is.finite(s_val)) s_val / m_arith else NA_real_

    m_geo  <- if (n_fin > 0L && all(x_fin > 0)) exp(mean(log(x_fin))) else NA_real_
    m_harm <- if (n_fin > 0L && all(x_fin > 0)) n_fin / sum(1 / x_fin) else NA_real_

    qtype <- max(1L, min(9L, as.integer(quantiles_type)))
    qs <- if (n_fin > 0L) as.numeric(stats::quantile(x_fin, probs = c(0.25, 0.50, 0.75), type = qtype, names = FALSE)) else rep(NA_real_, 3L)
    mad_raw <- if (n_fin > 0L) as.numeric(stats::mad(x_fin, constant = 1.0)) else NA_real_
    mad_rob <- if (n_fin > 0L) as.numeric(stats::mad(x_fin, constant = 1.4826)) else NA_real_
    iqr_val <- if (all(is.finite(qs[c(1L, 3L)]))) qs[3L] - qs[1L] else NA_real_

    sk <- .skewness_jasp(x_fin)
    ku <- .kurtosis_jasp(x_fin)

    sw_w <- NA_real_; sw_p <- NA_real_
    if (isTRUE(want_shapiro) && n_fin >= 3L && n_fin <= 5000L && is.finite(s_val) && s_val > 0) {
      sw <- stats::shapiro.test(x_fin)
      sw_w <- as.numeric(sw$statistic)
      sw_p <- as.numeric(sw$p.value)
    }

    mn <- if (n_fin > 0L) min(x_fin) else NA_real_
    mx <- if (n_fin > 0L) max(x_fin) else NA_real_
    rg <- if (is.finite(mn) && is.finite(mx)) mx - mn else NA_real_
    sm <- if (n_fin > 0L) sum(x_fin) else NA_real_

    md_val <- if (isTRUE(want_mode)) .mode_continuous(x_fin) else NA_real_
    mci <- if (isTRUE(want_mean_ci)) .mean_ci_jasp(x_fin, mean_ci_level, mean_ci_method, ci_boot_samples) else c(NA_real_, NA_real_)
    sci <- if (isTRUE(want_sd_ci))   .sd_ci_jasp(x_fin, sd_ci_level, sd_ci_method, ci_boot_samples) else c(NA_real_, NA_real_)
    vci <- if (isTRUE(want_var_ci))  .var_ci_jasp(x_fin, var_ci_level, var_ci_method, ci_boot_samples) else c(NA_real_, NA_real_)

    eq_q <- numeric(0)
    if (isTRUE(want_eq_groups) && eq_groups_n >= 2L && n_fin > 0L) {
      probs <- seq_len(eq_groups_n - 1L) / eq_groups_n
      eq_q <- as.numeric(stats::quantile(x_fin, probs = probs, type = qtype, names = FALSE))
      names(eq_q) <- sprintf("eq_%g", round(probs * 100, 4))
    }

    pct_q <- numeric(0)
    if (length(percentile_vals) > 0L && n_fin > 0L) {
      pv <- sort(unique(as.numeric(percentile_vals)))
      pv <- pv[is.finite(pv) & pv >= 0 & pv <= 100]
      if (length(pv) > 0L) {
        pct_q <- as.numeric(stats::quantile(x_fin, probs = pv / 100, type = qtype, names = FALSE))
        names(pct_q) <- sprintf("pc%g", pv)
      }
    }

    list(
      is_numeric = TRUE,
      valid = n_valid, missing = n_miss,
      mode = md_val, mode_multi = FALSE,
      median = qs[2L], mean = m_arith, se_mean = se_val,
      mean_ci_lo = mci[1L], mean_ci_hi = mci[2L],
      mean_geo = m_geo, mean_harm = m_harm,
      sd = s_val, sd_ci_lo = sci[1L], sd_ci_hi = sci[2L],
      cv = cv_val, mad = mad_raw, mad_robust = mad_rob, iqr = iqr_val,
      variance = v_val, var_ci_lo = vci[1L], var_ci_hi = vci[2L],
      skewness = sk$val, se_skewness = sk$se,
      kurtosis = ku$val, se_kurtosis = ku$se,
      shapiro_w = sw_w, shapiro_p = sw_p,
      range = rg, min = mn, max = mx, sum = sm,
      q25 = qs[1L], q50 = qs[2L], q75 = qs[3L],
      eq_q = eq_q, pct_q = pct_q
    )
  }

.compute_freq_table <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(raw_vec) {
    n_tot <- length(raw_vec)
    is_miss <- if (is.character(raw_vec)) is.na(raw_vec) | !nzchar(raw_vec) else is.na(raw_vec)
    n_miss <- sum(is_miss)
    valid <- as.character(raw_vec[!is_miss])
    n_valid <- length(valid)
    tbl <- table(valid)
    lvls <- names(tbl)
    cnts <- as.integer(tbl)
    cum <- 0.0
    rows <- list()
    for (i in seq_along(lvls)) {
      pct <- if (n_tot > 0L) 100 * cnts[i] / n_tot else NA_real_
      vpct <- if (n_valid > 0L) 100 * cnts[i] / n_valid else NA_real_
      cum <- cum + if (is.finite(vpct)) vpct else 0.0
      rows[[length(rows) + 1L]] <- list(
        level = lvls[i], frequency = cnts[i], percent = pct,
        valid_percent = vpct, cumulative_percent = cum
      )
    }
    rows[[length(rows) + 1L]] <- list(
      level = "Missing", frequency = as.integer(n_miss),
      percent = if (n_tot > 0L) 100 * n_miss / n_tot else NA_real_,
      valid_percent = NA_real_, cumulative_percent = NA_real_
    )
    rows[[length(rows) + 1L]] <- list(
      level = "Total", frequency = as.integer(n_tot),
      percent = 100.0, valid_percent = NA_real_, cumulative_percent = NA_real_
    )
    rows
  }

.compute_assoc_matrix <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(mat, var_labels, kind = c("correlation", "covariance"), use_method = "everything") {
    kind <- match.arg(kind)
    use_r <- switch(use_method,
      pairwise = "pairwise.complete.obs",
      complete = "complete.obs",
      "everything"
    )
    m <- if (kind == "correlation") {
      suppressWarnings(stats::cor(mat, use = use_r))
    } else {
      suppressWarnings(stats::cov(mat, use = use_r))
    }
    k <- ncol(m)
    rows <- vector("list", k)
    for (i in seq_len(k)) {
      r <- list(var = var_labels[i])
      for (j in seq_len(k)) {
        r[[paste0("c", j)]] <- as.numeric(m[i, j])
      }
      rows[[i]] <- r
    }
    rows
  }
