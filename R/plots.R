# Interactive theme-free Vega-Lite v6 plots for `jaspDescriptivesNg` via `jaspGraphsNg`.
# Visual and option parity with Python `jasp-descriptives/plots.py`.

.bin_breaks_jasp <- function(x, bw_type = "sturges", manual_bins = 30L) {
  x <- x[is.finite(x)]
  if (length(x) < 2L || stats::sd(x) == 0) return(NULL)
  n <- length(x)
  nb <- switch(as.character(bw_type),
    scott  = max(2L, as.integer(grDevices::nclass.scott(x))),
    fd     = max(2L, min(200L, as.integer(grDevices::nclass.FD(x)))),
    doane  = {
      g1 <- .skewness_jasp(x)$val
      sg1 <- sqrt(6 * (n - 2) / ((n + 1) * (n + 3)))
      max(2L, as.integer(ceiling(1 + log2(n) + log2(1 + abs(if (is.finite(g1)) g1 else 0) / max(sg1, 1e-9)))))
    },
    manual = max(2L, min(200L, as.integer(round(manual_bins)))),
    max(2L, as.integer(grDevices::nclass.Sturges(x)))
  )
  seq(min(x), max(x), length.out = nb + 1L)
}

.plot_distribution <- function(raw_vec, label, is_numeric_var,
                               show_density = FALSE, show_rug = FALSE,
                               bw_type = "sturges", manual_bins = 30L) {
  if (!isTRUE(is_numeric_var)) {
    vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
    if (length(vals) == 0L) return(NULL)
    tbl <- table(vals)
    total <- max(1L, length(vals))
    df <- data.frame(
      category = names(tbl),
      count    = as.integer(tbl),
      percent  = 100.0 * as.numeric(tbl) / total,
      stringsAsFactors = FALSE
    )
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_bar(opacity = 0.82, stroke = "#1e293b", strokeWidth = 0.6) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("category", title = label, sort = names(tbl)),
          y = jaspGraphsNg::vl_q("count", title = "Counts"),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("category:N", title = label),
            jaspGraphsNg::vl_tooltip("count:Q", title = "Count"),
            jaspGraphsNg::vl_tooltip("percent:Q", format = ".2f", title = "Percent (%)")
          )
        ) |>
        jaspGraphsNg::vl_properties(width = 440L, height = 300L)
    )
  }

  x <- suppressWarnings(as.numeric(raw_vec))
  x <- x[is.finite(x)]
  if (length(x) < 1L) return(NULL)

  brks <- .bin_breaks_jasp(x, bw_type, manual_bins)
  jaspGraphsNg::jg_histogram(
    values       = x,
    breaks       = brks,
    x_label      = label,
    show_density = isTRUE(show_density),
    show_rug     = isTRUE(show_rug),
    width        = 440L,
    height       = 300L
  )
}

.plot_correlation_matrix <- function(df, vars, labels,
                                     show_density = FALSE, show_rug = FALSE,
                                     bw_type = "sturges", manual_bins = 30L) {
  k <- length(vars)
  if (k < 2L) return(NULL)
  cell_sz <- max(120L, min(200L, as.integer(floor(600L / k))))
  rows_ui <- list()
  for (i in seq_len(k)) {
    row_panels <- list()
    yi <- suppressWarnings(as.numeric(df[[vars[i]]]))
    for (j in seq_len(k)) {
      xj <- suppressWarnings(as.numeric(df[[vars[j]]]))
      if (i == j) {
        xv <- yi[is.finite(yi)]
        brks <- .bin_breaks_jasp(xv, bw_type, manual_bins)
        p <- jaspGraphsNg::jg_histogram(
          values = xv, breaks = brks,
          x_label = if (i == k) labels[j] else "",
          show_density = isTRUE(show_density),
          show_rug = isTRUE(show_rug),
          width = cell_sz, height = cell_sz
        )
      } else {
        ok <- is.finite(xj) & is.finite(yi)
        if (sum(ok) < 2L) {
          p <- jaspGraphsNg::vl_chart(data.frame(x = 0, y = 0)) |>
            jaspGraphsNg::vl_mark_text(text = "N/A") |>
            jaspGraphsNg::vl_properties(width = cell_sz, height = cell_sz)
        } else {
          p <- jaspGraphsNg::jg_scatter(
            x = xj[ok], y = yi[ok],
            x_label = if (i == k) labels[j] else "",
            y_label = if (j == 1L) labels[i] else "",
            selectable = FALSE, show_legend = FALSE,
            regression = TRUE, regression_type = "linear", regression_ci = TRUE,
            plot_above = "none", plot_right = "none",
            width = cell_sz, height = cell_sz
          )
        }
      }
      row_panels[[j]] <- p
    }
    rows_ui[[i]] <- do.call(jaspGraphsNg::vl_hconcat, c(row_panels, list(spacing = 8L)))
  }
  do.call(jaspGraphsNg::vl_vconcat, c(rows_ui, list(spacing = 8L)))
}

.plot_box_violin <- function(vals, groups, row_ids, value_label, group_label = "Total",
                             show_box = TRUE, show_violin = FALSE, show_jitter = FALSE,
                             label_outliers = FALSE, use_color_palette = FALSE,
                             quantiles_type = 7L) {
  if (length(vals) < 2L) return(NULL)
  want_box <- isTRUE(show_box) || (!isTRUE(show_violin) && !isTRUE(show_jitter))
  jaspGraphsNg::jg_boxplot(
    groups            = as.character(groups),
    values            = as.numeric(vals),
    row_ids           = as.integer(row_ids),
    group_label       = if (nzchar(group_label)) group_label else "Total",
    value_label       = value_label,
    show_box          = want_box,
    show_violin       = isTRUE(show_violin),
    show_jitter       = isTRUE(show_jitter),
    label_outliers    = isTRUE(label_outliers),
    use_color_palette = isTRUE(use_color_palette),
    quantiles_type    = as.integer(quantiles_type),
    selectable        = TRUE,
    width             = 460L,
    height            = 340L
  )
}

#' Customizable Frequency plots (`densityPlot` section in `Descriptives.qml`):
#' handles scale (`density` filled KDE or `histogram` with `stack`/`dodge`/`identity`)
#' AND categorical (`count` / `prop` / `condProp`), unseparated or separated.
.plot_custom_frequency <- function(raw_vec, label, is_numeric_var,
                                   sep_vec = NULL, sep_label = "",
                                   scale_type = "density",
                                   hist_position = "stack",
                                   cat_type = "count",
                                   transparency = 20) {
  alpha <- max(0.05, min(1.0, 1.0 - as.numeric(transparency) / 100.0))
  has_sep <- !is.null(sep_vec)
  sep_title <- if (nzchar(sep_label)) sep_label else "Group"

  if (!isTRUE(is_numeric_var)) {
    vals <- as.character(raw_vec)
    ok <- !is.na(vals) & nzchar(vals)
    if (has_sep) {
      sv <- as.character(sep_vec)
      ok <- ok & !is.na(sv) & nzchar(sv)
      sv <- sv[ok]
    }
    vals <- vals[ok]
    if (length(vals) < 2L) return(NULL)
    order_lvls <- unique(vals)
    y_title <- switch(as.character(cat_type),
      condProp = "Conditional proportion",
      prop     = "Proportion",
      "Counts"
    )
    if (has_sep) {
      sep_lvls <- unique(sv)
      rows <- list()
      grand <- max(1L, length(vals))
      for (lv in order_lvls) {
        row_tot <- max(1L, sum(vals == lv))
        for (sl in sep_lvls) {
          c_ij <- sum(vals == lv & sv == sl)
          yv <- switch(as.character(cat_type),
            condProp = c_ij / row_tot,
            prop     = c_ij / grand,
            as.numeric(c_ij)
          )
          rows[[length(rows) + 1L]] <- data.frame(category = lv, sep = sl, y = yv, stringsAsFactors = FALSE)
        }
      }
      df <- do.call(rbind, rows)
      return(
        jaspGraphsNg::vl_chart(df) |>
          jaspGraphsNg::vl_mark_bar(stroke = "#1e293b", strokeWidth = 0.5) |>
          jaspGraphsNg::vl_encode(
            x       = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
            xOffset = jaspGraphsNg::vl_n("sep", sort = sep_lvls),
            y       = jaspGraphsNg::vl_q("y", title = y_title),
            color   = jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls),
            tooltip = list(
              jaspGraphsNg::vl_tooltip("category:N", title = label),
              jaspGraphsNg::vl_tooltip("sep:N", title = sep_title),
              jaspGraphsNg::vl_tooltip("y:Q", format = if (identical(cat_type, "count")) ".0f" else ".3f", title = y_title)
            )
          ) |>
          jaspGraphsNg::vl_properties(width = 480L, height = 320L)
      )
    }
    tbl <- table(factor(vals, levels = order_lvls))
    grand <- max(1L, length(vals))
    df <- data.frame(
      category = names(tbl),
      y = if (identical(cat_type, "count")) as.numeric(tbl) else as.numeric(tbl) / grand,
      stringsAsFactors = FALSE
    )
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_bar(opacity = 0.85, stroke = "#1e293b", strokeWidth = 0.5) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
          y = jaspGraphsNg::vl_q("y", title = y_title),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("category:N", title = label),
            jaspGraphsNg::vl_tooltip("y:Q", format = if (identical(cat_type, "count")) ".0f" else ".3f", title = y_title)
          )
        ) |>
        jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  # Scale variable
  x <- suppressWarnings(as.numeric(raw_vec))
  ok <- is.finite(x)
  if (has_sep) {
    sv <- as.character(sep_vec)
    ok <- ok & !is.na(sv) & nzchar(sv)
    sv <- sv[ok]
  }
  x <- x[ok]
  if (length(x) < 2L) return(NULL)

  if (identical(scale_type, "density")) {
    sep_lvls <- if (has_sep) unique(sv) else "__all__"
    dfs <- list()
    for (sl in sep_lvls) {
      sub <- if (has_sep) x[sv == sl] else x
      if (length(sub) < 2L || stats::sd(sub) == 0) next
      d <- stats::density(sub, n = 200L)
      p_df <- data.frame(x = as.numeric(d$x), density = as.numeric(d$y), stringsAsFactors = FALSE)
      if (has_sep) p_df$sep <- sl
      dfs[[length(dfs) + 1L]] <- p_df
    }
    if (length(dfs) == 0L) return(NULL)
    ddf <- do.call(rbind, dfs)
    tt <- list(
      jaspGraphsNg::vl_tooltip("x:Q", format = ".3f", title = label),
      jaspGraphsNg::vl_tooltip("density:Q", format = ".4f", title = "Density")
    )
    if (has_sep) tt <- c(list(jaspGraphsNg::vl_tooltip("sep:N", title = sep_title)), tt)
    enc <- list(
      x = jaspGraphsNg::vl_q("x", title = label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
      y = jaspGraphsNg::vl_q("density", title = "Density", stack = NULL),
      tooltip = tt
    )
    if (has_sep) enc$color <- jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls)
    return(
      do.call(
        jaspGraphsNg::vl_encode,
        c(list(jaspGraphsNg::vl_chart(ddf) |> jaspGraphsNg::vl_mark_area(opacity = alpha, line = list(strokeWidth = 1.8))), enc)
      ) |> jaspGraphsNg::vl_properties(width = 480L, height = 320L)
    )
  }

  # Scale histogram (Sturges bins, matching Python & Classic)
  edges <- .bin_breaks_jasp(x, "sturges")
  if (is.null(edges)) return(NULL)
  if (!has_sep) {
    return(jaspGraphsNg::jg_histogram(values = x, breaks = edges, x_label = label, width = 480L, height = 320L))
  }

  sep_lvls <- unique(sv)
  n_sep <- length(sep_lvls)
  h_parts <- list()
  for (si in seq_along(sep_lvls)) {
    sl <- sep_lvls[si]
    sub <- x[sv == sl]
    if (length(sub) == 0L) next
    h <- graphics::hist(sub, breaks = edges, plot = FALSE)
    b0 <- edges[-length(edges)]
    b1 <- edges[-1L]
    if (identical(hist_position, "dodge")) {
      bw <- (b1 - b0) / max(1L, n_sep)
      x0 <- b0 + (si - 1L) * bw
      x1 <- x0 + bw
    } else {
      x0 <- b0
      x1 <- b1
    }
    h_parts[[length(h_parts) + 1L]] <- data.frame(
      b0 = as.numeric(x0), b1 = as.numeric(x1),
      sep = rep(sl, length(x0)), count = as.integer(h$counts),
      stringsAsFactors = FALSE
    )
  }
  if (length(h_parts) == 0L) return(NULL)
  hdf <- do.call(rbind, h_parts)
  y_stack <- if (identical(hist_position, "stack")) "zero" else NULL
  bar_op <- if (identical(hist_position, "identity")) alpha else 0.85

  jaspGraphsNg::vl_chart(hdf) |>
    jaspGraphsNg::vl_mark_bar(opacity = bar_op, stroke = "#1e293b", strokeWidth = 0.5) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("b0", title = label, bin = list(binned = TRUE)),
      x2    = jaspGraphsNg::vl_field("b1"),
      y     = jaspGraphsNg::vl_q("count", title = "Counts", stack = y_stack),
      color = jaspGraphsNg::vl_n("sep", title = sep_title, sort = sep_lvls),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("sep:N", title = sep_title),
        jaspGraphsNg::vl_tooltip("b0:Q", format = ".3f", title = "Bin start"),
        jaspGraphsNg::vl_tooltip("b1:Q", format = ".3f", title = "Bin end"),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 480L, height = 320L)
}

.plot_pie <- function(raw_vec, label) {
  vals <- as.character(raw_vec[!is.na(raw_vec) & nzchar(as.character(raw_vec))])
  if (length(vals) == 0L) return(NULL)
  tbl <- table(vals)
  df <- data.frame(
    category = names(tbl),
    count    = as.integer(tbl),
    percent  = 100.0 * as.numeric(tbl) / sum(tbl),
    stringsAsFactors = FALSE
  )
  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_arc(stroke = "#ffffff", strokeWidth = 1.2) |>
    jaspGraphsNg::vl_encode(
      theta = jaspGraphsNg::vl_q("count", stack = TRUE),
      color = jaspGraphsNg::vl_n("category", title = label, sort = names(tbl)),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count"),
        jaspGraphsNg::vl_tooltip("percent:Q", format = ".2f", title = "Percent (%)")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 420L, height = 320L)
}

.plot_pareto <- function(raw_vec, label, count_vec = NULL,
                         show_rule = FALSE, rule_ci = 0.8,
                         shift_line = FALSE, tilt_labels = FALSE) {
  vals <- as.character(raw_vec)
  ok <- !is.na(vals) & nzchar(vals)
  if (!is.null(count_vec)) {
    cv <- suppressWarnings(as.numeric(count_vec))
    ok <- ok & is.finite(cv) & cv >= 0
    if (sum(ok) == 0L) return(NULL)
    agg <- tapply(cv[ok], vals[ok], sum)
    tbl <- sort(agg, decreasing = TRUE)
  } else {
    vals <- vals[ok]
    if (length(vals) == 0L) return(NULL)
    tbl <- sort(table(vals), decreasing = TRUE)
  }
  cnts <- as.numeric(tbl)
  tot <- sum(cnts)
  if (!is.finite(tot) || tot <= 0) return(NULL)
  ordered_cats <- names(tbl)
  n_cats <- length(ordered_cats)
  cum_pct <- 100.0 * cumsum(cnts) / tot
  idx_vals <- as.numeric(seq.int(0L, n_cats - 1L))
  line_idx <- idx_vals + (if (isTRUE(shift_line)) 0.45 else 0.0)
  df <- data.frame(
    idx      = idx_vals,
    line_idx = line_idx,
    category = ordered_cats,
    count    = cnts,
    cum_pct  = cum_pct,
    stringsAsFactors = FALSE
  )

  tick_vals <- seq.int(0L, n_cats - 1L)
  label_expr <- paste(
    vapply(seq_len(n_cats), function(i) {
      sprintf("(datum.value == %d ? %s : '')", i - 1L, jsonlite::toJSON(ordered_cats[i], auto_unbox = TRUE))
    }, character(1L)),
    collapse = " || "
  )
  x_axis <- jaspGraphsNg::vl_axis(
    values = tick_vals, labelExpr = label_expr,
    labelAngle = if (isTRUE(tilt_labels)) -45 else 0,
    grid = FALSE, title = label
  )
  x_scale <- jaspGraphsNg::vl_scale(domain = c(-0.5, n_cats - 0.5))
  bar_w <- max(10L, as.integer(floor(480 * 0.72 / max(1L, n_cats))))

  bars <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_bar(width = bar_w, opacity = 0.78, stroke = "#1e293b") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("idx", axis = x_axis, scale = x_scale),
      y = jaspGraphsNg::vl_q(
        "count", title = "Counts",
        scale = jaspGraphsNg::vl_scale(domain = c(0, if (isTRUE(shift_line)) tot else max(cnts) * 1.05))
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("count:Q", title = "Count"),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", format = ".1f", title = "Cumulative (%)")
      )
    )

  pct_scale <- jaspGraphsNg::vl_scale(domain = c(0, 100))
  cum_line <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, color = "#0f172a") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("line_idx", scale = x_scale),
      y = jaspGraphsNg::vl_q("cum_pct", title = "Percentage (%)", axis = jaspGraphsNg::vl_axis(orient = "right"), scale = pct_scale)
    )
  cum_pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_circle(size = 55, color = "#2563eb") |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("line_idx", scale = x_scale),
      y = jaspGraphsNg::vl_q("cum_pct", scale = pct_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("category:N", title = label),
        jaspGraphsNg::vl_tooltip("cum_pct:Q", format = ".1f", title = "Cumulative (%)")
      )
    )
  pct_layers <- list(cum_line, cum_pts)

  if (isTRUE(show_rule)) {
    target <- 100.0 * .norm_ci_d(rule_ci)
    k_hit <- which(cum_pct >= target)
    k <- if (length(k_hit) > 0L) k_hit[1L] else n_cats
    if (k == 1L) {
      x_pos <- if (isTRUE(shift_line)) 0.45 else 0.0
    } else {
      p0 <- cum_pct[k - 1L]; p1 <- cum_pct[k]
      frac <- (target - p0) / max(p1 - p0, 1e-12)
      x_pos <- (k - 2L) + frac + (if (isTRUE(shift_line)) 0.45 else 0.0)
    }
    v_df <- data.frame(x = c(x_pos, x_pos), y = c(0.0, target))
    h_df <- data.frame(x = c(x_pos, n_cats - 0.5), y = c(target, target))
    pct_layers[[length(pct_layers) + 1L]] <- jaspGraphsNg::vl_chart(v_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.8, color = "#ea580c") |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_scale), y = jaspGraphsNg::vl_q("y", scale = pct_scale))
    pct_layers[[length(pct_layers) + 1L]] <- jaspGraphsNg::vl_chart(h_df) |>
      jaspGraphsNg::vl_mark_line(strokeDash = c(5, 4), strokeWidth = 1.8, color = "#ea580c") |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", scale = x_scale), y = jaspGraphsNg::vl_q("y", scale = pct_scale))
  }

  right_group <- jaspGraphsNg::vl_layer(pct_layers)
  jaspGraphsNg::vl_layer(list(bars, right_group)) |>
    jaspGraphsNg::vl_resolve_scale(y = "independent") |>
    jaspGraphsNg::vl_properties(width = 480L, height = 340L)
}

.plot_dot <- function(raw_vec, label, is_numeric_var = TRUE, row_ids = NULL) {
  rids <- if (!is.null(row_ids)) as.integer(row_ids) else seq.int(0L, length(raw_vec) - 1L)
  if (isTRUE(is_numeric_var)) {
    x <- suppressWarnings(as.numeric(raw_vec))
    ok <- is.finite(x)
    x <- x[ok]; rids <- rids[ok]
    if (length(x) < 1L) return(NULL)
    lo <- min(x); hi <- max(x)
    n_bins <- min(30L, max(5L, as.integer(round(sqrt(length(x))))))
    if (lo == hi) {
      bcenters <- rep(lo, length(x))
    } else {
      edges <- seq(lo, hi, length.out = n_bins + 1L)
      idx <- pmin(pmax(findInterval(x, edges, rightmost.closed = TRUE), 1L), n_bins)
      mids <- 0.5 * (edges[-length(edges)] + edges[-1L])
      bcenters <- mids[idx]
    }
    stack_pos <- integer(length(x))
    cnt_env <- new.env(hash = TRUE, parent = emptyenv())
    for (i in seq_along(x)) {
      key <- sprintf("%.12g", bcenters[i])
      cval <- if (exists(key, envir = cnt_env, inherits = FALSE)) get(key, envir = cnt_env) + 1L else 1L
      assign(key, cval, envir = cnt_env)
      stack_pos[i] <- cval
    }
    df <- data.frame(`_row_id` = rids, x = bcenters, value = x, stack = stack_pos, check.names = FALSE)
    return(
      jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.5) |>
        jaspGraphsNg::vl_encode(
          x = jaspGraphsNg::vl_q("x", title = label, scale = jaspGraphsNg::vl_scale(zero = FALSE)),
          y = jaspGraphsNg::vl_q("stack", title = NULL, axis = jaspGraphsNg::vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE)),
          opacity = jaspGraphsNg::vl_cond("jasp_select", 0.90, 0.25),
          size    = jaspGraphsNg::vl_cond("jasp_select", 70, 44),
          tooltip = list(
            jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
            jaspGraphsNg::vl_tooltip("value:Q", format = ".3f", title = label)
          )
        ) |>
        jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
        jaspGraphsNg::vl_properties(width = 460L, height = 300L)
    )
  }

  vals <- as.character(raw_vec)
  ok <- !is.na(vals) & nzchar(vals)
  vals <- vals[ok]; rids <- rids[ok]
  if (length(vals) == 0L) return(NULL)
  order_lvls <- unique(vals)
  stack_pos <- integer(length(vals))
  cnt_env <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_along(vals)) {
    k <- vals[i]
    cval <- if (exists(k, envir = cnt_env, inherits = FALSE)) get(k, envir = cnt_env) + 1L else 1L
    assign(k, cval, envir = cnt_env)
    stack_pos[i] <- cval
  }
  df <- data.frame(`_row_id` = rids, category = vals, stack = stack_pos, check.names = FALSE, stringsAsFactors = FALSE)
  jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_circle(stroke = "#0f172a", strokeWidth = 0.5) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_n("category", title = label, sort = order_lvls),
      y = jaspGraphsNg::vl_q("stack", title = NULL, axis = jaspGraphsNg::vl_axis(labels = FALSE, ticks = FALSE, grid = FALSE)),
      opacity = jaspGraphsNg::vl_cond("jasp_select", 0.90, 0.25),
      size    = jaspGraphsNg::vl_cond("jasp_select", 70, 44),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"),
        jaspGraphsNg::vl_tooltip("category:N", title = label)
      )
    ) |>
    jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE)) |>
    jaspGraphsNg::vl_properties(width = 460L, height = 300L)
}

.plot_likert <- function(df, vars, labels) {
  rows <- list()
  all_lvls <- character(0)
  for (i in seq_along(vars)) {
    v <- as.character(df[[vars[i]]])
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v) == 0L) next
    all_lvls <- union(all_lvls, unique(v))
    tbl <- table(v)
    tot <- sum(tbl)
    for (lv in names(tbl)) {
      rows[[length(rows) + 1L]] <- data.frame(
        variable = labels[i], level = lv, pct = 100.0 * as.numeric(tbl[[lv]]) / tot,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) return(NULL)
  ldf <- do.call(rbind, rows)
  jaspGraphsNg::vl_chart(ldf) |>
    jaspGraphsNg::vl_mark_bar() |>
    jaspGraphsNg::vl_encode(
      y     = jaspGraphsNg::vl_n("variable", title = NULL, sort = labels),
      x     = jaspGraphsNg::vl_q("pct", title = "Percentage (%)", stack = "normalize"),
      color = jaspGraphsNg::vl_n("level", title = "Level", sort = all_lvls),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("variable:N", title = "Variable"),
        jaspGraphsNg::vl_tooltip("level:N", title = "Level"),
        jaspGraphsNg::vl_tooltip("pct:Q", format = ".1f", title = "Percent (%)")
      )
    ) |>
    jaspGraphsNg::vl_properties(width = 500L, height = max(140L, 48L * length(vars) + 60L))
}

.plot_heatmap <- function(raw_vec, horiz_vec, vert_vec, val_label, h_label, v_label,
                          is_numeric_var, stat = "mean",
                          display_value = FALSE, show_legend = FALSE) {
  hv <- as.character(horiz_vec); vv <- as.character(vert_vec)
  ok <- !is.na(hv) & nzchar(hv) & !is.na(vv) & nzchar(vv)
  if (isTRUE(is_numeric_var)) {
    xv <- suppressWarnings(as.numeric(raw_vec))
    ok <- ok & is.finite(xv)
    xv <- xv[ok]
  } else {
    xv <- as.character(raw_vec)
    ok <- ok & !is.na(xv) & nzchar(xv)
    xv <- xv[ok]
  }
  hv <- hv[ok]; vv <- vv[ok]
  if (length(hv) == 0L) return(NULL)

  hlvls <- unique(hv); vlvls <- unique(vv)
  rows <- list()
  for (h in hlvls) {
    for (v in vlvls) {
      sub <- xv[hv == h & vv == v]
      if (length(sub) == 0L) next
      cell_val <- if (identical(stat, "length")) {
        as.numeric(length(sub))
      } else if (isTRUE(is_numeric_var)) {
        if (identical(stat, "median")) stats::median(sub)
        else if (identical(stat, "identity")) sub[1L]
        else mean(sub)
      } else {
        tbl <- table(sub)
        as.numeric(max(tbl))
      }
      rows[[length(rows) + 1L]] <- data.frame(
        h = h, v = v, val = cell_val, lbl = sprintf("%.2f", cell_val), stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) return(NULL)
  hdf <- do.call(rbind, rows)
  leg <- if (isTRUE(show_legend)) jaspGraphsNg::vl_legend(title = val_label) else NULL
  tiles <- jaspGraphsNg::vl_chart(hdf) |>
    jaspGraphsNg::vl_mark_rect() |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_n("h", title = h_label, sort = hlvls),
      y     = jaspGraphsNg::vl_n("v", title = v_label, sort = vlvls),
      color = jaspGraphsNg::vl_q("val", title = val_label, legend = leg),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("h:N", title = h_label),
        jaspGraphsNg::vl_tooltip("v:N", title = v_label),
        jaspGraphsNg::vl_tooltip("val:Q", format = ".3f", title = val_label)
      )
    )
  if (isTRUE(display_value)) {
    txt <- jaspGraphsNg::vl_chart(hdf) |>
      jaspGraphsNg::vl_mark_text(fontSize = 11) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_n("h", sort = hlvls), y = jaspGraphsNg::vl_n("v", sort = vlvls), text = jaspGraphsNg::vl_n("lbl"))
    return(jaspGraphsNg::vl_layer(list(tiles, txt)) |> jaspGraphsNg::vl_properties(width = 460L, height = 340L))
  }
  tiles |> jaspGraphsNg::vl_properties(width = 460L, height = 340L)
}
