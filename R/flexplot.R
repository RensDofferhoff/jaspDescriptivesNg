# NEO JASP Flexplot analysis (`flexplot`) — R NG port of Official `jaspDescriptives::flexplot`.
# Delegates chart rendering, quantile binning, beeswarm jitter, and summary intervals to
# `jaspGraphsNg::jg_render_flexplot()` with `.fit_smoother_1d()` (`stats::loess` / `stats::lm`).

FlexplotOptions <- jaspNg::jasp_options(
  dependent    = jaspNg::opt_var(default = NULL),
  variables    = jaspNg::opt_vars(default = character(0)),
  paneled_vars = jaspNg::opt_vars(default = character(0), alias = "paneledVars"),
  # Point controls
  alpha        = jaspNg::opt_number(default = 0.4, min = 0.0, max = 1.0),
  jitx         = jaspNg::opt_number(default = 0.1, min = 0.0, max = 0.5),
  jity         = jaspNg::opt_number(default = 0.0, min = 0.0, max = 0.5),
  # Visual statistics
  confidence   = jaspNg::opt_bool(default = FALSE),
  type         = jaspNg::opt_enum(
    c("Loess", "Regression", "Quadratic", "Cubic", "None"),
    default = "Loess",
    alias   = "fittedLineType"
  ),
  intervals    = jaspNg::opt_enum(
    c("Quartiles", "Standard errors", "Standard deviations"),
    default = "Quartiles"
  ),
  # Appearance & ghost lines
  theme        = jaspNg::opt_enum(
    c("JASP", "Black and white", "Minimal", "Classic", "Dark"),
    default = "JASP"
  ),
  palette      = jaspNg::opt_enum(
    c("GGplot Default", "Nature", "AAAS", "Lancet", "JCO", "Tron"),
    default = "GGplot Default"
  ),
  bw           = jaspNg::opt_bool(default = FALSE),
  ghost        = jaspNg::opt_bool(default = TRUE, alias = "ghostLine"),
  # Plot labels
  name_x       = jaspNg::opt_string(default = "", alias = "nameX"),
  name_y       = jaspNg::opt_string(default = "", alias = "nameY"),
  name_legend  = jaspNg::opt_string(default = "", alias = "nameLegend"),
  name_cols    = jaspNg::opt_string(default = "", alias = "nameCols"),
  name_rows    = jaspNg::opt_string(default = "", alias = "nameRows"),
  # Wrapper sizing
  plot_width   = jaspNg::opt_int(default = 600L, min = 100L, max = 2400L),
  plot_height  = jaspNg::opt_int(default = 450L, min = 100L, max = 2400L)
)

.build_flexplot_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(sub,
           dependent,
           dep_type_decl,
           variables,
           var_types_decl,
           paneled_vars,
           panel_types_decl,
           alpha,
           jitx,
           jity,
           confidence,
           fit_type,
           intervals,
           palette,
           bw,
           ghost,
           name_x,
           name_y,
           name_legend,
           name_cols,
           name_rows,
           width = 600L,
           height = 450L) {
    df_raw <- sub$to_data_frame(include_row_id = TRUE)
    if (nrow(df_raw) == 0L) {
      return(list(error = "Dataset contains no rows."))
    }

    rids <- as.integer(df_raw[["__row_id"]])
    used_cols <- unique(c(dependent, variables, paneled_vars))

    decl_map <- stats::setNames(rep("", length(used_cols)), used_cols)
    decl_map[[dependent]] <- as.character(dep_type_decl %||% "")[1L]
    for (i in seq_along(variables)) {
      c_nm <- variables[i]
      if (!nzchar(decl_map[[c_nm]]) && i <= length(var_types_decl)) {
        decl_map[[c_nm]] <- as.character(var_types_decl[i] %||% "")[1L]
      }
    }
    for (i in seq_along(paneled_vars)) {
      c_nm <- paneled_vars[i]
      if (!nzchar(decl_map[[c_nm]]) && i <= length(panel_types_decl)) {
        decl_map[[c_nm]] <- as.character(panel_types_decl[i] %||% "")[1L]
      }
    }

    display_names <- stats::setNames(
      vapply(used_cols, function(c_nm) sub$display_name(c_nm), character(1L)),
      used_cols
    )
    numeric_cols <- stats::setNames(
      vapply(used_cols, function(c_nm) {
        meta <- .safe_col_meta(sub, c_nm)
        .is_numeric_vec(df_raw[[c_nm]], meta = meta, decl_type = decl_map[[c_nm]])
      }, logical(1L)),
      used_cols
    )
    level_orders <- list()
    for (c_nm in used_cols) {
      if (!isTRUE(numeric_cols[[c_nm]])) {
        level_orders[[c_nm]] <- jaspNg::jasp_factor_levels(df_raw[[c_nm]])
      }
    }

    jaspGraphsNg::jg_render_flexplot(
      df            = df_raw,
      dependent     = dependent,
      variables     = variables,
      paneled_vars  = paneled_vars,
      display_names = display_names,
      numeric_cols  = numeric_cols,
      level_orders  = level_orders,
      row_ids       = rids,
      selectable    = TRUE,
      alpha         = as.numeric(alpha),
      jitx          = as.numeric(jitx),
      jity          = as.numeric(jity),
      confidence    = isTRUE(confidence),
      fit_type      = as.character(fit_type),
      intervals     = as.character(intervals),
      palette       = as.character(palette),
      bw            = isTRUE(bw),
      ghost         = isTRUE(ghost),
      name_x        = as.character(name_x),
      name_y        = as.character(name_y),
      name_legend   = as.character(name_legend),
      name_cols     = as.character(name_cols),
      name_rows     = as.character(name_rows),
      width         = as.integer(width),
      height        = as.integer(height),
      smoother_fn   = .fit_smoother_1d
    )
  }

#' Flexplot analysis (`jaspDescriptivesNg`).
#' @export
flexplot <- jaspNg::jasp_analysis(
  "flexplot",
  options    = FlexplotOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  dep <- opts$dependent
  if (is.null(dep) || !nzchar(dep)) {
    report$callout(
      id      = "flexplot_empty",
      content = "Assign a Dependent Variable to generate a Flexplot.",
      level   = "info",
      title   = "Flexplot"
    )
    return(report)
  }

  variables <- if (length(opts$variables) > 2L) opts$variables[1:2] else opts$variables
  paneled   <- if (length(opts$paneled_vars) > 2L) opts$paneled_vars[1:2] else opts$paneled_vars
  proj_cols <- unique(c(dep, variables, paneled))
  sub <- data$select(proj_cols)

  dep_type_decl    <- jaspNg::jasp_qml_type(opts, "dependent", default = "") %||% ""
  var_types_all    <- jaspNg::jasp_qml_types(opts, "variables")
  var_types_decl   <- if (length(variables) > 0L && length(var_types_all) > 0L) {
    var_types_all[seq_len(min(length(variables), length(var_types_all)))]
  } else {
    character(0)
  }
  panel_types_all  <- jaspNg::jasp_qml_types(opts, "paneled_vars")
  panel_types_decl <- if (length(paneled) > 0L && length(panel_types_all) > 0L) {
    panel_types_all[seq_len(min(length(paneled), length(panel_types_all)))]
  } else {
    character(0)
  }

  out <- .build_flexplot_step(
    sub              = sub,
    dependent        = dep,
    dep_type_decl    = dep_type_decl,
    variables        = variables,
    var_types_decl   = var_types_decl,
    paneled_vars     = paneled,
    panel_types_decl = panel_types_decl,
    alpha            = opts$alpha,
    jitx             = opts$jitx,
    jity             = opts$jity,
    confidence       = opts$confidence,
    fit_type         = opts$type,
    intervals        = opts$intervals,
    palette          = opts$palette,
    bw               = opts$bw,
    ghost            = if (length(paneled) > 0L) isTRUE(opts$ghost) else FALSE,
    name_x           = opts$name_x,
    name_y           = opts$name_y,
    name_legend      = opts$name_legend,
    name_cols        = opts$name_cols,
    name_rows        = opts$name_rows,
    width            = opts$plot_width,
    height           = opts$plot_height
  )

  if (!is.null(out$error)) {
    report$callout(
      id      = "flexplot_err",
      content = as.character(out$error),
      level   = "warning",
      title   = "Flexplot"
    )
  } else {
    report$plot(
      id            = "flexplot_main",
      title         = "Flexplot",
      spec_or_chart = out$chart,
      caption       = "Fife, D. A. (2022). Flexplot: Graphically-based data analysis. Psychological Methods, 27(4):477-496.",
      width         = out$width,
      height        = out$height
    )
  }

  report
}
