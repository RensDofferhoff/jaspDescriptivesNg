# NEO JASP Plot Builder (`jaspPlotBuilder`) — R NG multi-tab interactive Vega-Lite v6 port.
# 1:1 parity with `jaspPlotBuilder.qml` and Python `jasp_descriptives/plot_builder.py`.
# Uses `opt_list(item_schema = PlotBuilderTabSchema)` + loop-outside-`jasp_step()` with Salsa Mode B
# so editing Tab 2 or renaming unread tab titles (`tab$value`) hits 100% CAS on Tab 1!

# ── Nested ComponentsList Row Schemas ────────────────────────────────────────

.PB_X_RENAMER_SCHEMA <- jaspNg::jasp_options(
  originalXLabel = jaspNg::opt_string(default = ""),
  newXLabel      = jaspNg::opt_string(default = "")
)

.PB_Y_RENAMER_SCHEMA <- jaspNg::jasp_options(
  originalYLabel = jaspNg::opt_string(default = ""),
  newYLabel      = jaspNg::opt_string(default = "")
)

.PB_COLOR_RENAMER_SCHEMA <- jaspNg::jasp_options(
  originalColorLabel = jaspNg::opt_string(default = ""),
  newColorLabel      = jaspNg::opt_string(default = "")
)

.PB_ANNOTATION_SCHEMA <- jaspNg::jasp_options(
  annotationText     = jaspNg::opt_string(default = ""),
  annotationX        = jaspNg::opt_any(default = NULL),
  annotationY        = jaspNg::opt_any(default = NULL),
  annotationSize     = jaspNg::opt_number(default = 4.5),
  colorText          = jaspNg::opt_string(default = "black"),
  ColumnAnnotation   = jaspNg::opt_string(default = ""),
  RMColumnAnnotation = jaspNg::opt_string(default = ""),
  RowAnnotation      = jaspNg::opt_string(default = ""),
  RMRowAnnotation    = jaspNg::opt_string(default = ""),
  GridAnnotation     = jaspNg::opt_string(default = ""),
  RMGridAnnotation   = jaspNg::opt_string(default = "")
)

.PB_PAIRWISE_SCHEMA <- jaspNg::jasp_options(
  group1            = jaspNg::opt_string(default = ""),
  group2            = jaspNg::opt_string(default = ""),
  pAdj              = jaspNg::opt_string(default = ""),
  tipLengthPValue   = jaspNg::opt_number(default = 0.03),
  bracketSizePValue = jaspNg::opt_number(default = 0.3),
  GroupPValue       = jaspNg::opt_string(default = ""),
  RMGroupPValue     = jaspNg::opt_string(default = ""),
  ColumnPValue      = jaspNg::opt_string(default = ""),
  RMColumnPValue    = jaspNg::opt_string(default = ""),
  RowPValue         = jaspNg::opt_string(default = ""),
  RMRowPValue       = jaspNg::opt_string(default = ""),
  GridPValue        = jaspNg::opt_string(default = ""),
  RMGridPValue      = jaspNg::opt_string(default = "")
)

.PB_COMP_LINE_SCHEMA <- jaspNg::jasp_options(
  textAnnotationline         = jaspNg::opt_string(default = ""),
  xAnnotation                = jaspNg::opt_any(default = NULL),
  xendAnnotation             = jaspNg::opt_any(default = NULL),
  yAnnotation                = jaspNg::opt_any(default = NULL),
  yendAnnotation             = jaspNg::opt_any(default = NULL),
  ColumnAnnotationCompLine   = jaspNg::opt_string(default = ""),
  RowAnnotationCompLine      = jaspNg::opt_string(default = ""),
  GridAnnotationCompLine     = jaspNg::opt_string(default = ""),
  RMColumnCompLine           = jaspNg::opt_string(default = ""),
  RMRowCompLine              = jaspNg::opt_string(default = ""),
  RMGridCompLine             = jaspNg::opt_string(default = ""),
  colorAnnotationLine        = jaspNg::opt_string(default = "black"),
  textSizeAnnotationLine     = jaspNg::opt_number(default = 5.5),
  textDistanceAnnotationLine = jaspNg::opt_number(default = 0.5)
)

.PB_ROW_SPEC_SCHEMA <- jaspNg::jasp_options(
  plotIDs               = jaspNg::opt_string(default = ""),
  rowHeightsColumn      = jaspNg::opt_string(default = ""),
  labelsColumn          = jaspNg::opt_string(default = ""),
  getCommonLegendColumn = jaspNg::opt_bool(default = FALSE)
)

.PB_FULL_ROW_SPEC_SCHEMA <- jaspNg::jasp_options(
  plotIDsFullRow      = jaspNg::opt_string(default = ""),
  relWidthsFullRow    = jaspNg::opt_string(default = ""),
  labelsFullRow       = jaspNg::opt_string(default = ""),
  getCommonLegendRows = jaspNg::opt_bool(default = FALSE)
)

.PB_COLORS_ALL_CHOICES <- c(
  "jaspPalette", "colorblind", "colorblind2", "colorblind3", "sportsTeamsNBA",
  "ggplot2", "grandBudapest", "gray", "blue",
  "colors_discrete_friendly", "colors_discrete_seaside", "colors_discrete_apple",
  "colors_discrete_friendly_long", "colors_discrete_okabeito", "colors_discrete_ibm",
  "colors_discrete_metro", "colors_discrete_candy", "colors_discrete_alger",
  "colors_discrete_rainbow", "colors_continuous_viridis", "colors_continuous_magma",
  "colors_continuous_inferno", "colors_continuous_plasma", "colors_continuous_cividis",
  "colors_continuous_rocket", "colors_continuous_mako", "colors_continuous_turbo",
  "colors_continuous_bluepinkyellow", "colors_diverging_blue2red",
  "colors_diverging_blue2brown", "colors_diverging_BuRd", "colors_diverging_BuYlRd",
  "colors_diverging_spectral", "colors_diverging_icefire"
)

# ── Per-Tab Schema (1:1 parity with `jaspPlotBuilder.qml`) ───────────────────

PlotBuilderTabSchema <- jaspNg::jasp_options(
  # UI-only tab label — NEVER read inside `.build_plot_builder_tab_step()` so renaming tabs hits CAS!
  value = jaspNg::opt_string(default = "Plot 1"),

  # Design mode
  isRM             = jaspNg::opt_enum(c("noRM", "RM"), default = "noRM"),
  deleteNAListwise = jaspNg::opt_bool(default = TRUE),

  # Non-RM variable assignments
  variableXPlotBuilder            = jaspNg::opt_var(default = NULL),
  variableYPlotBuilder            = jaspNg::opt_var(default = NULL),
  variableColorPlotBuilder        = jaspNg::opt_var(default = NULL),
  columnsvariableSplitPlotBuilder = jaspNg::opt_var(default = NULL),
  rowsvariableSplitPlotBuilder    = jaspNg::opt_var(default = NULL),
  gridVariablePlotBuilder         = jaspNg::opt_var(default = NULL),

  # RM variable assignments
  allVariablesListRM      = jaspNg::opt_any(default = NULL),
  repeatedMeasuresFactors = jaspNg::opt_list(default = list()),
  repeatedMeasuresCells   = jaspNg::opt_vars(default = character(0)),
  betweenSubjectFactors   = jaspNg::opt_vars(default = character(0)),
  covariates              = jaspNg::opt_vars(default = character(0)),
  xVarRM                  = jaspNg::opt_string(default = ""),
  groupVarRM              = jaspNg::opt_string(default = ""),
  colSplitRM              = jaspNg::opt_string(default = ""),
  rowSplitRM              = jaspNg::opt_string(default = ""),
  gridVarRM               = jaspNg::opt_string(default = ""),

  # Individual data points
  addDataPoint            = jaspNg::opt_bool(default = FALSE),
  pointsizePlotBuilder    = jaspNg::opt_number(default = 3.0),
  sizeByVariable          = jaspNg::opt_bool(default = FALSE),
  sizeVariablePlotBuilder = jaspNg::opt_var(default = NULL),
  pointSizeMin            = jaspNg::opt_number(default = 1.0),
  pointSizeMax            = jaspNg::opt_number(default = 4.0),
  shapebyVariable         = jaspNg::opt_bool(default = FALSE),
  pointShapeVariable      = jaspNg::opt_var(default = NULL),
  jitterhPlotBuilder      = jaspNg::opt_number(default = 0.3),
  jitterwPlotBuilder      = jaspNg::opt_number(default = 0.3),
  alphaPlotBuilder        = jaspNg::opt_number(default = 0.5),
  pointDodgePlotBuilder   = jaspNg::opt_number(default = 0.8),
  blackOutlineDataPoint   = jaspNg::opt_bool(default = FALSE),
  whiteBorder             = jaspNg::opt_bool(default = FALSE),
  emptyCircles            = jaspNg::opt_bool(default = FALSE),

  # Ellipse & RM connecting lines
  addStatEllipse       = jaspNg::opt_bool(default = FALSE),
  ellipseType          = jaspNg::opt_enum(c("t", "norm", "euclid"), default = "t"),
  fillEllipse          = jaspNg::opt_number(default = 0.2),
  levelEllipse         = jaspNg::opt_number(default = 0.95),
  connectRMPlotBuilder = jaspNg::opt_bool(default = FALSE),
  lineRMtransparency   = jaspNg::opt_number(default = 0.5),
  lineRMsize           = jaspNg::opt_number(default = 0.5),

  # Histogram & Density
  addHistogram              = jaspNg::opt_bool(default = FALSE),
  binsPlotBuilder           = jaspNg::opt_number(default = 30.0),
  alphaHistogramPlotBuilder = jaspNg::opt_number(default = 0.8),
  blackHistogramOutline     = jaspNg::opt_bool(default = FALSE),
  addDensity                = jaspNg::opt_bool(default = FALSE),
  densityOverlayMode        = jaspNg::opt_enum(c("count", "scaled"), default = "count"),
  alphaDensityPlotBuilder   = jaspNg::opt_number(default = 0.8),
  lineWidthDensity          = jaspNg::opt_number(default = 0.8),
  blackDensityOutline       = jaspNg::opt_bool(default = FALSE),

  # Boxplot & Violin
  addBoxplot                    = jaspNg::opt_bool(default = FALSE),
  dodgeBoxplotPlotBuilder       = jaspNg::opt_number(default = 0.8),
  alphaBoxplotPlotBuilder       = jaspNg::opt_number(default = 0.8),
  widthBoxplotPlotBuilder       = jaspNg::opt_number(default = 0.6),
  widthLineBoxplotPlotBuilder   = jaspNg::opt_number(default = 0.8),
  widthWhiskersPlotBuilder      = jaspNg::opt_number(default = 0.3),
  outlierBoxplotPlotBuilder     = jaspNg::opt_bool(default = FALSE),
  outlierSizeBoxplotPlotBuilder = jaspNg::opt_number(default = 1.0),
  outlierCoefBoxplotPlotBuilder = jaspNg::opt_number(default = 1.5),
  blackOutlineBoxplot           = jaspNg::opt_bool(default = TRUE),
  whiteOutlineBoxplot           = jaspNg::opt_bool(default = FALSE),

  addViolin                      = jaspNg::opt_bool(default = FALSE),
  drawQuantilesViolinPlotBuilder = jaspNg::opt_string(default = "0.25, 0.5, 0.75"),
  alphaViolinPlotBuilder         = jaspNg::opt_number(default = 0.8),
  dodgeViolinPlotBuilder         = jaspNg::opt_number(default = 0.8),
  linewidthViolinPlotBuilder     = jaspNg::opt_number(default = 0.8),
  trimViolinPlotBuilder          = jaspNg::opt_bool(default = FALSE),
  scaleViolinPlotBuilder         = jaspNg::opt_enum(c("area", "count", "width"), default = "width"),
  blackOutlineViolin             = jaspNg::opt_bool(default = FALSE),
  whiteOutlineViolin             = jaspNg::opt_bool(default = FALSE),

  # Count geometries
  addCountBar            = jaspNg::opt_bool(default = FALSE),
  dodgeCountBar          = jaspNg::opt_number(default = 0.8),
  barwidthCountBar       = jaspNg::opt_number(default = 0.8),
  alphaCountBar          = jaspNg::opt_number(default = 1.0),
  addCountDash           = jaspNg::opt_bool(default = FALSE),
  dodgeCountDash         = jaspNg::opt_number(default = 0.8),
  linewidthCountDash     = jaspNg::opt_number(default = 1.0),
  dashwidthCountDash     = jaspNg::opt_number(default = 0.8),
  alphaCountDash         = jaspNg::opt_number(default = 1.0),
  blackOutlineCountDash  = jaspNg::opt_bool(default = FALSE),
  addCountLine           = jaspNg::opt_bool(default = FALSE),
  dodgeCountLine         = jaspNg::opt_number(default = 0.8),
  linewidthCountLine     = jaspNg::opt_number(default = 1.0),
  alphaCountLine         = jaspNg::opt_number(default = 1.0),
  blackOutlineCountLine  = jaspNg::opt_bool(default = FALSE),
  addCountArea           = jaspNg::opt_bool(default = FALSE),
  dodgeCountArea         = jaspNg::opt_number(default = 0.8),
  alphaCountArea         = jaspNg::opt_number(default = 1.0),
  addCountDot            = jaspNg::opt_bool(default = FALSE),
  dodgeCountDot          = jaspNg::opt_number(default = 0.8),
  sizeCountDot           = jaspNg::opt_number(default = 5.0),
  alphaCountDot          = jaspNg::opt_number(default = 1.0),
  blackOutlineCountDot   = jaspNg::opt_bool(default = FALSE),
  whiteOutlineCountDot   = jaspNg::opt_bool(default = FALSE),
  addCountValue          = jaspNg::opt_bool(default = FALSE),
  fontsizeCountValue     = jaspNg::opt_number(default = 14.0),
  accuracyCountValue     = jaspNg::opt_number(default = 0.1),
  alphaCountValue        = jaspNg::opt_number(default = 1.0),
  hjustCountValue        = jaspNg::opt_number(default = 0.5),
  vjustCountValue        = jaspNg::opt_number(default = -0.5),
  blackOutlineCountValue = jaspNg::opt_bool(default = FALSE),

  # Sum geometries
  addSumBar            = jaspNg::opt_bool(default = FALSE),
  dodgeSumBar          = jaspNg::opt_number(default = 0.8),
  widthSumBar          = jaspNg::opt_number(default = 0.8),
  alphaSumBar          = jaspNg::opt_number(default = 1.0),
  addSumDash           = jaspNg::opt_bool(default = FALSE),
  dodgeSumDash         = jaspNg::opt_number(default = 0.8),
  widthSumDash         = jaspNg::opt_number(default = 0.8),
  linewidthSumDash     = jaspNg::opt_number(default = 1.0),
  alphaSumDash         = jaspNg::opt_number(default = 1.0),
  blackOutlineSumDash  = jaspNg::opt_bool(default = FALSE),
  addSumLine           = jaspNg::opt_bool(default = FALSE),
  dodgeSumLine         = jaspNg::opt_number(default = 0.8),
  linewidthSumLine     = jaspNg::opt_number(default = 0.5),
  alphaSumLine         = jaspNg::opt_number(default = 1.0),
  blackOutlineSumLine  = jaspNg::opt_bool(default = FALSE),
  addSumArea           = jaspNg::opt_bool(default = FALSE),
  dodgeSumArea         = jaspNg::opt_number(default = 0.8),
  linewidthSumArea     = jaspNg::opt_number(default = 0.5),
  alphaSumArea         = jaspNg::opt_number(default = 1.0),
  addSumDot            = jaspNg::opt_bool(default = FALSE),
  dodgeSumDot          = jaspNg::opt_number(default = 0.8),
  sizeSumDot           = jaspNg::opt_number(default = 5.0),
  alphaSumDot          = jaspNg::opt_number(default = 1.0),
  blackOutlineSumDot   = jaspNg::opt_bool(default = FALSE),
  whiteOutlineSumDot   = jaspNg::opt_bool(default = FALSE),
  addSumValue          = jaspNg::opt_bool(default = FALSE),
  fontsizeSumValue     = jaspNg::opt_number(default = 14.0),
  accuracySumValue     = jaspNg::opt_number(default = 0.1),
  alphaSumValue        = jaspNg::opt_number(default = 1.0),
  hjustSumValue        = jaspNg::opt_number(default = 0.5),
  vjustSumValue        = jaspNg::opt_number(default = -0.5),
  blackOutlineSumValue = jaspNg::opt_bool(default = FALSE),

  # Proportions
  propMode           = jaspNg::opt_enum(c("absolute", "relative"), default = "absolute"),
  addBarStack        = jaspNg::opt_bool(default = FALSE),
  reverseBarStack    = jaspNg::opt_bool(default = FALSE),
  alphaBarStack      = jaspNg::opt_number(default = 0.8),
  addAreaStack       = jaspNg::opt_bool(default = FALSE),
  reverseAreaStack   = jaspNg::opt_bool(default = FALSE),
  alphaAreaStack     = jaspNg::opt_number(default = 0.4),
  linewidthAreaStack = jaspNg::opt_number(default = 0.25),
  replaceNaAreaStack = jaspNg::opt_bool(default = FALSE),

  # Mean geometries
  addMeanBar            = jaspNg::opt_bool(default = FALSE),
  dodgeMeanBar          = jaspNg::opt_number(default = 0.8),
  widthMeanBar          = jaspNg::opt_number(default = 0.8),
  alphaMeanBar          = jaspNg::opt_number(default = 1.0),
  addMeanDash           = jaspNg::opt_bool(default = FALSE),
  dodgeMeanDash         = jaspNg::opt_number(default = 0.8),
  dashwidthMeanDash     = jaspNg::opt_number(default = 0.8),
  linewidthMeanDash     = jaspNg::opt_number(default = 1.0),
  alphaMeanDash         = jaspNg::opt_number(default = 1.0),
  blackOutlineMeanDash  = jaspNg::opt_bool(default = FALSE),
  addMeanLine           = jaspNg::opt_bool(default = FALSE),
  dodgeMeanLine         = jaspNg::opt_number(default = 0.8),
  linewidthMeanLine     = jaspNg::opt_number(default = 1.0),
  alphaMeanLine         = jaspNg::opt_number(default = 1.0),
  blackOutlineMeanLine  = jaspNg::opt_bool(default = FALSE),
  addMeanArea           = jaspNg::opt_bool(default = FALSE),
  dodgeMeanArea         = jaspNg::opt_number(default = 0.8),
  linewidthMeanArea     = jaspNg::opt_number(default = 1.0),
  alphaMeanArea         = jaspNg::opt_number(default = 1.0),
  addMeanDot            = jaspNg::opt_bool(default = FALSE),
  dodgeMeanDot          = jaspNg::opt_number(default = 0.8),
  sizeMeanDot           = jaspNg::opt_number(default = 5.0),
  alphaMeanDot          = jaspNg::opt_number(default = 1.0),
  blackOutlineMeanDot   = jaspNg::opt_bool(default = FALSE),
  whiteOutlineMeanDot   = jaspNg::opt_bool(default = FALSE),
  addMeanValue          = jaspNg::opt_bool(default = FALSE),
  dodgeMeanValue        = jaspNg::opt_number(default = 0.8),
  fontsizeMeanValue     = jaspNg::opt_number(default = 14.0),
  accuracyMeanValue     = jaspNg::opt_number(default = 0.1),
  alphaMeanValue        = jaspNg::opt_number(default = 1.0),
  hjustMeanValue        = jaspNg::opt_number(default = 0.5),
  vjustMeanValue        = jaspNg::opt_number(default = -0.5),
  blackOutlineMeanValue = jaspNg::opt_bool(default = FALSE),

  # Median geometries
  addMedianBar            = jaspNg::opt_bool(default = FALSE),
  dodgeMedianBar          = jaspNg::opt_number(default = 0.8),
  widthMedianBar          = jaspNg::opt_number(default = 0.8),
  alphaMedianBar          = jaspNg::opt_number(default = 1.0),
  addMedianDash           = jaspNg::opt_bool(default = FALSE),
  dodgeMedianDash         = jaspNg::opt_number(default = 0.8),
  dashwidthMedianDash     = jaspNg::opt_number(default = 0.8),
  linewidthMedianDash     = jaspNg::opt_number(default = 1.0),
  alphaMedianDash         = jaspNg::opt_number(default = 1.0),
  blackOutlineMedianDash  = jaspNg::opt_bool(default = FALSE),
  addMedianLine           = jaspNg::opt_bool(default = FALSE),
  dodgeMedianLine         = jaspNg::opt_number(default = 0.8),
  linewidthMedianLine     = jaspNg::opt_number(default = 1.0),
  alphaMedianLine         = jaspNg::opt_number(default = 1.0),
  blackOutlineMedianLine  = jaspNg::opt_bool(default = FALSE),
  addMedianArea           = jaspNg::opt_bool(default = FALSE),
  dodgeMedianArea         = jaspNg::opt_number(default = 0.8),
  linewidthMedianArea     = jaspNg::opt_number(default = 1.0),
  alphaMedianArea         = jaspNg::opt_number(default = 1.0),
  addMedianDot            = jaspNg::opt_bool(default = FALSE),
  dodgeMedianDot          = jaspNg::opt_number(default = 0.8),
  sizeMedianDot           = jaspNg::opt_number(default = 5.0),
  alphaMedianDot          = jaspNg::opt_number(default = 1.0),
  blackOutlineMedianDot   = jaspNg::opt_bool(default = FALSE),
  whiteOutlineMedianDot   = jaspNg::opt_bool(default = FALSE),
  addMedianValue          = jaspNg::opt_bool(default = FALSE),
  fontsizeMedianValue     = jaspNg::opt_number(default = 14.0),
  accuracyMedianValue     = jaspNg::opt_number(default = 0.1),
  alphaMedianValue        = jaspNg::opt_number(default = 1.0),
  hjustMedianValue        = jaspNg::opt_number(default = 0.5),
  vjustMedianValue        = jaspNg::opt_number(default = -0.5),
  blackOutlineMedianValue = jaspNg::opt_bool(default = FALSE),

  # Error bars & ribbons
  addSEMErrorBar           = jaspNg::opt_bool(default = FALSE),
  dodgeSEMErrorBar         = jaspNg::opt_number(default = 0.8),
  widthSEMErrorBar         = jaspNg::opt_number(default = 0.3),
  linewidthSEMErrorBar     = jaspNg::opt_number(default = 1.0),
  transparencySEMErrorBar  = jaspNg::opt_number(default = 1.0),
  blackOutlineSEMErrorBar  = jaspNg::opt_bool(default = FALSE),
  addRangeErrorBar         = jaspNg::opt_bool(default = FALSE),
  dodgeRangeErrorBar       = jaspNg::opt_number(default = 0.8),
  widthRangeErrorBar       = jaspNg::opt_number(default = 0.3),
  linewidthRangeErrorBar   = jaspNg::opt_number(default = 1.0),
  transparencyRangeErrorBar = jaspNg::opt_number(default = 1.0),
  blackOutlineRangeErrorBar = jaspNg::opt_bool(default = FALSE),
  addSDErrorBar            = jaspNg::opt_bool(default = FALSE),
  dodgeSDErrorBar          = jaspNg::opt_number(default = 0.8),
  widthSDErrorBar          = jaspNg::opt_number(default = 0.3),
  linewidthSDErrorBar      = jaspNg::opt_number(default = 1.0),
  transparencySDErrorBar   = jaspNg::opt_number(default = 1.0),
  blackOutlineSDErrorBar   = jaspNg::opt_bool(default = FALSE),
  addCI95ErrorBar          = jaspNg::opt_bool(default = FALSE),
  dodgeCI95ErrorBar        = jaspNg::opt_number(default = 0.8),
  widthCI95ErrorBar        = jaspNg::opt_number(default = 0.3),
  linewidthCI95ErrorBar    = jaspNg::opt_number(default = 1.0),
  transparencyCI95ErrorBar = jaspNg::opt_number(default = 1.0),
  blackOutlineCI95ErrorBar = jaspNg::opt_bool(default = FALSE),

  addSemRibbon           = jaspNg::opt_bool(default = FALSE),
  alphaSemRibbon         = jaspNg::opt_number(default = 0.4),
  blackOutlineSemRibbon  = jaspNg::opt_bool(default = FALSE),
  addRangeRibbon         = jaspNg::opt_bool(default = FALSE),
  alphaRangeRibbon       = jaspNg::opt_number(default = 0.4),
  blackOutlineRangeRibbon = jaspNg::opt_bool(default = FALSE),
  addSdRibbon            = jaspNg::opt_bool(default = FALSE),
  alphaSdRibbon          = jaspNg::opt_number(default = 0.4),
  blackOutlineSdRibbon   = jaspNg::opt_bool(default = FALSE),
  addCi95Ribbon          = jaspNg::opt_bool(default = FALSE),
  alphaCi95Ribbon        = jaspNg::opt_number(default = 0.4),
  blackOutlineCi95Ribbon = jaspNg::opt_bool(default = FALSE),

  # Curve fit, reference & identity lines
  addCurveFitPlotBuilder       = jaspNg::opt_bool(default = FALSE),
  curvaFitMethod               = jaspNg::opt_enum(c("lm", "loess"), default = "lm"),
  linewidthCurveFit            = jaspNg::opt_number(default = 1.0),
  dodgeCurveFit                = jaspNg::opt_number(default = 0.8),
  transparencyCurveFit         = jaspNg::opt_number(default = 0.2),
  seCurveFit                   = jaspNg::opt_bool(default = TRUE),
  blackOutlineCurveFit         = jaspNg::opt_bool(default = FALSE),
  addReferenceLinePlotBuilder  = jaspNg::opt_bool(default = FALSE),
  xReferenceLine               = jaspNg::opt_string(default = ""),
  yReferenceLine               = jaspNg::opt_string(default = ""),
  linewidhtReferenceLines      = jaspNg::opt_number(default = 1.0),
  colorReferenceLine           = jaspNg::opt_string(default = "lightgray"),
  addIdentityLinePlotBuilder   = jaspNg::opt_bool(default = FALSE),
  reversedirectionIdentityLine = jaspNg::opt_bool(default = FALSE),
  colorIdentityLine            = jaspNg::opt_string(default = "lightgray"),

  # Axis controls
  titleXPlotBuilder = jaspNg::opt_string(default = ""),
  limitFromX        = jaspNg::opt_string(default = ""),
  limitToX          = jaspNg::opt_string(default = ""),
  breakFromX        = jaspNg::opt_string(default = ""),
  breakToX          = jaspNg::opt_string(default = ""),
  breakByX          = jaspNg::opt_string(default = ""),
  rotateXLabel      = jaspNg::opt_bool(default = FALSE),
  cutShortScale     = jaspNg::opt_bool(default = FALSE),
  XPaddingFirst     = jaspNg::opt_number(default = 0.05),
  XPaddingSecond    = jaspNg::opt_number(default = 0.05),
  enableSort        = jaspNg::opt_bool(default = FALSE),
  sortXLabelsOrder  = jaspNg::opt_string(default = "Increasing"),
  aggregationFun    = jaspNg::opt_string(default = "mean"),
  xAxisLabelRenamer = jaspNg::opt_list(default = list(), item_schema = .PB_X_RENAMER_SCHEMA),

  titleYPlotBuilder = jaspNg::opt_string(default = ""),
  limitFromY        = jaspNg::opt_string(default = ""),
  limitToY          = jaspNg::opt_string(default = ""),
  breakFromY        = jaspNg::opt_string(default = ""),
  breakToY          = jaspNg::opt_string(default = ""),
  breakByY          = jaspNg::opt_string(default = ""),
  rotateYLabel      = jaspNg::opt_bool(default = FALSE),
  cutShortScaleY    = jaspNg::opt_bool(default = FALSE),
  YPaddingFirst     = jaspNg::opt_number(default = 0.04),
  YPaddingSecond    = jaspNg::opt_number(default = 0.05),
  enableSortY       = jaspNg::opt_bool(default = FALSE),
  sortYLabelsOrder  = jaspNg::opt_string(default = "Increasing"),
  aggregationFunY   = jaspNg::opt_string(default = "mean"),
  yAxisLabelRenamer = jaspNg::opt_list(default = list(), item_schema = .PB_Y_RENAMER_SCHEMA),
  asPercentage      = jaspNg::opt_bool(default = FALSE),

  # Title, caption, labels & annotations
  titlePlotBuilder         = jaspNg::opt_string(default = ""),
  captionPlotBuilder       = jaspNg::opt_string(default = ""),
  labelVariablePlotBuilder = jaspNg::opt_var(default = NULL),
  fontsizeDataLabels       = jaspNg::opt_number(default = 4.0),
  backgroundDataLabels     = jaspNg::opt_bool(default = FALSE),
  annotationPlotBuilder    = jaspNg::opt_list(default = list(), item_schema = .PB_ANNOTATION_SCHEMA),

  # Theme, color, sizing, legend, layer order
  plotStyle                  = jaspNg::opt_string(default = "JASP"),
  baseFontSize               = jaspNg::opt_number(default = 18.0),
  colorByGroup               = jaspNg::opt_enum(c("none", "grouping", "x", "y", "splitColumn", "splitRow"), default = "none"),
  colorsAll                  = jaspNg::opt_enum(.PB_COLORS_ALL_CHOICES, default = "jaspPalette"),
  customColors               = jaspNg::opt_string(default = ""),
  widthPlotBuilder           = jaspNg::opt_number(default = 380.0),
  heightPlotBuilder          = jaspNg::opt_number(default = 300.0),
  topMargin                  = jaspNg::opt_number(default = 10.0),
  rightMargin                = jaspNg::opt_number(default = 10.0),
  bottomMargin               = jaspNg::opt_number(default = 10.0),
  leftMargin                 = jaspNg::opt_number(default = 10.0),
  flipPlot                   = jaspNg::opt_bool(default = FALSE),
  legendPosistionPlotBuilder = jaspNg::opt_enum(c("right", "left", "bottom", "top", "none"), default = "right"),
  removeLegendTitle          = jaspNg::opt_bool(default = FALSE),
  colorLabelRenamer          = jaspNg::opt_list(default = list(), item_schema = .PB_COLOR_RENAMER_SCHEMA),
  layerOrder                 = jaspNg::opt_string(default = ""),

  # Split & Grid controls
  scales           = jaspNg::opt_enum(c("fixed", "free_x", "free_y", "free"), default = "fixed"),
  axes             = jaspNg::opt_enum(c("margins", "all_x", "all_y", "all"), default = "margins"),
  axisLabels       = jaspNg::opt_enum(c("all", "margins", "all_x", "all_y"), default = "all"),
  asTable          = jaspNg::opt_enum(c("bottom-right", "top-right"), default = "bottom-right"),
  space            = jaspNg::opt_enum(c("fixed", "free_x", "free_y", "free"), default = "fixed"),
  margins          = jaspNg::opt_bool(default = FALSE),
  xAxisTitleSplit  = jaspNg::opt_string(default = ""),
  yAxisTitleSplit  = jaspNg::opt_string(default = ""),
  scalesFacetWrap  = jaspNg::opt_enum(c("fixed", "free_x", "free_y", "free"), default = "fixed"),
  asTableFacetWrap = jaspNg::opt_enum(c("bottom-rightFacetWrap", "top-rightFacetWrap"), default = "bottom-rightFacetWrap"),
  nrowFacetWrap    = jaspNg::opt_any(default = 1L),
  ncolFacetWrap    = jaspNg::opt_any(default = 1L),
  stripPosition    = jaspNg::opt_enum(c("top", "bottom", "left", "right"), default = "top"),

  # P-value brackets & custom comparison lines
  labelcolor          = jaspNg::opt_string(default = "black"),
  labelSizePValue     = jaspNg::opt_number(default = 4.5),
  yPositionPValue     = jaspNg::opt_number(default = 70.0),
  stepDistance        = jaspNg::opt_number(default = 0.15),
  pairwiseComparisons = jaspNg::opt_list(default = list(), item_schema = .PB_PAIRWISE_SCHEMA),
  annotationLineList  = jaspNg::opt_list(default = list(), item_schema = .PB_COMP_LINE_SCHEMA)
)

# ── Top-Level Plot Builder Options Schema ────────────────────────────────────

PlotBuilderOptions <- jaspNg::jasp_options(
  plot_builder_tab             = jaspNg::opt_list(
    default     = list(),
    alias       = c("PlotBuilderTab", "plots"),
    item_schema = PlotBuilderTabSchema
  ),
  column_width_input           = jaspNg::opt_string(default = "", alias = "columnWidthInput"),
  row_specifications           = jaspNg::opt_list(default = list(), alias = "rowSpecifications", item_schema = .PB_ROW_SPEC_SCHEMA),
  rel_height_within_row_layout = jaspNg::opt_string(default = "", alias = "relHeightWithinRowLayout"),
  full_row_specifications      = jaspNg::opt_list(default = list(), alias = "fullRowSpecifications", item_schema = .PB_FULL_ROW_SPEC_SCHEMA),
  label_size                   = jaspNg::opt_number(default = 18.0, alias = "labelSize"),
  label_distance1              = jaspNg::opt_number(default = 0.05, alias = "labelDistance1"),
  label_distance2              = jaspNg::opt_number(default = 0.95, alias = "labelDistance2"),
  relative_height              = jaspNg::opt_string(default = "", alias = "relativeHeight"),
  layout_width                 = jaspNg::opt_number(default = 500.0, alias = "layoutWidth"),
  layout_height                = jaspNg::opt_number(default = 500.0, alias = "layoutHeight"),
  plot_spacing                 = jaspNg::opt_number(default = 10.0, alias = "plotSpacing"),
  get_common_legend            = jaspNg::opt_bool(default = FALSE, alias = "getCommonLegend"),
  plot_width                   = jaspNg::opt_int(default = 480L, min = 100L, max = 2400L),
  plot_height                  = jaspNg::opt_int(default = 320L, min = 100L, max = 2400L)
)

# ── Helper Functions ─────────────────────────────────────────────────────────

.pb_referenced_columns <- function(tab) {
  cols <- character(0)
  if (identical(tab$isRM, "RM")) {
    cols <- c(cols, tab$repeatedMeasuresCells, tab$betweenSubjectFactors, tab$covariates)
  } else {
    cols <- c(
      cols,
      tab$variableXPlotBuilder,
      tab$variableYPlotBuilder,
      tab$variableColorPlotBuilder,
      tab$columnsvariableSplitPlotBuilder,
      tab$rowsvariableSplitPlotBuilder,
      tab$gridVariablePlotBuilder
    )
  }
  cols <- c(cols, tab$sizeVariablePlotBuilder, tab$pointShapeVariable, tab$labelVariablePlotBuilder)
  cols <- as.character(unlist(cols, use.names = FALSE))
  unique(cols[!is.na(cols) & nzchar(cols)])
}

.pb_format_accuracy <- function(val, accuracy) {
  v <- as.numeric(val)[1L]
  if (!is.finite(v)) return("")
  acc <- abs(as.numeric(accuracy)[1L])
  if (!is.finite(acc) || acc <= 0.0) acc <- 0.1
  if (acc >= 1.0) {
    return(sprintf("%.0f", round(v / acc) * acc))
  }
  dec <- max(0L, min(6L, as.integer(ceiling(-log10(acc) - 1e-9))))
  rounded <- round(v / acc) * acc
  sprintf(paste0("%.", dec, "f"), rounded)
}

.pb_parse_limits <- function(lo_s, hi_s) {
  lo <- .coerce_opt_float(lo_s, NA_real_)
  hi <- .coerce_opt_float(hi_s, NA_real_)
  if (is.finite(lo) && is.finite(hi) && hi > lo) c(lo, hi) else NULL
}

.pb_parse_breaks <- function(fr_s, to_s, by_s) {
  fr <- .coerce_opt_float(fr_s, NA_real_)
  to <- .coerce_opt_float(to_s, NA_real_)
  by <- .coerce_opt_float(by_s, NA_real_)
  if (!is.finite(fr) || !is.finite(to) || !is.finite(by) || by <= 0.0 || to <= fr) return(NULL)
  n_steps <- as.integer(floor((to - fr) / by)) + 1L
  if (is.na(n_steps) || n_steps < 2L || n_steps > 200L) return(NULL)
  fr + as.numeric(seq.int(0L, n_steps - 1L)) * by
}

.pb_compute_stat_ellipse <- function(x, y, ellipse_type = "t", level = 0.95, n_pts = 64L) {
  ok <- is.finite(x) & is.finite(y)
  xv <- as.numeric(x[ok]); yv <- as.numeric(y[ok])
  n <- length(xv)
  if (n < 3L) return(NULL)
  mu_x <- jaspStatsNg::js_safe_mean(xv)
  mu_y <- jaspStatsNg::js_safe_mean(yv)
  theta <- seq(0.0, 2.0 * pi, length.out = as.integer(n_pts) + 1L)
  unit <- rbind(cos(theta), sin(theta))

  if (identical(ellipse_type, "euclid")) {
    r <- max(1e-6, as.numeric(level))
    return(list(x = mu_x + r * unit[1L, ], y = mu_y + r * unit[2L, ]))
  }

  dx <- xv - mu_x; dy <- yv - mu_y
  sx <- max(abs(dx)); sy <- max(abs(dy))
  if (!is.finite(sx) || !is.finite(sy) || sx == 0.0 || sy == 0.0) return(NULL)
  cov_s <- stats::cov(cbind(dx / sx, dy / sy))
  if (!is.matrix(cov_s) || nrow(cov_s) != 2L || any(!is.finite(cov_s))) return(NULL)
  eig <- eigen(0.5 * (cov_s + t(cov_s)), symmetric = TRUE)
  ev <- pmax(eig$values, 0.0)
  if (max(ev) <= 0.0) return(NULL)

  lvl <- max(1e-4, min(0.9999, as.numeric(level)))
  radius <- if (identical(ellipse_type, "norm")) {
    sqrt(stats::qchisq(lvl, df = 2))
  } else {
    sqrt(2.0 * stats::qf(lvl, df1 = 2, df2 = max(1, n - 2)))
  }
  tr <- eig$vectors %*% diag(sqrt(ev), nrow = 2L)
  sc_pts <- radius * (tr %*% unit)
  list(x = mu_x + sc_pts[1L, ] * sx, y = mu_y + sc_pts[2L, ] * sy)
}

.pb_apply_label_map <- function(values, level_order, renamer_rows, orig_k, new_k) {
  if (is.null(renamer_rows) || length(renamer_rows) == 0L) {
    return(list(values = values, levels = level_order))
  }
  mapping <- character(0)
  for (r in renamer_rows) {
    o <- trimws(.coerce_single_str(r[[orig_k]], ""))
    n <- trimws(.coerce_single_str(r[[new_k]], ""))
    if (nzchar(o) && nzchar(n)) mapping[[o]] <- n
  }
  if (length(mapping) == 0L) {
    return(list(values = values, levels = level_order))
  }
  map_one <- function(v) if (v %in% names(mapping)) unname(mapping[[v]]) else v
  new_vals <- vapply(values, map_one, character(1L), USE.NAMES = FALSE)
  new_order <- unique(vapply(level_order, map_one, character(1L), USE.NAMES = FALSE))
  list(values = new_vals, levels = new_order)
}

.pb_has_rich_meta <- function(meta) {
  if (is.null(meta) || !is.list(meta)) return(FALSE)
  sem <- tolower(trimws(as.character(meta$semantic %||% "")[1L]))
  dt  <- tolower(trimws(as.character(meta$data_type %||% "")[1L]))
  (sem %in% c("currency", "percent", "unit", "fixed", "scientific")) ||
    (dt %in% c("date", "date32", "date64", "datetime", "timestamp", "time", "time64", "duration")) ||
    (!is.null(meta$decimals) && !is.na(meta$decimals))
}

.pb_build_rm_long_frame <- function(sub, tab) {
  df_wide <- sub$to_data_frame(include_row_id = TRUE)
  rm_factors <- tab$repeatedMeasuresFactors
  rm_cells <- tab$repeatedMeasuresCells
  rm_cells <- rm_cells[!is.na(rm_cells) & nzchar(rm_cells)]

  if (length(rm_factors) == 0L || length(rm_cells) == 0L) {
    return(list(df = NULL, level_orders = list(), error = "Please assign Repeated Measures Factors and Repeated Measures Cells."))
  }

  factor_names <- character(0)
  factor_level_lists <- list()
  for (f in rm_factors) {
    if (!is.list(f)) next
    fn <- trimws(.coerce_single_str(f$name, ""))
    lvls_raw <- unlist(f$levels, use.names = FALSE)
    lvls <- as.character(lvls_raw)
    lvls <- lvls[!is.na(lvls) & nzchar(trimws(lvls))]
    if (nzchar(fn) && length(lvls) > 0L) {
      factor_names <- c(factor_names, fn)
      factor_level_lists[[length(factor_level_lists) + 1L]] <- lvls
    }
  }
  if (length(factor_names) == 0L) {
    return(list(df = NULL, level_orders = list(), error = "Please define at least one Repeated Measures Factor with levels."))
  }

  # Cartesian product matching Python `itertools.product(*factor_level_lists)` (last factor varies fastest)
  grid_rev <- do.call(expand.grid, c(rev(factor_level_lists), list(stringsAsFactors = FALSE)))
  combos_df <- grid_rev[, rev(seq_len(ncol(grid_rev))), drop = FALSE]
  colnames(combos_df) <- factor_names
  if (length(rm_cells) != nrow(combos_df)) {
    return(list(df = NULL, level_orders = list(),
                error = "Please assign a variable to every RM factor level within Repeated Measures Cells."))
  }

  bs_facs <- tab$betweenSubjectFactors
  covs    <- tab$covariates
  keep_id_cols <- unique(c(
    bs_facs, covs,
    tab$sizeVariablePlotBuilder, tab$pointShapeVariable, tab$labelVariablePlotBuilder
  ))
  keep_id_cols <- keep_id_cols[!is.na(keep_id_cols) & nzchar(keep_id_cols) & (keep_id_cols %in% names(df_wide))]

  if (isTRUE(tab$deleteNAListwise)) {
    check_cols <- unique(c(rm_cells, bs_facs, covs))
    check_cols <- check_cols[!is.na(check_cols) & nzchar(check_cols) & (check_cols %in% names(df_wide))]
    keep <- rep(TRUE, nrow(df_wide))
    for (c_nm in check_cols) {
      v <- df_wide[[c_nm]]
      if (is.double(v)) keep <- keep & !is.na(v) & is.finite(v)
      else keep <- keep & !is.na(v)
    }
    df_wide <- df_wide[keep, , drop = FALSE]
  }

  if (nrow(df_wide) == 0L) {
    return(list(df = NULL, level_orders = list(), error = "No complete repeated-measures cases available."))
  }

  level_orders <- stats::setNames(factor_level_lists, factor_names)
  for (c_nm in keep_id_cols) {
    if (!is.numeric(df_wide[[c_nm]]) && !is.integer(df_wide[[c_nm]])) {
      level_orders[[c_nm]] <- jaspNg::jasp_factor_levels(df_wide[[c_nm]])
    }
  }

  long_parts <- vector("list", length(rm_cells))
  for (i in seq_along(rm_cells)) {
    cell_col <- rm_cells[i]
    if (!(cell_col %in% names(df_wide))) {
      return(list(df = NULL, level_orders = list(),
                  error = sprintf("Missing repeated-measures cell column '%s'.", sub$display_name(cell_col))))
    }
    part <- data.frame(
      `__row_id` = as.integer(df_wide[["__row_id"]]),
      ID         = as.character(df_wide[["__row_id"]]),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    for (c_nm in keep_id_cols) part[[c_nm]] <- df_wide[[c_nm]]
    part[["Value"]] <- .vec_to_numeric_float(df_wide[[cell_col]], meta = .safe_col_meta(sub, cell_col))
    for (fn in factor_names) part[[fn]] <- rep(as.character(combos_df[i, fn]), nrow(df_wide))
    long_parts[[i]] <- part
  }

  df_long <- do.call(rbind, long_parts)
  df_long <- df_long[!is.na(df_long[["Value"]]) & is.finite(df_long[["Value"]]), , drop = FALSE]
  if (nrow(df_long) == 0L) {
    return(list(df = NULL, level_orders = list(), error = "No finite observations in repeated-measures cells."))
  }
  list(df = df_long, level_orders = level_orders, error = NULL)
}

# ── Single-Panel Vega-Lite v6 Renderer ───────────────────────────────────────

.pb_render_single_panel <- function(panel_df, tab,
                                    x_var, y_var, color_var, size_var, shape_var, label_var,
                                    x_is_num, y_is_num, color_is_num,
                                    x_levels, y_levels, color_levels, shape_levels,
                                    x_title, y_title, color_title, size_title, shape_title,
                                    x_domain_num, y_domain_num,
                                    panel_title, panel_width, panel_height,
                                    allow_selection, panel_facet_vals,
                                    x_meta = NULL, y_meta = NULL,
                                    x_is_temporal = FALSE, y_is_temporal = FALSE) {
  has_x     <- nzchar(x_var) && (x_var %in% names(panel_df))
  has_y     <- nzchar(y_var) && (y_var %in% names(panel_df))
  has_color <- nzchar(color_var) && (color_var %in% names(panel_df))
  has_size  <- isTRUE(tab$sizeByVariable) && nzchar(size_var) && (size_var %in% names(panel_df))
  has_shape <- isTRUE(tab$shapebyVariable) && nzchar(shape_var) && (shape_var %in% names(panel_df))
  has_label <- nzchar(label_var) && (label_var %in% names(panel_df))
  flip      <- isTRUE(tab$flipPlot)

  custom_cols_s <- trimws(tab$customColors)
  custom_cols <- if (nzchar(custom_cols_s)) .parse_csv_str_list(custom_cols_s) else NULL
  colors_all <- tab$colorsAll
  leg_pos_opt <- tab$legendPosistionPlotBuilder
  legend_pos <- if (has_color || has_size || has_shape) leg_pos_opt else "none"
  show_legend <- !identical(legend_pos, "none")
  leg_orient <- if (legend_pos %in% c("right", "left", "top", "bottom")) legend_pos else "right"
  rm_leg_title <- isTRUE(tab$removeLegendTitle)

  make_legend <- function(title_txt) {
    if (!show_legend) return(NULL)
    if (rm_leg_title) {
      # Explicit title = NULL omits title cleanly in Vega-Lite
      out <- list(orient = leg_orient)
      out["title"] <- list(NULL)
      return(out)
    }
    jaspGraphsNg::vl_legend(title = title_txt, orient = leg_orient)
  }

  color_scale_disc <- if (has_color && !isTRUE(color_is_num)) {
    jaspGraphsNg::jg_discrete_color_scale(color_levels, palette_name = colors_all, custom_colors = custom_cols)
  } else {
    NULL
  }
  default_single_color <- jaspGraphsNg::jg_resolve_discrete_palette(colors_all, 1L, custom_colors = custom_cols)[1L]

  color_enc <- function(force_black = FALSE) {
    if (isTRUE(force_black)) return(jaspGraphsNg::vl_value("#222222"))
    if (!has_color) return(jaspGraphsNg::vl_value(default_single_color))
    leg <- make_legend(color_title)
    if (isTRUE(color_is_num)) {
      jaspGraphsNg::vl_q(
        "__color",
        title  = color_title,
        scale  = jaspGraphsNg::vl_scale(scheme = jaspGraphsNg::jg_resolve_continuous_scheme(colors_all)),
        legend = leg
      )
    } else {
      jaspGraphsNg::vl_n("__color", title = color_title, sort = color_levels, scale = color_scale_disc, legend = leg)
    }
  }
  fill_enc <- function(force_black = FALSE) color_enc(force_black = force_black)

  x_breaks <- .pb_parse_breaks(tab$breakFromX, tab$breakToX, tab$breakByX)
  y_breaks <- .pb_parse_breaks(tab$breakFromY, tab$breakToY, tab$breakByY)
  x_lim <- .pb_parse_limits(tab$limitFromX, tab$limitToX) %||% x_domain_num
  y_lim <- .pb_parse_limits(tab$limitFromY, tab$limitToY) %||% y_domain_num

  make_axis_and_title <- function(title, is_num, is_temp = FALSE, meta = NULL,
                                  breaks = NULL, rotate = FALSE, pct = FALSE, tick_labels = NULL) {
    kw <- list()
    eff_title <- title
    if ((isTRUE(is_num) || isTRUE(is_temp)) && .pb_has_rich_meta(meta)) {
      mkw <- jaspGraphsNg::vl_axis_format_for_meta(meta, title = title)
      if (!is.null(mkw$title) && nzchar(mkw$title)) eff_title <- as.character(mkw$title)
      for (k in names(mkw)) kw[[k]] <- mkw[[k]]
    }
    kw$title <- eff_title
    if (isTRUE(rotate)) kw$labelAngle <- -45
    if (isTRUE(is_num) && !isTRUE(is_temp)) {
      if (!is.null(breaks)) kw$values <- breaks
      if (isTRUE(pct)) {
        kw$labelExpr <- NULL
        kw$format <- "%"
      }
    } else if (!isTRUE(is_temp) && !is.null(tick_labels)) {
      kw$values <- seq.int(0L, length.out = length(tick_labels))
      kw$labelExpr <- jaspGraphsNg::jg_build_label_expr(tick_labels)
      kw$grid <- FALSE
    }
    list(axis = do.call(jaspGraphsNg::vl_axis, kw), title = eff_title)
  }

  univariate_only <- xor(has_x, has_y)
  only_y_univar <- has_y && !has_x

  # ── Univariate Mode ────────────────────────────────────────────────────────
  if (univariate_only) {
    u_is_num      <- if (only_y_univar) y_is_num else x_is_num
    u_is_temporal <- if (only_y_univar) y_is_temporal else x_is_temporal
    u_meta        <- if (only_y_univar) y_meta else x_meta
    u_title       <- if (only_y_univar) y_title else x_title
    u_levels      <- if (only_y_univar) y_levels else x_levels
    u_lim         <- if (only_y_univar) y_lim else x_lim
    u_breaks      <- if (only_y_univar) y_breaks else x_breaks
    u_rot         <- if (only_y_univar) isTRUE(tab$rotateYLabel) else isTRUE(tab$rotateXLabel)
    horiz_u       <- xor(only_y_univar, flip)

    layers_u <- list()
    active_any_u <- FALSE

    if (isTRUE(u_is_num) || isTRUE(u_is_temporal)) {
      u_arr <- as.numeric(panel_df[["__u_num"]])
      if (length(u_arr) > 0L) {
        n_bins <- max(2L, min(200L, as.integer(round(tab$binsPlotBuilder))))
        edges <- jaspGraphsNg::jg_histogram_bin_edges(u_arr, bin_width_type = "manual", manual_bins = n_bins)$edges
        bw <- if (length(edges) > 1L) edges[2L] - edges[1L] else 1.0
        ax_res <- make_axis_and_title(
          u_title, is_num = u_is_num, is_temp = u_is_temporal, meta = u_meta,
          breaks = u_breaks, rotate = u_rot, pct = isTRUE(tab$asPercentage)
        )
        val_axis <- ax_res$axis; u_eff_title <- ax_res$title
        val_scale <- if (isTRUE(u_is_temporal)) {
          NULL
        } else if (!is.null(u_lim)) {
          jaspGraphsNg::vl_scale(domain = u_lim, zero = FALSE)
        } else {
          jaspGraphsNg::vl_scale(zero = FALSE)
        }
        other_title <- trimws(if (only_y_univar) tab$titleXPlotBuilder else tab$titleYPlotBuilder)
        cnt_title <- if (nzchar(other_title)) {
          other_title
        } else if (isTRUE(tab$addDensity) && !isTRUE(tab$addHistogram) && identical(tab$densityOverlayMode, "scaled")) {
          "Scaled density"
        } else {
          "Count"
        }

        u_fmt <- function(v) {
          if (isTRUE(u_is_temporal)) jaspNg::jasp_format_time_value(v, is_date = TRUE, format = "iso") else as.numeric(v)
        }
        u_vl_t <- if (isTRUE(u_is_temporal)) jaspGraphsNg::vl_type_for_column(u_meta) else "quantitative"

        want_hist <- isTRUE(tab$addHistogram) || (!isTRUE(tab$addDensity) && !isTRUE(tab$addCountBar) && !isTRUE(tab$addBarStack))
        if (want_hist) {
          active_any_u <- TRUE
          h_parts <- list()
          if (has_color && !isTRUE(color_is_num)) {
            c_col <- as.character(panel_df[["__color"]])
            for (cl in color_levels) {
              ga <- u_arr[c_col == cl]
              cnts <- if (length(ga) > 0L) as.integer(graphics::hist(ga, breaks = edges, plot = FALSE)$counts) else integer(length(edges) - 1L)
              h_parts[[length(h_parts) + 1L]] <- data.frame(
                b0        = u_fmt(edges[-length(edges)]),
                b1        = u_fmt(edges[-1L]),
                count     = cnts,
                `__color` = rep(cl, length(cnts)),
                check.names = FALSE,
                stringsAsFactors = FALSE
              )
            }
          } else {
            cnts <- as.integer(graphics::hist(u_arr, breaks = edges, plot = FALSE)$counts)
            h_parts[[1L]] <- data.frame(
              b0    = u_fmt(edges[-length(edges)]),
              b1    = u_fmt(edges[-1L]),
              count = cnts,
              stringsAsFactors = FALSE
            )
          }
          hdf <- do.call(rbind, h_parts)
          b_enc <- if (!isTRUE(u_is_temporal)) {
            jaspGraphsNg::vl_field("b0", type = u_vl_t, bin = list(binned = TRUE), axis = val_axis, title = u_eff_title, scale = val_scale)
          } else {
            jaspGraphsNg::vl_field("b0", type = u_vl_t, axis = val_axis, title = u_eff_title)
          }
          ch_h <- jaspGraphsNg::vl_chart(hdf)
          ch_h <- if (isTRUE(tab$blackHistogramOutline)) {
            ch_h |> jaspGraphsNg::vl_mark_bar(opacity = tab$alphaHistogramPlotBuilder, stroke = "#222222", clip = TRUE)
          } else {
            ch_h |> jaspGraphsNg::vl_mark_bar(opacity = tab$alphaHistogramPlotBuilder, clip = TRUE)
          }
          ch_h <- if (horiz_u) {
            ch_h |> jaspGraphsNg::vl_encode(
              y     = b_enc,
              y2    = jaspGraphsNg::vl_field("b1"),
              x     = jaspGraphsNg::vl_q("count", title = cnt_title, stack = NULL),
              color = color_enc()
            )
          } else {
            ch_h |> jaspGraphsNg::vl_encode(
              x     = b_enc,
              x2    = jaspGraphsNg::vl_field("b1"),
              y     = jaspGraphsNg::vl_q("count", title = cnt_title, stack = NULL),
              color = color_enc()
            )
          }
          layers_u[[length(layers_u) + 1L]] <- ch_h
        }

        if (isTRUE(tab$addDensity) && length(u_arr) >= 2L && (max(u_arr) - min(u_arr)) > 0.0) {
          active_any_u <- TRUE
          d_parts <- list()
          groups_d <- if (has_color && !isTRUE(color_is_num)) as.list(color_levels) else list(NULL)
          c_col <- if (has_color && !isTRUE(color_is_num)) as.character(panel_df[["__color"]]) else character(0)
          for (cl in groups_d) {
            ga <- if (is.null(cl)) u_arr else u_arr[c_col == cl]
            if (length(ga) < 2L || (max(ga) - min(ga)) == 0.0) next
            kd <- jaspGraphsNg::jg_fft_kde(ga, n_grid = 160L)
            yv <- if (identical(tab$densityOverlayMode, "scaled")) {
              pk <- max(kd$y)
              if (pk > 0.0) kd$y / pk else kd$y
            } else {
              kd$y * length(ga) * bw
            }
            df_d <- data.frame(u = u_fmt(kd$x), d = yv, stringsAsFactors = FALSE)
            if (!is.null(cl)) df_d[["__color"]] <- rep(cl, length(yv))
            d_parts[[length(d_parts) + 1L]] <- df_d
          }
          if (length(d_parts) > 0L) {
            ddf <- do.call(rbind, d_parts)
            d_lw <- max(0.5, tab$lineWidthDensity * 1.4)
            u_d_enc <- if (!isTRUE(u_is_temporal)) {
              jaspGraphsNg::vl_field("u", type = u_vl_t, axis = val_axis, title = u_eff_title, scale = val_scale)
            } else {
              jaspGraphsNg::vl_field("u", type = u_vl_t, axis = val_axis, title = u_eff_title)
            }
            if (horiz_u) {
              layers_u[[length(layers_u) + 1L]] <- jaspGraphsNg::vl_chart(ddf) |>
                jaspGraphsNg::vl_mark_area(orient = "horizontal", opacity = tab$alphaDensityPlotBuilder * 0.55, clip = TRUE) |>
                jaspGraphsNg::vl_encode(y = u_d_enc, x = jaspGraphsNg::vl_q("d", title = cnt_title, stack = NULL), fill = fill_enc())
              layers_u[[length(layers_u) + 1L]] <- jaspGraphsNg::vl_chart(ddf) |>
                jaspGraphsNg::vl_mark_line(strokeWidth = d_lw, clip = TRUE) |>
                jaspGraphsNg::vl_encode(
                  y     = u_d_enc,
                  x     = jaspGraphsNg::vl_q("d", title = cnt_title),
                  order = jaspGraphsNg::vl_field("u", type = u_vl_t),
                  color = color_enc(force_black = isTRUE(tab$blackDensityOutline))
                )
            } else {
              layers_u[[length(layers_u) + 1L]] <- jaspGraphsNg::vl_chart(ddf) |>
                jaspGraphsNg::vl_mark_area(opacity = tab$alphaDensityPlotBuilder * 0.55, clip = TRUE) |>
                jaspGraphsNg::vl_encode(x = u_d_enc, y = jaspGraphsNg::vl_q("d", title = cnt_title, stack = NULL), fill = fill_enc())
              layers_u[[length(layers_u) + 1L]] <- jaspGraphsNg::vl_chart(ddf) |>
                jaspGraphsNg::vl_mark_line(strokeWidth = d_lw, clip = TRUE) |>
                jaspGraphsNg::vl_encode(
                  x     = u_d_enc,
                  y     = jaspGraphsNg::vl_q("d", title = cnt_title),
                  color = color_enc(force_black = isTRUE(tab$blackDensityOutline))
                )
            }
          }
        }
      }
    } else {
      # Categorical univariate
      u_str <- as.character(panel_df[["__u_str"]])
      other_title <- trimws(if (only_y_univar) tab$titleXPlotBuilder else tab$titleYPlotBuilder)
      cnt_title <- if (nzchar(other_title)) {
        other_title
      } else if (isTRUE(tab$addBarStack) && identical(tab$propMode, "relative")) {
        "Proportion"
      } else {
        "Count"
      }
      cat_ax <- make_axis_and_title(u_title, is_num = FALSE, rotate = u_rot, pct = FALSE)$axis

      if (isTRUE(tab$addBarStack) && has_color && !isTRUE(color_is_num)) {
        active_any_u <- TRUE
        c_col <- as.character(panel_df[["__color"]])
        cl_iter <- if (isTRUE(tab$reverseBarStack)) rev(color_levels) else color_levels
        b_parts <- list()
        for (ul in u_levels) {
          sub_c <- c_col[u_str == ul]
          tot <- max(1L, length(sub_c))
          for (cl in cl_iter) {
            cnt <- sum(sub_c == cl)
            val_y <- if (identical(tab$propMode, "relative")) cnt / tot else as.numeric(cnt)
            b_parts[[length(b_parts) + 1L]] <- data.frame(
              cat = ul, `__color` = cl, val = val_y,
              check.names = FALSE, stringsAsFactors = FALSE
            )
          }
        }
        bdf <- do.call(rbind, b_parts)
        ch_bs <- jaspGraphsNg::vl_chart(bdf) |> jaspGraphsNg::vl_mark_bar(opacity = tab$alphaBarStack, clip = TRUE)
        ch_bs <- if (horiz_u) {
          ch_bs |> jaspGraphsNg::vl_encode(
            y     = jaspGraphsNg::vl_n("cat", sort = u_levels, axis = cat_ax, title = u_title),
            x     = jaspGraphsNg::vl_q("val", title = cnt_title, stack = "zero"),
            color = color_enc()
          )
        } else {
          ch_bs |> jaspGraphsNg::vl_encode(
            x     = jaspGraphsNg::vl_n("cat", sort = u_levels, axis = cat_ax, title = u_title),
            y     = jaspGraphsNg::vl_q("val", title = cnt_title, stack = "zero"),
            color = color_enc()
          )
        }
        layers_u[[length(layers_u) + 1L]] <- ch_bs
      } else {
        active_any_u <- TRUE
        c_col <- if (has_color && !isTRUE(color_is_num)) as.character(panel_df[["__color"]]) else character(0)
        agg_parts <- list()
        if (has_color && !isTRUE(color_is_num)) {
          for (ul in u_levels) {
            for (cl in color_levels) {
              cnt <- as.numeric(sum(u_str == ul & c_col == cl))
              agg_parts[[length(agg_parts) + 1L]] <- data.frame(
                cat = ul, `__color` = cl, val = cnt,
                lbl = .pb_format_accuracy(cnt, tab$accuracyCountValue),
                check.names = FALSE, stringsAsFactors = FALSE
              )
            }
          }
        } else {
          for (ul in u_levels) {
            cnt <- as.numeric(sum(u_str == ul))
            agg_parts[[length(agg_parts) + 1L]] <- data.frame(
              cat = ul, val = cnt,
              lbl = .pb_format_accuracy(cnt, tab$accuracyCountValue),
              stringsAsFactors = FALSE
            )
          }
        }
        adf <- do.call(rbind, agg_parts)

        encode_u_cat <- function(ch, with_offset = TRUE, col_override = NULL, text_lbl = FALSE) {
          c_e <- col_override %||% color_enc()
          off_enc <- if (isTRUE(with_offset) && has_color && !isTRUE(color_is_num)) {
            jaspGraphsNg::vl_n("__color", sort = color_levels)
          } else {
            NULL
          }
          if (horiz_u) {
            ch |> jaspGraphsNg::vl_encode(
              y       = jaspGraphsNg::vl_n("cat", sort = u_levels, axis = cat_ax, title = u_title),
              x       = jaspGraphsNg::vl_q("val", title = cnt_title),
              yOffset = off_enc,
              color   = c_e,
              text    = if (isTRUE(text_lbl)) jaspGraphsNg::vl_text("lbl") else NULL
            )
          } else {
            ch |> jaspGraphsNg::vl_encode(
              x       = jaspGraphsNg::vl_n("cat", sort = u_levels, axis = cat_ax, title = u_title),
              y       = jaspGraphsNg::vl_q("val", title = cnt_title),
              xOffset = off_enc,
              color   = c_e,
              text    = if (isTRUE(text_lbl)) jaspGraphsNg::vl_text("lbl") else NULL
            )
          }
        }

        want_bar <- isTRUE(tab$addCountBar) || !(isTRUE(tab$addCountDot) || isTRUE(tab$addCountLine) ||
                                                  isTRUE(tab$addCountArea) || isTRUE(tab$addCountDash) || isTRUE(tab$addCountValue))
        if (want_bar) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_bar(opacity = tab$alphaCountBar, clip = TRUE))
        }
        if (isTRUE(tab$addCountArea)) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_area(opacity = tab$alphaCountArea * 0.45, clip = TRUE), with_offset = FALSE)
        }
        if (isTRUE(tab$addCountLine)) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(
            jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_line(strokeWidth = max(1.0, tab$linewidthCountLine * 1.5), opacity = tab$alphaCountLine, clip = TRUE),
            with_offset = FALSE, col_override = color_enc(force_black = isTRUE(tab$blackOutlineCountLine))
          )
        }
        if (isTRUE(tab$addCountDash)) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(
            jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_tick(thickness = max(1.5, tab$linewidthCountDash * 2.0), opacity = tab$alphaCountDash, clip = TRUE),
            col_override = color_enc(force_black = isTRUE(tab$blackOutlineCountDash))
          )
        }
        if (isTRUE(tab$addCountDot)) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(
            jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_circle(size = max(20.0, tab$sizeCountDot^2 * 3.0), opacity = tab$alphaCountDot, clip = TRUE)
          )
        }
        if (isTRUE(tab$addCountValue)) {
          layers_u[[length(layers_u) + 1L]] <- encode_u_cat(
            jaspGraphsNg::vl_chart(adf) |> jaspGraphsNg::vl_mark_text(
              dy = if (!horiz_u) -8 else 0, dx = if (horiz_u) 10 else 0,
              fontSize = max(8L, min(20L, as.integer(tab$fontsizeCountValue * 0.75))), clip = TRUE
            ),
            col_override = color_enc(force_black = isTRUE(tab$blackOutlineCountValue)), text_lbl = TRUE
          )
        }
      }
    }

    if (length(layers_u) == 0L || !active_any_u) {
      layers_u <- list(
        jaspGraphsNg::vl_chart(data.frame(t = "No geometry selected", stringsAsFactors = FALSE)) |>
          jaspGraphsNg::vl_mark_text(size = 11) |>
          jaspGraphsNg::vl_encode(text = jaspGraphsNg::vl_text("t"))
      )
    }
    chart_u <- if (length(layers_u) > 1L) jaspGraphsNg::vl_layer(layers_u) else layers_u[[1L]]
    chart_u <- chart_u |> jaspGraphsNg::vl_properties(width = as.integer(panel_width), height = as.integer(panel_height))
    if (nzchar(panel_title)) chart_u <- chart_u |> jaspGraphsNg::vl_properties(title = panel_title)
    if (has_color && length(layers_u) > 1L) {
      chart_u <- chart_u |>
        jaspGraphsNg::vl_resolve_scale(color = "shared", fill = "shared") |>
        jaspGraphsNg::vl_resolve_legend(color = "shared", fill = "shared")
    }
    return(chart_u)
  }

  # ── Bivariate Mode ─────────────────────────────────────────────────────────
  n_rows <- nrow(panel_df)
  x_is_cont <- isTRUE(x_is_num) || isTRUE(x_is_temporal)
  y_is_cont <- isTRUE(y_is_num) || isTRUE(y_is_temporal)

  if (x_is_cont) {
    x_num_raw <- as.numeric(panel_df[["__x_num"]])
    x_ax_res <- make_axis_and_title(
      x_title, is_num = x_is_num, is_temp = x_is_temporal, meta = x_meta,
      breaks = x_breaks, rotate = isTRUE(tab$rotateXLabel), pct = isTRUE(tab$asPercentage)
    )
    x_axis_obj <- x_ax_res$axis; x_eff_title <- x_ax_res$title
    x_scale <- if (isTRUE(x_is_temporal)) {
      NULL
    } else if (!is.null(x_lim)) {
      jaspGraphsNg::vl_scale(domain = x_lim, zero = FALSE)
    } else {
      jaspGraphsNg::vl_scale(zero = FALSE)
    }
    x_span <- if (!is.null(x_lim) && !isTRUE(x_is_temporal)) {
      x_lim[2L] - x_lim[1L]
    } else if (length(x_num_raw) > 1L) {
      max(x_num_raw) - min(x_num_raw)
    } else {
      1.0
    }
    if (!is.finite(x_span) || x_span <= 0.0) x_span <- 1.0
  } else {
    x_str_raw <- as.character(panel_df[["__x_str"]])
    x_to_idx <- stats::setNames(seq.int(0L, length.out = length(x_levels)), x_levels)
    x_num_raw <- as.numeric(unname(x_to_idx[x_str_raw]))
    x_num_raw[is.na(x_num_raw)] <- 0.0
    x_ax_res <- make_axis_and_title(x_title, is_num = FALSE, rotate = isTRUE(tab$rotateXLabel), tick_labels = x_levels)
    x_axis_obj <- x_ax_res$axis; x_eff_title <- x_ax_res$title
    x_scale <- jaspGraphsNg::vl_scale(domain = c(-0.5, max(0.5, length(x_levels) - 0.5)), zero = FALSE)
    x_span <- 1.0
  }

  if (y_is_cont) {
    y_num_raw <- as.numeric(panel_df[["__y_num"]])
    y_ax_res <- make_axis_and_title(
      y_title, is_num = y_is_num, is_temp = y_is_temporal, meta = y_meta,
      breaks = y_breaks, rotate = isTRUE(tab$rotateYLabel), pct = isTRUE(tab$asPercentage)
    )
    y_axis_obj <- y_ax_res$axis; y_eff_title <- y_ax_res$title
    y_scale <- if (isTRUE(y_is_temporal)) {
      NULL
    } else if (!is.null(y_lim)) {
      jaspGraphsNg::vl_scale(domain = y_lim, zero = FALSE)
    } else {
      jaspGraphsNg::vl_scale(zero = FALSE)
    }
    y_span <- if (!is.null(y_lim) && !isTRUE(y_is_temporal)) {
      y_lim[2L] - y_lim[1L]
    } else if (length(y_num_raw) > 1L) {
      max(y_num_raw) - min(y_num_raw)
    } else {
      1.0
    }
    if (!is.finite(y_span) || y_span <= 0.0) y_span <- 1.0
  } else {
    y_str_raw <- as.character(panel_df[["__y_str"]])
    y_to_idx <- stats::setNames(seq.int(0L, length.out = length(y_levels)), y_levels)
    y_num_raw <- as.numeric(unname(y_to_idx[y_str_raw]))
    y_num_raw[is.na(y_num_raw)] <- 0.0
    y_ax_res <- make_axis_and_title(y_title, is_num = FALSE, rotate = isTRUE(tab$rotateYLabel), tick_labels = y_levels)
    y_axis_obj <- y_ax_res$axis; y_eff_title <- y_ax_res$title
    y_scale <- jaspGraphsNg::vl_scale(domain = c(-0.5, max(0.5, length(y_levels) - 0.5)), zero = FALSE)
    y_span <- 1.0
  }

  x_vl_type <- if (isTRUE(x_is_temporal)) jaspGraphsNg::vl_type_for_column(x_meta) else "quantitative"
  y_vl_type <- if (isTRUE(y_is_temporal)) jaspGraphsNg::vl_type_for_column(y_meta) else "quantitative"

  x_val_fmt <- function(v) if (isTRUE(x_is_temporal)) jaspNg::jasp_format_time_value(v, is_date = TRUE, format = "iso") else as.numeric(v)
  y_val_fmt <- function(v) if (isTRUE(y_is_temporal)) jaspNg::jasp_format_time_value(v, is_date = TRUE, format = "iso") else as.numeric(v)

  x_ch <- function(field) {
    if (!is.null(x_scale)) {
      jaspGraphsNg::vl_field(field, type = x_vl_type, axis = x_axis_obj, title = x_eff_title, scale = x_scale)
    } else {
      jaspGraphsNg::vl_field(field, type = x_vl_type, axis = x_axis_obj, title = x_eff_title)
    }
  }
  y_ch <- function(field) {
    if (!is.null(y_scale)) {
      jaspGraphsNg::vl_field(field, type = y_vl_type, axis = y_axis_obj, title = y_eff_title, scale = y_scale)
    } else {
      jaspGraphsNg::vl_field(field, type = y_vl_type, axis = y_axis_obj, title = y_eff_title)
    }
  }
  encode_xy <- function(ch, xf, yf, ...) {
    if (flip) {
      ch |> jaspGraphsNg::vl_encode(x = y_ch(yf), y = x_ch(xf), ...)
    } else {
      ch |> jaspGraphsNg::vl_encode(x = x_ch(xf), y = y_ch(yf), ...)
    }
  }

  use_dodge <- !x_is_cont && has_color && !isTRUE(color_is_num) && length(color_levels) > 1L
  n_c_lvls <- max(1L, length(color_levels))
  color_to_idx <- stats::setNames(seq.int(0L, length.out = length(color_levels)), color_levels)

  dodge_offset <- function(c_lbl, dodge_w) {
    if (!use_dodge) return(0.0)
    ci <- unname(color_to_idx[[c_lbl]])
    if (is.null(ci) || is.na(ci)) ci <- 0.0
    eff_w <- max(0.0, min(0.8, as.numeric(dodge_w))) * 0.65
    (ci - 0.5 * (n_c_lvls - 1L)) * (eff_w / max(1.0, n_c_lvls))
  }

  c_vals_vec <- if (has_color) panel_df[["__color"]] else rep("__all__", n_rows)
  c_vals_chr <- as.character(c_vals_vec)
  rids_vec   <- as.integer(panel_df[["__row_id"]])

  # Precompute deterministic jittered point coords (shared by points, RM lines, and data labels)
  jit_w_opt <- tab$jitterwPlotBuilder
  jit_h_opt <- tab$jitterhPlotBuilder
  pt_dodge_opt <- tab$pointDodgePlotBuilder

  jx_amp <- if (!x_is_cont) min(0.35, jit_w_opt * 0.45) / n_c_lvls else 0.015 * jit_w_opt * x_span
  jy_amp <- if (y_is_cont) 0.015 * jit_h_opt * y_span else min(0.25, jit_h_opt * 0.3)

  jaspNg::jasp_with_seed(42L, {
    jit_x <- if (jit_w_opt > 0.0 && !x_is_cont) stats::runif(n_rows, -jx_amp, jx_amp) else numeric(n_rows)
    jit_y <- if (jit_h_opt > 0.0 && !y_is_cont) stats::runif(n_rows, -jy_amp, jy_amp) else numeric(n_rows)
  })
  pt_dodge_vec <- if (use_dodge) {
    vapply(c_vals_chr, function(cl) dodge_offset(cl, pt_dodge_opt), numeric(1L), USE.NAMES = FALSE)
  } else {
    numeric(n_rows)
  }
  pt_x_coords <- x_num_raw + pt_dodge_vec + jit_x
  pt_y_coords <- y_num_raw + jit_y

  # Summary aggregation helper per (x_group, color_group)
  summary_groups_df <- function(dodge_w) {
    x_iter <- if (!x_is_cont) as.character(panel_df[["__x_str"]]) else as.character(x_num_raw)
    has_disc_c <- has_color && !isTRUE(color_is_num)
    c_key <- if (has_disc_c) c_vals_chr else rep("", n_rows)
    g_key <- paste(x_num_raw, x_iter, c_key, sep = "\x1f")
    uniq_k <- unique(g_key)

    parts <- list()
    for (k in uniq_k) {
      idx <- which(g_key == k & is.finite(y_num_raw))
      if (length(idx) == 0L) next
      xv_num <- x_num_raw[idx[1L]]
      xl <- x_iter[idx[1L]]
      cl <- if (has_disc_c) c_key[idx[1L]] else NULL
      arr <- y_num_raw[idx]
      n <- length(arr)
      ms <- jaspStatsNg::js_safe_mean_and_std(arr, ddof = 1L)
      mu <- ms$mean
      med <- unname(stats::quantile(arr, probs = 0.5, type = 7L, names = FALSE))
      sd_v <- if (n > 1L && is.finite(ms$sd)) ms$sd else 0.0
      se_v <- if (n > 1L) sd_v / sqrt(n) else 0.0
      ci95 <- if (n > 1L) stats::qt(0.975, df = n - 1L) * se_v else 0.0
      pos_x <- xv_num + if (!is.null(cl)) dodge_offset(cl, dodge_w) else 0.0
      row_df <- data.frame(
        x_pos     = x_val_fmt(pos_x),
        x_pos_num = pos_x,
        x_ord     = xv_num,
        x_lbl     = xl,
        c_ord     = if (!is.null(cl)) unname(color_to_idx[[cl]]) %||% 0L else 0L,
        count     = as.numeric(n),
        sum       = sum(arr),
        mean      = if (isTRUE(y_is_temporal)) y_val_fmt(mu) else mu,
        median    = if (isTRUE(y_is_temporal)) y_val_fmt(med) else med,
        min       = if (isTRUE(y_is_temporal)) y_val_fmt(min(arr)) else min(arr),
        max       = if (isTRUE(y_is_temporal)) y_val_fmt(max(arr)) else max(arr),
        sd_lo     = mu - sd_v,
        sd_hi     = mu + sd_v,
        se_lo     = mu - se_v,
        se_hi     = mu + se_v,
        ci_lo     = mu - ci95,
        ci_hi     = mu + ci95,
        stringsAsFactors = FALSE
      )
      if (!is.null(cl)) row_df[["__color"]] <- cl
      parts[[length(parts) + 1L]] <- row_df
    }
    if (length(parts) == 0L) return(NULL)
    out_df <- do.call(rbind, parts)
    out_df[order(out_df$x_ord, out_df$c_ord), , drop = FALSE]
  }

  layer_builders <- list()

  # 1. Individual data points
  if (isTRUE(tab$addDataPoint)) {
    pdf <- data.frame(
      `_row_id` = rids_vec,
      px        = x_val_fmt(pt_x_coords),
      py        = y_val_fmt(pt_y_coords),
      raw_y     = y_num_raw,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    if (has_color) pdf[["__color"]] <- c_vals_vec
    if (has_size)  pdf[["__size"]]  <- as.numeric(panel_df[["__size"]])
    if (has_shape) pdf[["__shape"]] <- as.character(panel_df[["__shape"]])

    pt_area <- max(12.0, min(260.0, as.numeric(tab$pointsizePlotBuilder)^2 * 5.0))
    mark_args <- list(filled = !isTRUE(tab$emptyCircles), clip = TRUE)
    if (!has_size) mark_args$size <- pt_area
    if (isTRUE(tab$blackOutlineDataPoint) && !has_shape) {
      mark_args$stroke <- "#222222"; mark_args$strokeWidth <- 0.8
    } else if (isTRUE(tab$whiteBorder) && !has_shape) {
      mark_args$stroke <- "#FFFFFF"; mark_args$strokeWidth <- 0.8
    }

    pt_tt <- list(jaspGraphsNg::vl_tooltip("_row_id:Q", title = "Row"))
    if (isTRUE(x_is_temporal)) pt_tt[[length(pt_tt) + 1L]] <- jaspGraphsNg::vl_temporal_tooltip("px", title = x_eff_title, meta = x_meta)
    if (isTRUE(y_is_temporal)) {
      pt_tt[[length(pt_tt) + 1L]] <- jaspGraphsNg::vl_temporal_tooltip("py", title = y_eff_title, meta = y_meta)
    } else {
      pt_tt[[length(pt_tt) + 1L]] <- jaspGraphsNg::vl_tooltip("raw_y:Q", format = ".3f", title = y_eff_title)
    }
    if (has_color) {
      pt_tt[[length(pt_tt) + 1L]] <- if (isTRUE(color_is_num)) {
        jaspGraphsNg::vl_tooltip("__color:Q", format = ".3f", title = color_title)
      } else {
        jaspGraphsNg::vl_tooltip("__color:N", title = color_title)
      }
    }

    sz_enc <- if (has_size) {
      s_lo <- max(10.0, tab$pointSizeMin^2 * 6.0)
      s_hi <- max(s_lo + 10.0, tab$pointSizeMax^2 * 12.0)
      jaspGraphsNg::vl_q("__size", title = size_title, scale = jaspGraphsNg::vl_scale(range = c(s_lo, s_hi)), legend = make_legend(size_title))
    } else NULL
    sh_enc <- if (has_shape) {
      jaspGraphsNg::vl_n("__shape", title = shape_title, sort = shape_levels, legend = make_legend(shape_title))
    } else NULL

    pt_alpha <- tab$alphaPlotBuilder
    if (isTRUE(allow_selection)) {
      ch_pt <- do.call(jaspGraphsNg::vl_mark_point, c(list(jaspGraphsNg::vl_chart(pdf)), mark_args))
      ch_pt <- encode_xy(
        ch_pt, "px", "py",
        color   = color_enc(),
        size    = sz_enc,
        shape   = sh_enc,
        opacity = jaspGraphsNg::vl_cond("jasp_select", max(0.08, pt_alpha), max(0.04, pt_alpha * 0.25)),
        tooltip = pt_tt
      ) |> jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points("jasp_select", fields = "_row_id", toggle = TRUE))
    } else {
      mark_args$opacity <- max(0.08, pt_alpha)
      ch_pt <- do.call(jaspGraphsNg::vl_mark_point, c(list(jaspGraphsNg::vl_chart(pdf)), mark_args))
      ch_pt <- encode_xy(ch_pt, "px", "py", color = color_enc(), size = sz_enc, shape = sh_enc, tooltip = pt_tt)
    }
    layer_builders[["point"]] <- list(ch_pt)
  }

  # 2. RM connecting lines
  if (isTRUE(tab$connectRMPlotBuilder) && identical(tab$isRM, "RM") && ("ID" %in% names(panel_df))) {
    rdf <- data.frame(
      ID    = as.character(panel_df[["ID"]]),
      px    = pt_x_coords,
      py    = pt_y_coords,
      x_ord = x_num_raw,
      stringsAsFactors = FALSE
    )
    if (has_color) rdf[["__color"]] <- c_vals_vec
    rdf <- rdf[order(rdf$ID, rdf$x_ord), , drop = FALSE]
    ch_rm <- jaspGraphsNg::vl_chart(rdf) |>
      jaspGraphsNg::vl_mark_line(opacity = max(0.05, tab$lineRMtransparency), strokeWidth = max(0.5, tab$lineRMsize * 1.6), clip = TRUE)
    ch_rm <- encode_xy(
      ch_rm, "px", "py",
      detail = jaspGraphsNg::vl_n("ID"),
      order  = jaspGraphsNg::vl_q("x_ord"),
      color  = if (has_color) color_enc() else jaspGraphsNg::vl_value("#555555")
    )
    layer_builders[["rm_lines"]] <- list(ch_rm)
  }

  # 3. Boxplot
  if (isTRUE(tab$addBoxplot) && isTRUE(y_is_num)) {
    b_parts <- list(); wh_parts <- list(); cap_parts <- list(); out_parts <- list()
    w_box <- tab$widthBoxplotPlotBuilder
    bw_half <- max(0.04, min(0.35, 0.35 * w_box / n_c_lvls))
    groups_b <- if (has_color && !isTRUE(color_is_num)) as.list(color_levels) else list(NULL)
    x_unique <- sort(unique(x_num_raw))
    dodge_b <- tab$dodgeBoxplotPlotBuilder
    coef_b <- max(0.0, tab$outlierCoefBoxplotPlotBuilder)
    w_wh_b <- tab$widthWhiskersPlotBuilder
    want_out <- isTRUE(tab$outlierBoxplotPlotBuilder)

    for (xv in x_unique) {
      for (cl in groups_b) {
        idx_c <- which(x_num_raw == xv & (if (is.null(cl)) TRUE else (c_vals_chr == cl)) & is.finite(y_num_raw))
        if (length(idx_c) == 0L) next
        vals <- y_num_raw[idx_c]
        qs <- unname(stats::quantile(vals, probs = c(0.25, 0.5, 0.75), type = 7L, names = FALSE))
        iqr <- qs[3L] - qs[1L]
        lo_f <- qs[1L] - coef_b * iqr; hi_f <- qs[3L] + coef_b * iqr
        inl <- vals[vals >= lo_f & vals <= hi_f]
        w_lo <- if (length(inl) > 0L) min(qs[1L], min(inl)) else qs[1L]
        w_hi <- if (length(inl) > 0L) max(qs[3L], max(inl)) else qs[3L]
        cx <- xv + if (!is.null(cl)) dodge_offset(cl, dodge_b) else 0.0
        cap_h <- bw_half * max(0.2, min(1.0, w_wh_b / max(0.1, w_box)))

        rb <- data.frame(cx = cx, x_lo = cx - bw_half, x_hi = cx + bw_half, q1 = qs[1L], med = qs[2L], q3 = qs[3L], w_lo = w_lo, w_hi = w_hi)
        rw <- data.frame(cx = c(cx, cx), v0 = c(w_lo, qs[3L]), v1 = c(qs[1L], w_hi))
        rc <- data.frame(x0 = c(cx - cap_h, cx - cap_h), x1 = c(cx + cap_h, cx + cap_h), v = c(w_lo, w_hi))
        if (!is.null(cl)) {
          rb[["__color"]] <- cl
          rw[["__color"]] <- c(cl, cl)
          rc[["__color"]] <- c(cl, cl)
        }
        b_parts[[length(b_parts) + 1L]] <- rb
        wh_parts[[length(wh_parts) + 1L]] <- rw
        cap_parts[[length(cap_parts) + 1L]] <- rc
        if (want_out) {
          ovs <- vals[vals < lo_f | vals > hi_f]
          if (length(ovs) > 0L) {
            ro <- data.frame(cx = rep(cx, length(ovs)), v = ovs)
            if (!is.null(cl)) ro[["__color"]] <- rep(cl, length(ovs))
            out_parts[[length(out_parts) + 1L]] <- ro
          }
        }
      }
    }
    if (length(b_parts) > 0L) {
      bdf <- do.call(rbind, b_parts); wdf <- do.call(rbind, wh_parts); cdf <- do.call(rbind, cap_parts)
      lw_b <- max(0.6, tab$widthLineBoxplotPlotBuilder * 1.4)
      blk_b <- isTRUE(tab$blackOutlineBoxplot)
      wht_b <- isTRUE(tab$whiteOutlineBoxplot)
      ol_col <- if (blk_b) jaspGraphsNg::vl_value("#222222") else if (wht_b) jaspGraphsNg::vl_value("#FFFFFF") else color_enc()
      rect_stroke <- if (blk_b) "#222222" else if (wht_b) "#FFFFFF" else NULL
      box_layers <- list()
      if (flip) {
        box_layers[[1L]] <- jaspGraphsNg::vl_chart(wdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("v0"), x2 = jaspGraphsNg::vl_field("v1"), y = x_ch("cx"), color = ol_col)
        box_layers[[2L]] <- jaspGraphsNg::vl_chart(cdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("v"), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"), color = ol_col)
        box_layers[[3L]] <- jaspGraphsNg::vl_chart(bdf) |>
          jaspGraphsNg::vl_mark_rect(opacity = tab$alphaBoxplotPlotBuilder, stroke = rect_stroke, strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("q1"), x2 = jaspGraphsNg::vl_field("q3"), y = x_ch("x_lo"), y2 = jaspGraphsNg::vl_field("x_hi"), fill = fill_enc())
        box_layers[[4L]] <- jaspGraphsNg::vl_chart(bdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b + 0.8, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("med"), y = x_ch("x_lo"), y2 = jaspGraphsNg::vl_field("x_hi"), color = ol_col)
      } else {
        box_layers[[1L]] <- jaspGraphsNg::vl_chart(wdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("cx"), y = y_ch("v0"), y2 = jaspGraphsNg::vl_field("v1"), color = ol_col)
        box_layers[[2L]] <- jaspGraphsNg::vl_chart(cdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch("v"), color = ol_col)
        box_layers[[3L]] <- jaspGraphsNg::vl_chart(bdf) |>
          jaspGraphsNg::vl_mark_rect(opacity = tab$alphaBoxplotPlotBuilder, stroke = rect_stroke, strokeWidth = lw_b, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x_lo"), x2 = jaspGraphsNg::vl_field("x_hi"), y = y_ch("q1"), y2 = jaspGraphsNg::vl_field("q3"), fill = fill_enc())
        box_layers[[4L]] <- jaspGraphsNg::vl_chart(bdf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_b + 0.8, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x_lo"), x2 = jaspGraphsNg::vl_field("x_hi"), y = y_ch("med"), color = ol_col)
      }
      if (length(out_parts) > 0L) {
        odf <- do.call(rbind, out_parts)
        box_layers[[length(box_layers) + 1L]] <- encode_xy(
          jaspGraphsNg::vl_chart(odf) |> jaspGraphsNg::vl_mark_circle(size = max(16.0, tab$outlierSizeBoxplotPlotBuilder^2 * 24.0), clip = TRUE),
          "cx", "v", color = ol_col
        )
      }
      layer_builders[["boxplot"]] <- box_layers
    }
  }

  # 4. Violin
  if (isTRUE(tab$addViolin) && isTRUE(y_is_num)) {
    v_parts <- list(); vq_parts <- list()
    q_probs <- .parse_r_numeric_vec(tab$drawQuantilesViolinPlotBuilder)
    q_probs <- q_probs[q_probs > 0.0 & q_probs < 1.0]
    v_half_max <- max(0.08, min(0.38, 0.36 / n_c_lvls))
    groups_v <- if (has_color && !isTRUE(color_is_num)) as.list(color_levels) else list(NULL)
    x_unique <- sort(unique(x_num_raw))
    dodge_v <- tab$dodgeViolinPlotBuilder
    trim_v  <- isTRUE(tab$trimViolinPlotBuilder)

    for (xi_k in seq_along(x_unique)) {
      xv <- x_unique[xi_k]
      for (ci_k in seq_along(groups_v)) {
        cl <- groups_v[[ci_k]]
        idx_c <- which(x_num_raw == xv & (if (is.null(cl)) TRUE else (c_vals_chr == cl)) & is.finite(y_num_raw))
        if (length(idx_c) < 2L) next
        vals <- y_num_raw[idx_c]
        if ((max(vals) - min(vals)) == 0.0) next
        kd <- jaspGraphsNg::jg_fft_kde(vals, n_grid = 96L, cut = 1.5)
        xg <- kd$x; dg <- kd$y
        if (trim_v) {
          in_r <- (xg >= min(vals)) & (xg <= max(vals))
          if (sum(in_r) >= 4L) { xg <- xg[in_r]; dg <- dg[in_r] }
        }
        pk <- max(dg)
        if (!is.finite(pk) || pk <= 0.0) next
        cx <- xv + if (!is.null(cl)) dodge_offset(cl, dodge_v) else 0.0
        vid <- sprintf("v_%d_%d", xi_k, ci_k)
        w_pt <- (dg / pk) * v_half_max
        rv <- data.frame(vid = rep(vid, length(xg)), x0 = cx - w_pt, x1 = cx + w_pt, y = xg, stringsAsFactors = FALSE)
        if (!is.null(cl)) rv[["__color"]] <- rep(cl, length(xg))
        v_parts[[length(v_parts) + 1L]] <- rv
        if (length(q_probs) > 0L) {
          q_vals <- unname(stats::quantile(vals, probs = q_probs, type = 7L, names = FALSE))
          d_at_q <- stats::approx(xg, dg, xout = q_vals, rule = 2L)$y
          wq <- (d_at_q / pk) * v_half_max
          vq_parts[[length(vq_parts) + 1L]] <- data.frame(x0 = cx - wq, x1 = cx + wq, y = q_vals)
        }
      }
    }
    if (length(v_parts) > 0L) {
      vdf <- do.call(rbind, v_parts)
      v_layers <- list()
      if (flip) {
        v_layers[[1L]] <- jaspGraphsNg::vl_chart(vdf) |>
          jaspGraphsNg::vl_mark_area(opacity = tab$alphaViolinPlotBuilder * 0.65, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("y"), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"), detail = jaspGraphsNg::vl_n("vid"), fill = fill_enc())
      } else {
        v_layers[[1L]] <- jaspGraphsNg::vl_chart(vdf) |>
          jaspGraphsNg::vl_mark_area(orient = "horizontal", opacity = tab$alphaViolinPlotBuilder * 0.65, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch("y"), detail = jaspGraphsNg::vl_n("vid"), fill = fill_enc())
      }
      if (length(vq_parts) > 0L) {
        qdf <- do.call(rbind, vq_parts)
        v_layers[[2L]] <- if (flip) {
          jaspGraphsNg::vl_chart(qdf) |> jaspGraphsNg::vl_mark_rule(color = "#222222", strokeWidth = 1.0, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = y_ch("y"), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"))
        } else {
          jaspGraphsNg::vl_chart(qdf) |> jaspGraphsNg::vl_mark_rule(color = "#222222", strokeWidth = 1.0, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch("y"))
        }
      }
      layer_builders[["violin"]] <- v_layers
    }
  }

  # 5. Summary geometries (Count, Sum, Mean, Median)
  add_summary_family <- function(stat_key, field_name,
                                 want_bar, dodge_bar, w_bar, a_bar,
                                 want_dash, dodge_dash, w_dash, lw_dash, a_dash, blk_dash,
                                 want_line, dodge_line, lw_line, a_line, blk_line,
                                 want_area, dodge_area, a_area,
                                 want_dot, dodge_dot, sz_dot, a_dot, blk_dot, wht_dot,
                                 want_val, fs_val, acc_val, a_val, blk_val) {
    if (!(want_bar || want_dash || want_line || want_area || want_dot || want_val)) return(invisible(NULL))
    eff_dodge <- if (want_bar) dodge_bar else if (want_dot) dodge_dot else dodge_line
    sdf <- summary_groups_df(eff_dodge)
    if (is.null(sdf) || nrow(sdf) == 0L) return(invisible(NULL))

    step_temporal <- function() {
      xs_u <- sort(unique(sdf$x_pos_num))
      if (length(xs_u) >= 2L) min(diff(xs_u)) else 86400.0
    }
    bw_h <- if (isTRUE(x_is_temporal)) max(1.0, 0.35 * step_temporal() * w_bar / n_c_lvls) else max(0.05, min(0.4, 0.4 * w_bar / n_c_lvls))

    if (want_bar) {
      bdf_s <- sdf
      bdf_s$x0 <- x_val_fmt(sdf$x_pos_num - bw_h)
      bdf_s$x1 <- x_val_fmt(sdf$x_pos_num + bw_h)
      bdf_s$y0 <- rep(0.0, nrow(sdf))
      bdf_s$y1 <- sdf[[field_name]]
      layer_builders[[paste0(stat_key, "_bar")]] <<- list(
        if (flip) {
          jaspGraphsNg::vl_chart(bdf_s) |> jaspGraphsNg::vl_mark_rect(opacity = a_bar, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = y_ch("y0"), x2 = jaspGraphsNg::vl_field("y1"), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"), fill = fill_enc())
        } else {
          jaspGraphsNg::vl_chart(bdf_s) |> jaspGraphsNg::vl_mark_rect(opacity = a_bar, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch("y0"), y2 = jaspGraphsNg::vl_field("y1"), fill = fill_enc())
        }
      )
    }
    if (want_area) {
      layer_builders[[paste0(stat_key, "_area")]] <<- list(
        encode_xy(jaspGraphsNg::vl_chart(sdf) |> jaspGraphsNg::vl_mark_area(opacity = a_area * 0.4, clip = TRUE), "x_pos", field_name, fill = fill_enc())
      )
    }
    if (want_line) {
      layer_builders[[paste0(stat_key, "_line")]] <<- list(
        encode_xy(
          jaspGraphsNg::vl_chart(sdf) |> jaspGraphsNg::vl_mark_line(strokeWidth = max(1.0, lw_line * 1.8), opacity = a_line, clip = TRUE),
          "x_pos", field_name, order = jaspGraphsNg::vl_q("x_ord"), color = color_enc(force_black = blk_line)
        )
      )
    }
    if (want_dash) {
      dh <- if (isTRUE(x_is_temporal)) max(1.0, 0.30 * step_temporal() * w_dash / n_c_lvls) else max(0.05, min(0.4, 0.35 * w_dash / n_c_lvls))
      ddf_s <- sdf
      ddf_s$x0 <- x_val_fmt(sdf$x_pos_num - dh)
      ddf_s$x1 <- x_val_fmt(sdf$x_pos_num + dh)
      layer_builders[[paste0(stat_key, "_dash")]] <<- list(
        if (flip) {
          jaspGraphsNg::vl_chart(ddf_s) |> jaspGraphsNg::vl_mark_rule(strokeWidth = max(1.5, lw_dash * 2.2), opacity = a_dash, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = y_ch(field_name), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"), color = color_enc(force_black = blk_dash))
        } else {
          jaspGraphsNg::vl_chart(ddf_s) |> jaspGraphsNg::vl_mark_rule(strokeWidth = max(1.5, lw_dash * 2.2), opacity = a_dash, clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch(field_name), color = color_enc(force_black = blk_dash))
        }
      )
    }
    if (want_dot) {
      stroke_d <- if (blk_dot) "#222222" else if (wht_dot) "#FFFFFF" else NULL
      layer_builders[[paste0(stat_key, "_dot")]] <<- list(
        encode_xy(
          jaspGraphsNg::vl_chart(sdf) |> jaspGraphsNg::vl_mark_circle(size = max(24.0, sz_dot^2 * 3.5), opacity = a_dot, stroke = stroke_d, clip = TRUE),
          "x_pos", field_name, color = color_enc()
        )
      )
    }
    if (want_val) {
      vdf_s <- sdf
      vdf_s$lbl <- vapply(sdf[[field_name]], function(v) .pb_format_accuracy(v, acc_val), character(1L))
      layer_builders[[paste0(stat_key, "_value")]] <<- list(
        encode_xy(
          jaspGraphsNg::vl_chart(vdf_s) |> jaspGraphsNg::vl_mark_text(
            dy = if (!flip) -10 else 0, dx = if (flip) 12 else 0, opacity = a_val,
            fontSize = max(8L, min(20L, as.integer(fs_val * 0.75))), clip = TRUE
          ),
          "x_pos", field_name, text = jaspGraphsNg::vl_text("lbl"), color = color_enc(force_black = blk_val)
        )
      )
    }
    invisible(NULL)
  }

  # Lazy option access: only read sub-parameters for enabled summary families (optimal Salsa caching!)
  if (isTRUE(tab$addCountBar) || isTRUE(tab$addCountDash) || isTRUE(tab$addCountLine) ||
      isTRUE(tab$addCountArea) || isTRUE(tab$addCountDot) || isTRUE(tab$addCountValue)) {
    add_summary_family(
      "count", "count",
      isTRUE(tab$addCountBar), tab$dodgeCountBar, tab$barwidthCountBar, tab$alphaCountBar,
      isTRUE(tab$addCountDash), tab$dodgeCountDash, tab$dashwidthCountDash, tab$linewidthCountDash, tab$alphaCountDash, isTRUE(tab$blackOutlineCountDash),
      isTRUE(tab$addCountLine), tab$dodgeCountLine, tab$linewidthCountLine, tab$alphaCountLine, isTRUE(tab$blackOutlineCountLine),
      isTRUE(tab$addCountArea), tab$dodgeCountArea, tab$alphaCountArea,
      isTRUE(tab$addCountDot), tab$dodgeCountDot, tab$sizeCountDot, tab$alphaCountDot, isTRUE(tab$blackOutlineCountDot), isTRUE(tab$whiteOutlineCountDot),
      isTRUE(tab$addCountValue), tab$fontsizeCountValue, tab$accuracyCountValue, tab$alphaCountValue, isTRUE(tab$blackOutlineCountValue)
    )
  }
  if (isTRUE(tab$addSumBar) || isTRUE(tab$addSumDash) || isTRUE(tab$addSumLine) ||
      isTRUE(tab$addSumArea) || isTRUE(tab$addSumDot) || isTRUE(tab$addSumValue)) {
    add_summary_family(
      "sum", "sum",
      isTRUE(tab$addSumBar), tab$dodgeSumBar, tab$widthSumBar, tab$alphaSumBar,
      isTRUE(tab$addSumDash), tab$dodgeSumDash, tab$widthSumDash, tab$linewidthSumDash, tab$alphaSumDash, isTRUE(tab$blackOutlineSumDash),
      isTRUE(tab$addSumLine), tab$dodgeSumLine, tab$linewidthSumLine, tab$alphaSumLine, isTRUE(tab$blackOutlineSumLine),
      isTRUE(tab$addSumArea), tab$dodgeSumArea, tab$alphaSumArea,
      isTRUE(tab$addSumDot), tab$dodgeSumDot, tab$sizeSumDot, tab$alphaSumDot, isTRUE(tab$blackOutlineSumDot), isTRUE(tab$whiteOutlineSumDot),
      isTRUE(tab$addSumValue), tab$fontsizeSumValue, tab$accuracySumValue, tab$alphaSumValue, isTRUE(tab$blackOutlineSumValue)
    )
  }
  if (isTRUE(tab$addMeanBar) || isTRUE(tab$addMeanDash) || isTRUE(tab$addMeanLine) ||
      isTRUE(tab$addMeanArea) || isTRUE(tab$addMeanDot) || isTRUE(tab$addMeanValue)) {
    add_summary_family(
      "mean", "mean",
      isTRUE(tab$addMeanBar), tab$dodgeMeanBar, tab$widthMeanBar, tab$alphaMeanBar,
      isTRUE(tab$addMeanDash), tab$dodgeMeanDash, tab$dashwidthMeanDash, tab$linewidthMeanDash, tab$alphaMeanDash, isTRUE(tab$blackOutlineMeanDash),
      isTRUE(tab$addMeanLine), tab$dodgeMeanLine, tab$linewidthMeanLine, tab$alphaMeanLine, isTRUE(tab$blackOutlineMeanLine),
      isTRUE(tab$addMeanArea), tab$dodgeMeanArea, tab$alphaMeanArea,
      isTRUE(tab$addMeanDot), tab$dodgeMeanDot, tab$sizeMeanDot, tab$alphaMeanDot, isTRUE(tab$blackOutlineMeanDot), isTRUE(tab$whiteOutlineMeanDot),
      isTRUE(tab$addMeanValue), tab$fontsizeMeanValue, tab$accuracyMeanValue, tab$alphaMeanValue, isTRUE(tab$blackOutlineMeanValue)
    )
  }
  if (isTRUE(tab$addMedianBar) || isTRUE(tab$addMedianDash) || isTRUE(tab$addMedianLine) ||
      isTRUE(tab$addMedianArea) || isTRUE(tab$addMedianDot) || isTRUE(tab$addMedianValue)) {
    add_summary_family(
      "median", "median",
      isTRUE(tab$addMedianBar), tab$dodgeMedianBar, tab$widthMedianBar, tab$alphaMedianBar,
      isTRUE(tab$addMedianDash), tab$dodgeMedianDash, tab$dashwidthMedianDash, tab$linewidthMedianDash, tab$alphaMedianDash, isTRUE(tab$blackOutlineMedianDash),
      isTRUE(tab$addMedianLine), tab$dodgeMedianLine, tab$linewidthMedianLine, tab$alphaMedianLine, isTRUE(tab$blackOutlineMedianLine),
      isTRUE(tab$addMedianArea), tab$dodgeMedianArea, tab$alphaMedianArea,
      isTRUE(tab$addMedianDot), tab$dodgeMedianDot, tab$sizeMedianDot, tab$alphaMedianDot, isTRUE(tab$blackOutlineMedianDot), isTRUE(tab$whiteOutlineMedianDot),
      isTRUE(tab$addMedianValue), tab$fontsizeMedianValue, tab$accuracyMedianValue, tab$alphaMedianValue, isTRUE(tab$blackOutlineMedianValue)
    )
  }

  # 6. Stacked proportions (BarStack / AreaStack in bivariate mode)
  if ((isTRUE(tab$addBarStack) || isTRUE(tab$addAreaStack)) && has_color && !isTRUE(color_is_num)) {
    s_p <- summary_groups_df(0.0)
    if (!is.null(s_p) && nrow(s_p) > 0L) {
      x_tots <- tapply(abs(s_p$sum), s_p$x_ord, sum)
      tot_for_row <- as.numeric(x_tots[as.character(s_p$x_ord)])
      tot_for_row[!is.finite(tot_for_row) | tot_for_row == 0.0] <- 1.0
      val_p <- if (identical(tab$propMode, "relative")) s_p$sum / tot_for_row else s_p$sum
      pdf_st <- data.frame(
        x_pos     = x_val_fmt(s_p$x_ord),
        `__color` = s_p[["__color"]],
        val       = val_p,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      if (isTRUE(tab$addBarStack)) {
        layer_builders[["barstack"]] <- list(
          encode_xy(jaspGraphsNg::vl_chart(pdf_st) |> jaspGraphsNg::vl_mark_bar(opacity = tab$alphaBarStack, clip = TRUE), "x_pos", "val", color = color_enc())
        )
      }
      if (isTRUE(tab$addAreaStack)) {
        layer_builders[["areastack"]] <- list(
          encode_xy(jaspGraphsNg::vl_chart(pdf_st) |> jaspGraphsNg::vl_mark_area(opacity = tab$alphaAreaStack, clip = TRUE), "x_pos", "val", color = color_enc())
        )
      }
    }
  }

  # 7. Error bars & Ribbons
  eb_specs <- list(
    list(key = "range_errorbar", flag = isTRUE(tab$addRangeErrorBar), lo = "min", hi = "max",
         dodge_f = "dodgeRangeErrorBar", w_f = "widthRangeErrorBar", lw_f = "linewidthRangeErrorBar", a_f = "transparencyRangeErrorBar", blk_f = "blackOutlineRangeErrorBar"),
    list(key = "sd_errorbar", flag = isTRUE(tab$addSDErrorBar), lo = "sd_lo", hi = "sd_hi",
         dodge_f = "dodgeSDErrorBar", w_f = "widthSDErrorBar", lw_f = "linewidthSDErrorBar", a_f = "transparencySDErrorBar", blk_f = "blackOutlineSDErrorBar"),
    list(key = "sem_errorbar", flag = isTRUE(tab$addSEMErrorBar), lo = "se_lo", hi = "se_hi",
         dodge_f = "dodgeSEMErrorBar", w_f = "widthSEMErrorBar", lw_f = "linewidthSEMErrorBar", a_f = "transparencySEMErrorBar", blk_f = "blackOutlineSEMErrorBar"),
    list(key = "ci95_errorbar", flag = isTRUE(tab$addCI95ErrorBar), lo = "ci_lo", hi = "ci_hi",
         dodge_f = "dodgeCI95ErrorBar", w_f = "widthCI95ErrorBar", lw_f = "linewidthCI95ErrorBar", a_f = "transparencyCI95ErrorBar", blk_f = "blackOutlineCI95ErrorBar")
  )
  for (eb in eb_specs) {
    if (!eb$flag) next
    edf <- summary_groups_df(tab[[eb$dodge_f]])
    if (is.null(edf) || nrow(edf) == 0L) next
    w_eb <- tab[[eb$w_f]]
    lw_e <- max(0.8, tab[[eb$lw_f]] * 1.5)
    a_eb <- tab[[eb$a_f]]
    col_e <- color_enc(force_black = isTRUE(tab[[eb$blk_f]]))
    cap_h <- if (isTRUE(x_is_temporal)) {
      xs_u <- sort(unique(edf$x_pos_num))
      step_t <- if (length(xs_u) >= 2L) min(diff(xs_u)) else 86400.0
      max(1.0, 0.25 * step_t * w_eb / n_c_lvls)
    } else {
      max(0.03, min(0.25, 0.3 * w_eb / n_c_lvls))
    }
    c_df <- data.frame(
      x0 = c(x_val_fmt(edf$x_pos_num - cap_h), x_val_fmt(edf$x_pos_num - cap_h)),
      x1 = c(x_val_fmt(edf$x_pos_num + cap_h), x_val_fmt(edf$x_pos_num + cap_h)),
      v  = c(edf[[eb$lo]], edf[[eb$hi]]),
      stringsAsFactors = FALSE
    )
    if ("__color" %in% names(edf)) c_df[["__color"]] <- c(edf[["__color"]], edf[["__color"]])
    layer_builders[[eb$key]] <- if (flip) {
      list(
        jaspGraphsNg::vl_chart(edf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_e, opacity = a_eb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch(eb$lo), x2 = jaspGraphsNg::vl_field(eb$hi), y = x_ch("x_pos"), color = col_e),
        jaspGraphsNg::vl_chart(c_df) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_e, opacity = a_eb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("v"), y = x_ch("x0"), y2 = jaspGraphsNg::vl_field("x1"), color = col_e)
      )
    } else {
      list(
        jaspGraphsNg::vl_chart(edf) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_e, opacity = a_eb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x_pos"), y = y_ch(eb$lo), y2 = jaspGraphsNg::vl_field(eb$hi), color = col_e),
        jaspGraphsNg::vl_chart(c_df) |> jaspGraphsNg::vl_mark_rule(strokeWidth = lw_e, opacity = a_eb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x0"), x2 = jaspGraphsNg::vl_field("x1"), y = y_ch("v"), color = col_e)
      )
    }
  }

  rb_specs <- list(
    list(key = "range_ribbon", flag = isTRUE(tab$addRangeRibbon), lo = "min", hi = "max", a_f = "alphaRangeRibbon", blk_f = "blackOutlineRangeRibbon"),
    list(key = "sd_ribbon", flag = isTRUE(tab$addSdRibbon), lo = "sd_lo", hi = "sd_hi", a_f = "alphaSdRibbon", blk_f = "blackOutlineSdRibbon"),
    list(key = "sem_ribbon", flag = isTRUE(tab$addSemRibbon), lo = "se_lo", hi = "se_hi", a_f = "alphaSemRibbon", blk_f = "blackOutlineSemRibbon"),
    list(key = "ci95_ribbon", flag = isTRUE(tab$addCi95Ribbon), lo = "ci_lo", hi = "ci_hi", a_f = "alphaCi95Ribbon", blk_f = "blackOutlineCi95Ribbon")
  )
  for (rb in rb_specs) {
    if (!rb$flag) next
    rdf_b <- summary_groups_df(0.0)
    if (is.null(rdf_b) || nrow(rdf_b) < 2L) next
    a_rb <- tab[[rb$a_f]]
    blk_rb <- isTRUE(tab[[rb$blk_f]])
    layer_builders[[rb$key]] <- list(
      if (flip) {
        jaspGraphsNg::vl_chart(rdf_b) |> jaspGraphsNg::vl_mark_area(orient = "horizontal", opacity = a_rb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch(rb$lo), x2 = jaspGraphsNg::vl_field(rb$hi), y = x_ch("x_pos"), fill = fill_enc(force_black = blk_rb))
      } else {
        jaspGraphsNg::vl_chart(rdf_b) |> jaspGraphsNg::vl_mark_area(opacity = a_rb, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("x_pos"), y = y_ch(rb$lo), y2 = jaspGraphsNg::vl_field(rb$hi), fill = fill_enc(force_black = blk_rb))
      }
    )
  }

  # 8. Curve fit (`lm` / `loess`)
  if (isTRUE(tab$addCurveFitPlotBuilder) && isTRUE(y_is_num)) {
    cf_parts <- list()
    groups_cf <- if (has_color && !isTRUE(color_is_num) && !(tab$colorByGroup %in% c("x", "y"))) as.list(color_levels) else list(NULL)
    cf_method <- tab$curvaFitMethod
    for (cl in groups_cf) {
      idx_c <- which((if (is.null(cl)) TRUE else (c_vals_chr == cl)) & is.finite(x_num_raw) & is.finite(y_num_raw))
      if (length(idx_c) < 2L) next
      fit <- .fit_smoother_1d(x_num_raw[idx_c], y_num_raw[idx_c], method = cf_method, ci_level = 0.95)
      if (is.null(fit)) next
      df_c <- data.frame(x = x_val_fmt(fit$x), y = fit$y, lo = fit$lo, hi = fit$hi, stringsAsFactors = FALSE)
      if (!is.null(cl)) df_c[["__color"]] <- rep(cl, length(fit$x))
      cf_parts[[length(cf_parts) + 1L]] <- df_c
    }
    if (length(cf_parts) > 0L) {
      cf_df <- do.call(rbind, cf_parts)
      blk_cf <- isTRUE(tab$blackOutlineCurveFit)
      cf_layers <- list()
      if (isTRUE(tab$seCurveFit)) {
        cf_layers[[length(cf_layers) + 1L]] <- if (flip) {
          jaspGraphsNg::vl_chart(cf_df) |> jaspGraphsNg::vl_mark_area(orient = "horizontal", opacity = max(0.05, tab$transparencyCurveFit), clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = y_ch("lo"), x2 = jaspGraphsNg::vl_field("hi"), y = x_ch("x"), fill = fill_enc(force_black = blk_cf))
        } else {
          jaspGraphsNg::vl_chart(cf_df) |> jaspGraphsNg::vl_mark_area(opacity = max(0.05, tab$transparencyCurveFit), clip = TRUE) |>
            jaspGraphsNg::vl_encode(x = x_ch("x"), y = y_ch("lo"), y2 = jaspGraphsNg::vl_field("hi"), fill = fill_enc(force_black = blk_cf))
        }
      }
      cf_layers[[length(cf_layers) + 1L]] <- encode_xy(
        jaspGraphsNg::vl_chart(cf_df) |> jaspGraphsNg::vl_mark_line(strokeWidth = max(1.0, tab$linewidthCurveFit * 1.8), clip = TRUE),
        "x", "y", color = color_enc(force_black = blk_cf)
      )
      layer_builders[["curve_fit"]] <- cf_layers
    }
  }

  # 9. Stat ellipse
  if (isTRUE(tab$addStatEllipse) && isTRUE(x_is_num) && isTRUE(y_is_num)) {
    ell_parts <- list()
    groups_el <- if (has_color && !isTRUE(color_is_num)) as.list(color_levels) else list(NULL)
    e_type <- tab$ellipseType; e_lvl <- tab$levelEllipse
    for (ci_k in seq_along(groups_el)) {
      cl <- groups_el[[ci_k]]
      idx_c <- which(if (is.null(cl)) rep(TRUE, n_rows) else (c_vals_chr == cl))
      if (length(idx_c) < 3L) next
      ep <- .pb_compute_stat_ellipse(x_num_raw[idx_c], y_num_raw[idx_c], ellipse_type = e_type, level = e_lvl)
      if (is.null(ep)) next
      df_e <- data.frame(eid = rep(sprintf("e_%d", ci_k), length(ep$x)), ord = seq_along(ep$x), x = ep$x, y = ep$y, stringsAsFactors = FALSE)
      if (!is.null(cl)) df_e[["__color"]] <- rep(cl, length(ep$x))
      ell_parts[[length(ell_parts) + 1L]] <- df_e
    }
    if (length(ell_parts) > 0L) {
      edf_el <- do.call(rbind, ell_parts)
      layer_builders[["stat_ellipse"]] <- list(
        encode_xy(
          jaspGraphsNg::vl_chart(edf_el) |> jaspGraphsNg::vl_mark_line(strokeWidth = 1.8, fillOpacity = max(0.0, min(0.8, tab$fillEllipse)), clip = TRUE),
          "x", "y", detail = jaspGraphsNg::vl_n("eid"), order = jaspGraphsNg::vl_q("ord"),
          color = color_enc(), fill = fill_enc()
        )
      )
    }
  }

  # 10. Reference lines & Identity line
  if (isTRUE(tab$addReferenceLinePlotBuilder)) {
    ref_layers <- list()
    ref_col <- jaspGraphsNg::jg_sanitize_css_color(tab$colorReferenceLine, fallback = "#A9A9A9")
    ref_lw <- max(0.6, tab$linewidhtReferenceLines * 1.4)
    for (xv in .parse_r_numeric_vec(tab$xReferenceLine)) {
      rdf_x <- data.frame(v = xv)
      ref_layers[[length(ref_layers) + 1L]] <- if (flip) {
        jaspGraphsNg::vl_chart(rdf_x) |> jaspGraphsNg::vl_mark_rule(color = ref_col, strokeDash = c(5, 4), strokeWidth = ref_lw, clip = TRUE) |>
          jaspGraphsNg::vl_encode(y = x_ch("v"))
      } else {
        jaspGraphsNg::vl_chart(rdf_x) |> jaspGraphsNg::vl_mark_rule(color = ref_col, strokeDash = c(5, 4), strokeWidth = ref_lw, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = x_ch("v"))
      }
    }
    for (yv in .parse_r_numeric_vec(tab$yReferenceLine)) {
      rdf_y <- data.frame(v = yv)
      ref_layers[[length(ref_layers) + 1L]] <- if (flip) {
        jaspGraphsNg::vl_chart(rdf_y) |> jaspGraphsNg::vl_mark_rule(color = ref_col, strokeDash = c(5, 4), strokeWidth = ref_lw, clip = TRUE) |>
          jaspGraphsNg::vl_encode(x = y_ch("v"))
      } else {
        jaspGraphsNg::vl_chart(rdf_y) |> jaspGraphsNg::vl_mark_rule(color = ref_col, strokeDash = c(5, 4), strokeWidth = ref_lw, clip = TRUE) |>
          jaspGraphsNg::vl_encode(y = y_ch("v"))
      }
    }
    if (length(ref_layers) > 0L) layer_builders[["reference_lines"]] <- ref_layers
  }

  if (isTRUE(tab$addIdentityLinePlotBuilder) && isTRUE(x_is_num) && isTRUE(y_is_num) && length(x_num_raw) > 0L) {
    x0 <- min(x_num_raw); x1 <- max(x_num_raw)
    y0 <- min(y_num_raw); y1 <- max(y_num_raw)
    idf <- if (isTRUE(tab$reversedirectionIdentityLine)) {
      data.frame(x = c(x0, x1), y = c(y1, y0))
    } else {
      data.frame(x = c(x0, x1), y = c(y0, y1))
    }
    layer_builders[["identity_line"]] <- list(
      encode_xy(
        jaspGraphsNg::vl_chart(idf) |>
          jaspGraphsNg::vl_mark_line(color = jaspGraphsNg::jg_sanitize_css_color(tab$colorIdentityLine, fallback = "#A9A9A9"), strokeWidth = 1.5, strokeDash = c(4, 3), clip = TRUE),
        "x", "y"
      )
    )
  }

  # 11. Point data labels
  if (has_label) {
    lbl_vals <- trimws(as.character(panel_df[["__label"]]))
    keep_l <- !is.na(lbl_vals) & nzchar(lbl_vals)
    if (any(keep_l)) {
      ldf <- data.frame(
        px  = x_val_fmt(pt_x_coords[keep_l]),
        py  = y_val_fmt(pt_y_coords[keep_l]),
        lbl = lbl_vals[keep_l],
        stringsAsFactors = FALSE
      )
      if (has_color) ldf[["__color"]] <- c_vals_vec[keep_l]
      layer_builders[["point_labels"]] <- list(
        encode_xy(
          jaspGraphsNg::vl_chart(ldf) |> jaspGraphsNg::vl_mark_text(dy = -8, fontSize = max(7L, min(18L, as.integer(tab$fontsizeDataLabels * 2.5))), clip = TRUE),
          "px", "py", text = jaspGraphsNg::vl_text("lbl"), color = color_enc()
        )
      )
    }
  }

  # Assemble layers in requested `layerOrder`
  lo_str <- trimws(tab$layerOrder)
  desired <- if (nzchar(lo_str)) .parse_csv_str_list(lo_str) else character(0)
  desired <- desired[nzchar(desired)]
  ordered_keys <- c(desired[desired %in% names(layer_builders)], setdiff(names(layer_builders), desired))
  layers <- list()
  for (k in ordered_keys) layers <- c(layers, layer_builders[[k]])

  if (length(layers) == 0L && n_rows > 0L) {
    fb_df <- data.frame(px = x_val_fmt(pt_x_coords), py = y_val_fmt(pt_y_coords), stringsAsFactors = FALSE)
    layers[[1L]] <- encode_xy(jaspGraphsNg::vl_chart(fb_df) |> jaspGraphsNg::vl_mark_circle(size = 36, opacity = 0.6, clip = TRUE), "px", "py")
  }

  # Panel filter matcher for annotations / comparison lines / p-values
  matches_panel <- function(row, c_keys, r_keys, g_keys) {
    checks <- list(col = c_keys, row = r_keys, grid = g_keys)
    for (role in names(checks)) {
      req <- ""
      for (k in checks[[role]]) {
        v <- trimws(.coerce_single_str(row[[k]], ""))
        if (nzchar(v)) { req <- v; break }
      }
      pfv <- panel_facet_vals[[role]] %||% ""
      if (nzchar(req) && nzchar(pfv) && !identical(pfv, req)) return(FALSE)
    }
    TRUE
  }

  # 12. Custom text annotations
  anns <- tab$annotationPlotBuilder
  if (length(anns) > 0L) {
    for (ann in anns) {
      txt <- trimws(.coerce_single_str(ann$annotationText, ""))
      if (!nzchar(txt)) next
      if (!matches_panel(ann, c("ColumnAnnotation", "RMColumnAnnotation"), c("RowAnnotation", "RMRowAnnotation"), c("GridAnnotation", "RMGridAnnotation"))) next
      ax <- .coerce_opt_float(ann$annotationX, NA_real_)
      ay <- .coerce_opt_float(ann$annotationY, NA_real_)
      if (!is.finite(ax) || !is.finite(ay)) next
      ax_eff <- if (!isTRUE(x_is_num)) ax - 1.0 else ax
      ay_eff <- if (!isTRUE(y_is_num)) ay - 1.0 else ay
      adf_t <- data.frame(x = ax_eff, y = ay_eff, lbl = txt, stringsAsFactors = FALSE)
      fs_a <- max(8L, min(24L, as.integer(round(.coerce_opt_float(ann$annotationSize, 4.5) * 2.5))))
      col_a <- jaspGraphsNg::jg_sanitize_css_color(.coerce_single_str(ann$colorText, "black"), fallback = "#000000")
      layers[[length(layers) + 1L]] <- encode_xy(
        jaspGraphsNg::vl_chart(adf_t) |> jaspGraphsNg::vl_mark_text(fontSize = fs_a, color = col_a, clip = TRUE),
        "x", "y", text = jaspGraphsNg::vl_text("lbl")
      )
    }
  }

  # 13. Custom comparison lines
  comp_lines <- tab$annotationLineList
  if (length(comp_lines) > 0L) {
    for (ln in comp_lines) {
      if (!matches_panel(ln, c("ColumnAnnotationCompLine", "RMColumnCompLine"), c("RowAnnotationCompLine", "RMRowCompLine"), c("GridAnnotationCompLine", "RMGridCompLine"))) next
      x0_l <- .coerce_opt_float(ln$xAnnotation, NA_real_)
      x1_l <- .coerce_opt_float(ln$xendAnnotation, NA_real_)
      y0_l <- .coerce_opt_float(ln$yAnnotation, NA_real_)
      y1_l <- .coerce_opt_float(ln$yendAnnotation, NA_real_)
      if (!all(is.finite(c(x0_l, x1_l, y0_l, y1_l)))) next
      if (!isTRUE(x_is_num)) { x0_l <- x0_l - 1.0; x1_l <- x1_l - 1.0 }
      col_l <- jaspGraphsNg::jg_sanitize_css_color(.coerce_single_str(ln$colorAnnotationLine, "black"), fallback = "#000000")
      seg_df <- data.frame(x = c(x0_l, x1_l), y = c(y0_l, y1_l))
      layers[[length(layers) + 1L]] <- encode_xy(
        jaspGraphsNg::vl_chart(seg_df) |> jaspGraphsNg::vl_mark_line(color = col_l, strokeWidth = 1.6, clip = TRUE),
        "x", "y"
      )
      lbl_l <- trimws(.coerce_single_str(ln$textAnnotationline, ""))
      if (nzchar(lbl_l)) {
        dist_l <- .coerce_opt_float(ln$textDistanceAnnotationLine, 0.5)
        fs_l <- max(8L, min(22L, as.integer(round(.coerce_opt_float(ln$textSizeAnnotationLine, 5.5) * 2.2))))
        tdf_l <- data.frame(x = 0.5 * (x0_l + x1_l), y = 0.5 * (y0_l + y1_l) + dist_l * (y_span * 0.08), lbl = lbl_l, stringsAsFactors = FALSE)
        layers[[length(layers) + 1L]] <- encode_xy(
          jaspGraphsNg::vl_chart(tdf_l) |> jaspGraphsNg::vl_mark_text(color = col_l, fontSize = fs_l, clip = TRUE),
          "x", "y", text = jaspGraphsNg::vl_text("lbl")
        )
      }
    }
  }

  # 14. Pairwise P-value brackets
  pw_list <- tab$pairwiseComparisons
  if (length(pw_list) > 0L && !isTRUE(x_is_num) && isTRUE(y_is_num)) {
    x_map <- stats::setNames(seq.int(0L, length.out = length(x_levels)), x_levels)
    pv_col <- jaspGraphsNg::jg_sanitize_css_color(tab$labelcolor, fallback = "#000000")
    pv_fs  <- max(8L, min(20L, as.integer(round(tab$labelSizePValue * 2.4))))
    y_pos_pv <- tab$yPositionPValue
    step_d   <- tab$stepDistance
    bracket_idx <- 0L
    for (cmp in pw_list) {
      if (!matches_panel(cmp, c("ColumnPValue", "RMColumnPValue"), c("RowPValue", "RMRowPValue"), c("GridPValue", "RMGridPValue"))) next
      g1 <- trimws(.coerce_single_str(cmp$group1, ""))
      g2 <- trimws(.coerce_single_str(cmp$group2, ""))
      padj <- trimws(.coerce_single_str(cmp$pAdj, ""))
      if (!(g1 %in% names(x_map)) || !(g2 %in% names(x_map)) || !nzchar(padj)) next
      x1_b <- as.numeric(x_map[[g1]]); x2_b <- as.numeric(x_map[[g2]])
      y_b <- y_pos_pv + bracket_idx * step_d * y_span
      tip <- max(0.01, .coerce_opt_float(cmp$tipLengthPValue, 0.03)) * y_span
      lw_p <- max(0.8, .coerce_opt_float(cmp$bracketSizePValue, 0.3) * 3.0)
      bdf_p <- data.frame(x = c(x1_b, x1_b, x2_b, x2_b), y = c(y_b - tip, y_b, y_b, y_b - tip), o = 0:3)
      layers[[length(layers) + 1L]] <- encode_xy(
        jaspGraphsNg::vl_chart(bdf_p) |> jaspGraphsNg::vl_mark_line(color = pv_col, strokeWidth = lw_p, clip = TRUE),
        "x", "y", order = jaspGraphsNg::vl_q("o")
      )
      tdf_p <- data.frame(x = 0.5 * (x1_b + x2_b), y = y_b + 0.03 * y_span, lbl = padj, stringsAsFactors = FALSE)
      layers[[length(layers) + 1L]] <- encode_xy(
        jaspGraphsNg::vl_chart(tdf_p) |> jaspGraphsNg::vl_mark_text(color = pv_col, fontSize = pv_fs, clip = TRUE),
        "x", "y", text = jaspGraphsNg::vl_text("lbl")
      )
      bracket_idx <- bracket_idx + 1L
    }
  }

  chart_p <- if (length(layers) > 1L) jaspGraphsNg::vl_layer(layers) else layers[[1L]]
  chart_p <- chart_p |> jaspGraphsNg::vl_properties(width = as.integer(panel_width), height = as.integer(panel_height))
  if (nzchar(panel_title)) chart_p <- chart_p |> jaspGraphsNg::vl_properties(title = panel_title)
  if (length(layers) > 1L) {
    if (has_color) {
      chart_p <- chart_p |>
        jaspGraphsNg::vl_resolve_scale(color = "shared", fill = "shared") |>
        jaspGraphsNg::vl_resolve_legend(color = "shared", fill = "shared")
    }
    if (has_size) {
      chart_p <- chart_p |> jaspGraphsNg::vl_resolve_scale(size = "shared") |> jaspGraphsNg::vl_resolve_legend(size = "shared")
    }
    if (has_shape) {
      chart_p <- chart_p |> jaspGraphsNg::vl_resolve_scale(shape = "shared") |> jaspGraphsNg::vl_resolve_legend(shape = "shared")
    }
  }
  chart_p
}

# ── Per-Tab Cached `jasp_step` Worker (Salsa Mode B on `tab`, projected `sub`) ─

.build_plot_builder_tab_step <- jaspNg::jasp_step(cache = "auto") %jasp%
  function(sub, tab) {
    # NOTE: NEVER read `tab$value` here so renaming a tab title hits 100% Salsa CAS!
    if (identical(tab$isRM, "RM")) {
      rm_res <- .pb_build_rm_long_frame(sub, tab)
      if (!is.null(rm_res$error) || is.null(rm_res$df)) {
        return(list(error = rm_res$error %||% "Could not construct repeated-measures dataset."))
      }
      df_base      <- rm_res$df
      level_orders <- rm_res$level_orders
      x_var     <- tab$xVarRM %||% ""
      y_var     <- "Value"
      cols_var  <- tab$colSplitRM %||% ""
      rows_var  <- tab$rowSplitRM %||% ""
      grid_var  <- tab$gridVarRM %||% ""
      group_var <- tab$groupVarRM %||% ""
    } else {
      df_base      <- sub$to_data_frame(include_row_id = TRUE)
      level_orders <- list()
      x_var     <- tab$variableXPlotBuilder %||% ""
      y_var     <- tab$variableYPlotBuilder %||% ""
      cols_var  <- tab$columnsvariableSplitPlotBuilder %||% ""
      rows_var  <- tab$rowsvariableSplitPlotBuilder %||% ""
      grid_var  <- tab$gridVariablePlotBuilder %||% ""
      group_var <- tab$variableColorPlotBuilder %||% ""
    }

    if (!nzchar(x_var) && !nzchar(y_var)) return(list(empty = TRUE))

    color_by <- tab$colorByGroup
    color_var <- switch(color_by,
      grouping    = group_var,
      x           = x_var,
      y           = y_var,
      splitColumn = cols_var,
      splitRow    = rows_var,
      ""
    )
    size_var  <- if (isTRUE(tab$sizeByVariable)) (tab$sizeVariablePlotBuilder %||% "") else ""
    shape_var <- if (isTRUE(tab$shapebyVariable)) (tab$pointShapeVariable %||% "") else ""
    label_var <- tab$labelVariablePlotBuilder %||% ""

    active_non_label <- unique(c(x_var, y_var, color_var, cols_var, rows_var, grid_var, size_var, shape_var))
    active_non_label <- active_non_label[nzchar(active_non_label) & (active_non_label %in% names(df_base))]
    if (length(active_non_label) > 0L) {
      keep <- rep(TRUE, nrow(df_base))
      for (c_nm in active_non_label) {
        v <- df_base[[c_nm]]
        if (is.double(v)) keep <- keep & !is.na(v) & is.finite(v)
        else keep <- keep & !is.na(v)
      }
      df <- df_base[keep, , drop = FALSE]
    } else {
      df <- df_base
    }
    if (nrow(df) == 0L) {
      return(list(error = "No complete observations available after filtering missing values."))
    }

    disp_of <- function(col) {
      if (!nzchar(col)) return("")
      if (identical(col, "Value")) return("Value")
      if (col %in% sub$columns) return(sub$display_name(col))
      jaspNg::jasp_decode(col)
    }
    meta_of <- function(col) {
      if (nzchar(col) && !identical(col, "Value") && (col %in% sub$columns)) .safe_col_meta(sub, col) else NULL
    }
    levels_of <- function(col) {
      str_vals <- .vec_to_str(df[[col]])
      obs <- unique(str_vals[!is.na(str_vals)])
      if (col %in% names(level_orders)) {
        lv <- level_orders[[col]]
        pres <- lv[lv %in% obs]
        return(c(pres, setdiff(obs, pres)))
      }
      .ordered_levels_for_col(df[[col]], observed_only = TRUE)
    }

    x_type_decl <- jaspNg::jasp_qml_type(tab, "variableXPlotBuilder", default = "") %||% ""
    y_type_decl <- jaspNg::jasp_qml_type(tab, "variableYPlotBuilder", default = "") %||% ""
    c_type_decl <- jaspNg::jasp_qml_type(tab, "variableColorPlotBuilder", default = "") %||% ""

    x_meta <- meta_of(x_var); y_meta <- meta_of(y_var)
    color_meta <- meta_of(color_var); size_meta <- meta_of(size_var)

    x_is_temporal <- nzchar(x_var) && (x_var %in% names(df)) && .is_temporal_vec(df[[x_var]], meta = x_meta, decl_type = x_type_decl)
    y_is_temporal <- nzchar(y_var) && (y_var %in% names(df)) && !identical(y_var, "Value") && .is_temporal_vec(df[[y_var]], meta = y_meta, decl_type = y_type_decl)
    x_is_num <- !x_is_temporal && nzchar(x_var) && (x_var %in% names(df)) && .is_numeric_vec(df[[x_var]], meta = x_meta, decl_type = x_type_decl)
    y_is_num <- !y_is_temporal && nzchar(y_var) && (y_var %in% names(df)) && (identical(y_var, "Value") || .is_numeric_vec(df[[y_var]], meta = y_meta, decl_type = y_type_decl))
    color_is_num <- nzchar(color_var) && (color_var %in% names(df)) && .is_numeric_vec(df[[color_var]], meta = color_meta, decl_type = c_type_decl)

    work_df <- df
    x_levels <- character(0); y_levels <- character(0)
    color_levels <- character(0); shape_levels <- character(0)

    if (nzchar(x_var) && (x_var %in% names(df))) {
      if (x_is_temporal) {
        work_df[["__x_num"]] <- .vec_to_epoch_seconds(df[[x_var]])
      } else if (x_is_num) {
        work_df[["__x_num"]] <- .vec_to_numeric_float(df[[x_var]], meta = x_meta)
      } else {
        mapped_x <- .pb_apply_label_map(.vec_to_str(df[[x_var]]), levels_of(x_var), tab$xAxisLabelRenamer, "originalXLabel", "newXLabel")
        work_df[["__x_str"]] <- mapped_x$values
        x_levels <- mapped_x$levels
      }
    }
    if (nzchar(y_var) && (y_var %in% names(df))) {
      if (y_is_temporal) {
        work_df[["__y_num"]] <- .vec_to_epoch_seconds(df[[y_var]])
      } else if (y_is_num) {
        work_df[["__y_num"]] <- .vec_to_numeric_float(df[[y_var]], meta = y_meta)
      } else {
        mapped_y <- .pb_apply_label_map(.vec_to_str(df[[y_var]]), levels_of(y_var), tab$yAxisLabelRenamer, "originalYLabel", "newYLabel")
        work_df[["__y_str"]] <- mapped_y$values
        y_levels <- mapped_y$levels
      }
    }

    if (isTRUE(tab$enableSort) && !x_is_num && !x_is_temporal && y_is_num && length(x_levels) > 0L) {
      agg_fn <- if (identical(tab$aggregationFun, "median")) stats::median else jaspStatsNg::js_safe_mean
      scores <- vapply(x_levels, function(lv) {
        sub_y <- work_df[["__y_num"]][work_df[["__x_str"]] == lv]
        if (length(sub_y) > 0L) agg_fn(sub_y) else 0.0
      }, numeric(1L))
      x_levels <- x_levels[order(scores, decreasing = identical(tab$sortXLabelsOrder, "Decreasing"))]
    }
    if (isTRUE(tab$enableSortY) && !y_is_num && !y_is_temporal && x_is_num && length(y_levels) > 0L) {
      agg_fn <- if (identical(tab$aggregationFunY, "median")) stats::median else jaspStatsNg::js_safe_mean
      scores_y <- vapply(y_levels, function(lv) {
        sub_x <- work_df[["__x_num"]][work_df[["__y_str"]] == lv]
        if (length(sub_x) > 0L) agg_fn(sub_x) else 0.0
      }, numeric(1L))
      y_levels <- y_levels[order(scores_y, decreasing = identical(tab$sortYLabelsOrder, "Decreasing"))]
    }

    if (xor(nzchar(x_var), nzchar(y_var))) {
      u_only_y <- nzchar(y_var) && !nzchar(x_var)
      if (if (u_only_y) (y_is_num || y_is_temporal) else (x_is_num || x_is_temporal)) {
        work_df[["__u_num"]] <- if (u_only_y) work_df[["__y_num"]] else work_df[["__x_num"]]
      } else {
        work_df[["__u_str"]] <- if (u_only_y) work_df[["__y_str"]] else work_df[["__x_str"]]
      }
    }

    if (nzchar(color_var) && (color_var %in% names(df))) {
      if (color_is_num) {
        work_df[["__color"]] <- .vec_to_numeric_float(df[[color_var]], meta = color_meta)
      } else {
        mapped_c <- .pb_apply_label_map(.vec_to_str(df[[color_var]]), levels_of(color_var), tab$colorLabelRenamer, "originalColorLabel", "newColorLabel")
        work_df[["__color"]] <- mapped_c$values
        color_levels <- mapped_c$levels
      }
    }
    if (nzchar(size_var) && (size_var %in% names(df)))  work_df[["__size"]]  <- .vec_to_numeric_float(df[[size_var]], meta = size_meta)
    if (nzchar(shape_var) && (shape_var %in% names(df))) {
      shape_levels <- levels_of(shape_var)
      work_df[["__shape"]] <- .vec_to_str(df[[shape_var]])
    }
    if (nzchar(label_var) && (label_var %in% names(df))) work_df[["__label"]]      <- .vec_to_str(df[[label_var]])
    if (nzchar(cols_var) && (cols_var %in% names(df)))   work_df[["__facet_col"]]  <- .vec_to_str(df[[cols_var]])
    if (nzchar(rows_var) && (rows_var %in% names(df)))   work_df[["__facet_row"]]  <- .vec_to_str(df[[rows_var]])
    if (nzchar(grid_var) && (grid_var %in% names(df)))   work_df[["__facet_grid"]] <- .vec_to_str(df[[grid_var]])

    # Shared numeric domains across panels
    x_dom_global <- NULL; y_dom_global <- NULL
    if (isTRUE(x_is_num) && ("__x_num" %in% names(work_df))) {
      xa <- work_df[["__x_num"]]
      x_lo <- min(xa); x_hi <- max(xa)
      xr <- if (x_hi > x_lo) x_hi - x_lo else 1.0
      x_dom_global <- c(x_lo - max(0.0, tab$XPaddingFirst) * xr, x_hi + max(0.0, tab$XPaddingSecond) * xr)
    }
    if (isTRUE(y_is_num) && ("__y_num" %in% names(work_df))) {
      ya <- work_df[["__y_num"]]
      y_lo <- min(ya); y_hi <- max(ya)
      if (length(tab$pairwiseComparisons) > 0L) {
        y_top_pv <- tab$yPositionPValue + max(0L, length(tab$pairwiseComparisons) - 1L) * tab$stepDistance * max(1.0, y_hi - y_lo)
        y_hi <- max(y_hi, y_top_pv * 1.05)
      }
      yr <- if (y_hi > y_lo) y_hi - y_lo else 1.0
      y_dom_global <- c(y_lo - max(0.0, tab$YPaddingFirst) * yr, y_hi + max(0.0, tab$YPaddingSecond) * yr)
    }

    x_title <- { tx <- trimws(tab$titleXPlotBuilder); if (nzchar(tx)) tx else disp_of(x_var) }
    y_title <- { ty <- trimws(tab$titleYPlotBuilder); if (nzchar(ty)) ty else disp_of(y_var) }
    color_title <- disp_of(color_var); size_title <- disp_of(size_var); shape_title <- disp_of(shape_var)
    plot_title <- trimws(tab$titlePlotBuilder)
    plot_caption <- trimws(tab$captionPlotBuilder)
    w_px <- max(180L, min(1400L, as.integer(round(tab$widthPlotBuilder))))
    h_px <- max(160L, min(1200L, as.integer(round(tab$heightPlotBuilder))))

    has_cols <- nzchar(cols_var) && ("__facet_col" %in% names(work_df))
    has_rows <- nzchar(rows_var) && ("__facet_row" %in% names(work_df))
    has_grid <- nzchar(grid_var) && ("__facet_grid" %in% names(work_df))

    # ── Faceting Dispatch ────────────────────────────────────────────────────
    if (has_grid) {
      g_levels <- levels_of(grid_var)
      g_disp <- disp_of(grid_var)
      ncol <- max(1L, .coerce_opt_int(tab$ncolFacetWrap, 0L))
      if (ncol <= 1L && length(g_levels) > 1L) ncol <- min(3L, length(g_levels))
      free_x <- tab$scalesFacetWrap %in% c("free", "free_x")
      free_y <- tab$scalesFacetWrap %in% c("free", "free_y")
      cw <- max(160L, min(360L, as.integer(w_px %/% max(1L, min(ncol, length(g_levels)))) + 60L))
      ch <- max(150L, min(300L, h_px))

      panels_g <- list()
      for (gl in g_levels) {
        p_df <- work_df[work_df[["__facet_grid"]] == gl, , drop = FALSE]
        if (nrow(p_df) == 0L) next
        panels_g[[length(panels_g) + 1L]] <- .pb_render_single_panel(
          p_df, tab,
          x_var = x_var, y_var = y_var, color_var = color_var, size_var = size_var, shape_var = shape_var, label_var = label_var,
          x_is_num = x_is_num, y_is_num = y_is_num, color_is_num = color_is_num,
          x_levels = x_levels, y_levels = y_levels, color_levels = color_levels, shape_levels = shape_levels,
          x_title = x_title, y_title = y_title, color_title = color_title, size_title = size_title, shape_title = shape_title,
          x_domain_num = if (free_x) NULL else x_dom_global, y_domain_num = if (free_y) NULL else y_dom_global,
          panel_title = sprintf("%s: %s", g_disp, gl), panel_width = cw, panel_height = ch,
          allow_selection = FALSE, panel_facet_vals = list(grid = gl),
          x_meta = x_meta, y_meta = y_meta, x_is_temporal = x_is_temporal, y_is_temporal = y_is_temporal
        )
      }
      rows_v <- list()
      idx_seq <- seq.int(1L, length(panels_g), by = ncol)
      for (st_i in idx_seq) {
        en_i <- min(st_i + ncol - 1L, length(panels_g))
        chunk <- panels_g[st_i:en_i]
        rows_v[[length(rows_v) + 1L]] <- if (length(chunk) > 1L) jaspGraphsNg::vl_hconcat(chunk, spacing = 10L) else chunk[[1L]]
      }
      chart <- if (length(rows_v) > 1L) jaspGraphsNg::vl_vconcat(rows_v, spacing = 10L) else rows_v[[1L]]
      if (nzchar(color_var)) {
        chart <- chart |>
          jaspGraphsNg::vl_resolve_scale(color = "shared", fill = "shared") |>
          jaspGraphsNg::vl_resolve_legend(color = "shared", fill = "shared")
      }
      if (nzchar(plot_title)) chart <- chart |> jaspGraphsNg::vl_properties(title = plot_title)
      return(list(
        chart   = chart,
        caption = if (nzchar(plot_caption)) plot_caption else NULL,
        width   = min(1200L, cw * min(ncol, max(1L, length(panels_g))) + 80L),
        height  = min(1200L, ch * max(1L, length(rows_v)) + 60L)
      ))
    }

    if (has_cols || has_rows) {
      c_lvls <- if (has_cols) levels_of(cols_var) else "__all__"
      r_lvls <- if (has_rows) levels_of(rows_var) else "__all__"
      c_hdr <- { s <- trimws(tab$xAxisTitleSplit); if (nzchar(s)) s else disp_of(cols_var) }
      r_hdr <- { s <- trimws(tab$yAxisTitleSplit); if (nzchar(s)) s else disp_of(rows_var) }
      free_x <- tab$scales %in% c("free", "free_x")
      free_y <- tab$scales %in% c("free", "free_y")
      cw <- max(170L, min(360L, as.integer(w_px %/% max(1L, length(c_lvls))) + 60L))
      ch <- max(150L, min(300L, as.integer(h_px %/% max(1L, length(r_lvls))) + 40L))

      vrows_s <- list()
      for (rl in r_lvls) {
        hcells_s <- list()
        for (cl in c_lvls) {
          keep_p <- rep(TRUE, nrow(work_df))
          if (has_cols) keep_p <- keep_p & (work_df[["__facet_col"]] == cl)
          if (has_rows) keep_p <- keep_p & (work_df[["__facet_row"]] == rl)
          p_df <- work_df[keep_p, , drop = FALSE]
          t_parts <- c(
            if (has_cols) sprintf("%s: %s", c_hdr, cl),
            if (has_rows) sprintf("%s: %s", r_hdr, rl)
          )
          p_title <- paste(t_parts, collapse = " | ")
          if (nrow(p_df) == 0L) {
            hcells_s[[length(hcells_s) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(t = "No data", stringsAsFactors = FALSE)) |>
              jaspGraphsNg::vl_mark_text(size = 11) |>
              jaspGraphsNg::vl_encode(text = jaspGraphsNg::vl_text("t")) |>
              jaspGraphsNg::vl_properties(width = cw, height = ch, title = p_title)
            next
          }
          hcells_s[[length(hcells_s) + 1L]] <- .pb_render_single_panel(
            p_df, tab,
            x_var = x_var, y_var = y_var, color_var = color_var, size_var = size_var, shape_var = shape_var, label_var = label_var,
            x_is_num = x_is_num, y_is_num = y_is_num, color_is_num = color_is_num,
            x_levels = x_levels, y_levels = y_levels, color_levels = color_levels, shape_levels = shape_levels,
            x_title = x_title, y_title = y_title, color_title = color_title, size_title = size_title, shape_title = shape_title,
            x_domain_num = if (free_x) NULL else x_dom_global, y_domain_num = if (free_y) NULL else y_dom_global,
            panel_title = p_title, panel_width = cw, panel_height = ch,
            allow_selection = FALSE,
            panel_facet_vals = list(col = if (has_cols) cl else "", row = if (has_rows) rl else ""),
            x_meta = x_meta, y_meta = y_meta, x_is_temporal = x_is_temporal, y_is_temporal = y_is_temporal
          )
        }
        vrows_s[[length(vrows_s) + 1L]] <- if (length(hcells_s) > 1L) jaspGraphsNg::vl_hconcat(hcells_s, spacing = 10L) else hcells_s[[1L]]
      }
      chart <- if (length(vrows_s) > 1L) jaspGraphsNg::vl_vconcat(vrows_s, spacing = 10L) else vrows_s[[1L]]
      if (nzchar(color_var)) {
        chart <- chart |>
          jaspGraphsNg::vl_resolve_scale(color = "shared", fill = "shared") |>
          jaspGraphsNg::vl_resolve_legend(color = "shared", fill = "shared")
      }
      if (nzchar(plot_title)) chart <- chart |> jaspGraphsNg::vl_properties(title = plot_title)
      return(list(
        chart   = chart,
        caption = if (nzchar(plot_caption)) plot_caption else NULL,
        width   = min(1200L, cw * length(c_lvls) + 80L),
        height  = min(1200L, ch * length(r_lvls) + 60L)
      ))
    }

    # Unsplit single chart (full interactive `_row_id` + `jasp_select`)
    chart_single <- .pb_render_single_panel(
      work_df, tab,
      x_var = x_var, y_var = y_var, color_var = color_var, size_var = size_var, shape_var = shape_var, label_var = label_var,
      x_is_num = x_is_num, y_is_num = y_is_num, color_is_num = color_is_num,
      x_levels = x_levels, y_levels = y_levels, color_levels = color_levels, shape_levels = shape_levels,
      x_title = x_title, y_title = y_title, color_title = color_title, size_title = size_title, shape_title = shape_title,
      x_domain_num = x_dom_global, y_domain_num = y_dom_global,
      panel_title = plot_title, panel_width = w_px, panel_height = h_px,
      allow_selection = TRUE, panel_facet_vals = list(),
      x_meta = x_meta, y_meta = y_meta, x_is_temporal = x_is_temporal, y_is_temporal = y_is_temporal
    )
    list(
      chart   = chart_single,
      caption = if (nzchar(plot_caption)) plot_caption else NULL,
      width   = w_px,
      height  = h_px
    )
  }

# ── Combined Plot Grid Composer ──────────────────────────────────────────────

.pb_spec_with_tag <- function(spec, tag, hoisted_env) {
  clean <- .strip_selection_params(spec)
  clean[["$schema"]] <- NULL
  clean[["config"]] <- NULL
  if (!is.null(clean[["datasets"]]) && is.list(clean[["datasets"]])) {
    for (dk in names(clean[["datasets"]])) hoisted_env$datasets[[dk]] <- clean[["datasets"]][[dk]]
    clean[["datasets"]] <- NULL
  }
  if (nzchar(tag)) {
    existing <- clean[["title"]]
    if (is.character(existing) && length(existing) == 1L && nzchar(trimws(existing))) {
      clean[["title"]] <- sprintf("%s. %s", tag, existing)
    } else if (is.list(existing) && !is.null(existing$text) && nzchar(as.character(existing$text)[1L])) {
      clean[["title"]] <- sprintf("%s. %s", tag, as.character(existing$text)[1L])
    } else {
      clean[["title"]] <- tag
    }
  }
  clean
}

.pb_build_combined_grid_spec <- function(charts_by_id, opts) {
  spacing <- max(4L, min(60L, as.integer(round(opts$plot_spacing))))
  hoisted_env <- new.env(parent = emptyenv())
  hoisted_env$datasets <- list()

  col_grid <- NULL
  valid_cols <- Filter(function(r) nzchar(trimws(.coerce_single_str(r$plotIDs, ""))), opts$row_specifications)
  if (length(valid_cols) > 0L) {
    col_blocks <- list()
    for (cspec in valid_cols) {
      pids <- .parse_csv_str_list(cspec$plotIDs)
      lbls <- .parse_csv_str_list(cspec$labelsColumn)
      sub_specs <- list()
      for (idx in seq_along(pids)) {
        pid <- pids[idx]
        if (pid %in% names(charts_by_id)) {
          tag <- if (length(lbls) == length(pids) && nzchar(lbls[idx])) lbls[idx] else ""
          sub_specs[[length(sub_specs) + 1L]] <- .pb_spec_with_tag(charts_by_id[[pid]], tag, hoisted_env)
        }
      }
      if (length(sub_specs) == 1L) col_blocks[[length(col_blocks) + 1L]] <- sub_specs[[1L]]
      else if (length(sub_specs) > 1L) col_blocks[[length(col_blocks) + 1L]] <- list(vconcat = I(sub_specs), spacing = spacing)
    }
    if (length(col_blocks) == 1L) col_grid <- col_blocks[[1L]]
    else if (length(col_blocks) > 1L) col_grid <- list(hconcat = I(col_blocks), spacing = spacing)
  }

  row_grid <- NULL
  valid_rows <- Filter(function(r) nzchar(trimws(.coerce_single_str(r$plotIDsFullRow, ""))), opts$full_row_specifications)
  if (length(valid_rows) > 0L) {
    row_blocks <- list()
    for (rspec in valid_rows) {
      pids <- .parse_csv_str_list(rspec$plotIDsFullRow)
      lbls <- .parse_csv_str_list(rspec$labelsFullRow)
      sub_specs <- list()
      for (idx in seq_along(pids)) {
        pid <- pids[idx]
        if (pid %in% names(charts_by_id)) {
          tag <- if (length(lbls) == length(pids) && nzchar(lbls[idx])) lbls[idx] else ""
          sub_specs[[length(sub_specs) + 1L]] <- .pb_spec_with_tag(charts_by_id[[pid]], tag, hoisted_env)
        }
      }
      if (length(sub_specs) == 1L) row_blocks[[length(row_blocks) + 1L]] <- sub_specs[[1L]]
      else if (length(sub_specs) > 1L) row_blocks[[length(row_blocks) + 1L]] <- list(hconcat = I(sub_specs), spacing = spacing)
    }
    if (length(row_blocks) == 1L) row_grid <- row_blocks[[1L]]
    else if (length(row_blocks) > 1L) row_grid <- list(vconcat = I(row_blocks), spacing = spacing)
  }

  if (is.null(col_grid) && is.null(row_grid)) return(NULL)
  combined <- if (!is.null(col_grid) && !is.null(row_grid)) {
    list(`$schema` = "https://vega.github.io/schema/vega-lite/v6.json", vconcat = I(list(col_grid, row_grid)), spacing = spacing)
  } else {
    c(list(`$schema` = "https://vega.github.io/schema/vega-lite/v6.json"), col_grid %||% row_grid)
  }
  if (length(hoisted_env$datasets) > 0L) combined$datasets <- hoisted_env$datasets

  if (isTRUE(opts$get_common_legend)) {
    st <- new.env(parent = emptyenv())
    st$domains <- character(0)
    st$has_cont <- FALSE
    st$canonical_range <- NULL
    st$canonical_legend <- NULL

    collect_meta <- function(node) {
      if (!is.list(node) || is.data.frame(node)) return(invisible(NULL))
      enc <- node[["encoding"]]
      if (is.list(enc)) {
        for (ch_nm in c("color", "fill")) {
          ch_enc <- enc[[ch_nm]]
          if (is.list(ch_enc) && !is.null(ch_enc$field)) {
            if (identical(ch_enc$type, "quantitative")) st$has_cont <- TRUE
            sc <- ch_enc$scale
            if (is.list(sc) && !is.null(sc$domain)) {
              dom_key <- paste(as.character(unlist(sc$domain, use.names = FALSE)), collapse = "\x1f")
              st$domains <- unique(c(st$domains, dom_key))
              if (is.null(st$canonical_range) && !is.null(sc$range)) st$canonical_range <- sc$range
              if (is.null(st$canonical_legend) && ("legend" %in% names(ch_enc)) && !is.null(ch_enc$legend)) {
                st$canonical_legend <- ch_enc$legend
              }
            }
          }
        }
      }
      for (el in node) collect_meta(el)
    }

    apply_palette <- function(node) {
      if (!is.list(node) || is.data.frame(node)) return(node)
      is_asis <- inherits(node, "AsIs")
      if (is.list(node[["encoding"]])) {
        for (ch_nm in c("color", "fill")) {
          ch_enc <- node[["encoding"]][[ch_nm]]
          if (is.list(ch_enc) && !is.null(ch_enc$field)) {
            if (is.list(ch_enc$scale) && !is.null(st$canonical_range)) {
              ch_enc$scale$range <- st$canonical_range
            }
            if (!is.null(st$canonical_legend)) ch_enc$legend <- st$canonical_legend
            node[["encoding"]][[ch_nm]] <- ch_enc
          }
        }
      }
      nms <- names(node)
      for (i in seq_along(node)) {
        if (!is.null(node[[i]])) node[[i]] <- apply_palette(node[[i]])
      }
      if (is_asis) I(node) else node
    }

    collect_meta(combined)
    if (!isTRUE(st$has_cont) && length(st$domains) == 1L) {
      combined <- apply_palette(combined)
      combined$resolve <- list(
        scale  = list(color = "shared", fill = "shared"),
        legend = list(color = "shared", fill = "shared")
      )
    } else {
      combined$resolve <- list(
        scale  = list(color = "independent", fill = "independent"),
        legend = list(color = "independent", fill = "independent")
      )
    }
  } else {
    combined$resolve <- list(
      scale  = list(color = "independent", fill = "independent"),
      legend = list(color = "independent", fill = "independent")
    )
  }
  structure(combined, class = "jasp_vl_spec")
}

# ── Main `jasp_analysis` Entry Point ─────────────────────────────────────────

#' Plot Builder analysis (`jaspDescriptivesNg`).
#' @export
jaspPlotBuilder <- jaspNg::jasp_analysis(
  "jaspPlotBuilder",
  options    = PlotBuilderOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()

  tabs <- opts$plot_builder_tab
  if (length(tabs) == 0L) {
    report$callout(
      id      = "plot_builder_empty",
      content = "Add at least one plot tab and assign X or Y variables to build a plot.",
      level   = "info",
      title   = "Plot Builder"
    )
    return(report)
  }

  charts_by_id <- list()
  available_ids <- character(0)

  # CRITICAL CAS INVARIANT: loop over tabs OUTSIDE jasp_step(), project ONLY each tab's columns,
  # and never read `tab$value` inside `.build_plot_builder_tab_step()`!
  for (t_idx in seq_along(tabs)) {
    jaspNg::jasp_check_cancelled()
    tab <- tabs[[t_idx]]
    tab_id_label <- trimws(.coerce_single_str(tab$value, ""))
    if (!nzchar(tab_id_label)) tab_id_label <- sprintf("Plot %d", t_idx)
    tab_cols <- .pb_referenced_columns(tab)
    if (length(tab_cols) == 0L) next

    missing_cols <- setdiff(tab_cols, data$columns)
    if (length(missing_cols) > 0L) {
      disp_miss <- vapply(missing_cols, function(c_nm) data$display_name(c_nm), character(1L))
      report$callout(
        id      = jaspNg::jasp_safe_slug_id("plot_builder_err", tab_id_label, t_idx - 1L),
        content = sprintf("Column(s) not found in dataset: %s.", paste(disp_miss, collapse = ", ")),
        level   = "warning",
        title   = tab_id_label
      )
      next
    }

    sub <- data$select(tab_cols)
    out <- .build_plot_builder_tab_step(sub, tab)
    node_id <- jaspNg::jasp_safe_slug_id("plot_builder_tab", tab_id_label, t_idx - 1L)

    if (isTRUE(out$empty)) next
    if (!is.null(out$error)) {
      report$callout(id = paste0(node_id, "_err"), content = out$error, level = "warning", title = tab_id_label)
      next
    }

    charts_by_id[[tab_id_label]] <- out$chart
    available_ids <- c(available_ids, tab_id_label)
    report$plot(
      id            = node_id,
      title         = tab_id_label,
      spec_or_chart = out$chart,
      caption       = out$caption,
      width         = out$width,
      height        = out$height
    )
  }

  if (length(available_ids) > 0L) {
    report$callout(
      id      = "plot_builder_available_ids",
      content = sprintf("Available Plot IDs: %s", paste(available_ids, collapse = ", ")),
      level   = "info",
      title   = "Available Plot IDs"
    )
    grid_spec <- .pb_build_combined_grid_spec(charts_by_id, opts)
    if (!is.null(grid_spec)) {
      report$plot(
        id            = "plot_builder_grid",
        title         = "Combined Plot Grid",
        spec_or_chart = grid_spec,
        width         = max(240L, min(1600L, as.integer(round(opts$layout_width)))),
        height        = max(200L, min(1400L, as.integer(round(opts$layout_height))))
      )
    }
  } else {
    report$callout(
      id      = "plot_builder_no_vars",
      content = "Assign X-Axis and/or Y-Axis variables in a plot tab to display a figure.",
      level   = "info",
      title   = "Plot Builder"
    )
  }

  report
}
