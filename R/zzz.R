#' Module descriptor for `jaspDescriptivesNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name = "jaspDescriptivesNg",
  version = "0.1.0",
  analyses = list(
    Descriptives           = Descriptives,
    raincloudPlots         = raincloudPlots,
    DescriptivesTimeSeries = DescriptivesTimeSeries,
    flexplot               = flexplot,
    jaspPlotBuilder        = jaspPlotBuilder
  )
)
