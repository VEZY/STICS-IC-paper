# Optimize the six species independently with Beer-Lambert light interception.
#
# The screened starting factors, reduced bounds, observations, eligible sole
# crops, and rationale are all declared in 0-data/calibration.csv. Intercrop
# observations are never used to select parameters.

library(SticsRPacks)
source("1-code/functions.R")

# CroptimizR draws diagnostic plots during optimization. Route them to a null
# device because this script's reproducible products are the calibrated XML
# workspace and CSV summary, not an implicit Rplots.pdf file.
pdf(NULL)

source_workspace <- "0-data/usms_v11"
optimized_workspace <- "0-data/usms-optim-beer_v11"
output_file <- "2-outputs/optimization/optim_results_beer.csv"

# Override these paths through environment variables on another computer.
javastics <- Sys.getenv(
  "JAVASTICS_PATH",
  unset = "/Users/rvezy/Documents/dev/stics/JavaSTICS-v11.0.0-rc2"
)
stics_executable <- Sys.getenv(
  "STICS_EXECUTABLE",
  unset = ""
)
maxeval <- as.integer(Sys.getenv("CROPTIMIZR_MAXEVAL", unset = "150"))
args <- commandArgs(trailingOnly = TRUE)

if (identical(args, "--audit")) {
  plan <- read_calibration_plan("beer")
  validate_calibration_plan(plan, source_workspace)
  validate_angers_management_inputs(source_workspace)
  print(
    plan[c(
      "species",
      "step",
      "factor_name",
      "start_factor",
      "lower_factor",
      "upper_factor",
      "eligible_usms",
      "optimize",
      "reason"
    )],
    row.names = FALSE
  )
} else if (identical(args, "--diagnose-angers")) {
  diagnostic <- run_angers_barley_n_diagnostic(
    workspace = source_workspace,
    javastics = javastics,
    stics_executable = calibration_stics_executable(stics_executable)
  )
  print(diagnostic, row.names = FALSE, digits = 5)
} else {
  if (length(args) > 0L) {
    stop("Supported arguments are --audit and --diagnose-angers.")
  }
  result <- run_calibration_phase(
    phase = "beer",
    source_workspace = source_workspace,
    destination_workspace = optimized_workspace,
    output_file = output_file,
    javastics = normalizePath(javastics, winslash = "/", mustWork = TRUE),
    stics_executable = calibration_stics_executable(stics_executable),
    maxeval = maxeval
  )
  message(
    "Beer optimization complete: ",
    length(unique(result$species)),
    " species; summary written to ",
    output_file
  )
}
