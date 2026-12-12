# Keep the existing entry point for scripts and app modules.
source_module("modules/trajectory_models.R")
fcn_karlinsky <- function(src) run_trajectory(src, "karlinsky")
