# Keep the existing entry point for scripts and app modules.
source_module("modules/trajectory_models.R")
fcn_hist <- function(src) run_trajectory(src, "hist")
