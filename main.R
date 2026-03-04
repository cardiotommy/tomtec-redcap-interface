# main.R — TomTec → REDCap pipeline entry point
#
# Usage (interactive):
#   source("main.R")                       # reads TOMTEC_PATH from .Renviron
#
# Usage (command line):
#   Rscript main.R /path/to/tomtec/exports

# ---------------------------------------------------------------------------
# 1. Load packages, credentials, and pull current REDCap data
# ---------------------------------------------------------------------------
source("requisites.R")

# ---------------------------------------------------------------------------
# 2. Resolve TomTec export directory
# ---------------------------------------------------------------------------
tomtec_path <- Sys.getenv("TOMTEC_PATH")

if (tomtec_path == "") {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) >= 1) tomtec_path <- args[1]
}

if (tomtec_path == "") {
  stop(
    "TomTec export directory not specified. ",
    "Set TOMTEC_PATH in your .Renviron file or pass it as the first argument:\n",
    "  Rscript main.R /path/to/exports"
  )
}

if (!dir.exists(tomtec_path)) {
  stop("Directory does not exist: ", tomtec_path)
}

# ---------------------------------------------------------------------------
# 3. Parse TomTec worksheets
# ---------------------------------------------------------------------------
source("worksheet_compiler.R")
worksheets <- combine_worksheets(path = tomtec_path)

if (nrow(worksheets) == 0) {
  stop(
    "No records found in: ", tomtec_path, "\n",
    "Check the directory contains TomTec .txt export files."
  )
}

message("Compiled ", nrow(worksheets), " TTE record(s) from ", tomtec_path)

# ---------------------------------------------------------------------------
# 4. Upload compiled worksheets to REDCap
# ---------------------------------------------------------------------------
redcap_write(
  ds_to_write             = worksheets,
  interbatch_delay        = 0.5,
  continue_on_error       = FALSE,
  redcap_uri              = uri,
  token                   = token,
  overwrite_with_blanks   = FALSE,
  convert_logical_to_integer = FALSE,
  verbose                 = TRUE,
  config_options          = NULL
)

# ---------------------------------------------------------------------------
# 5. Run pre/post-operative strain analysis and write status flags
# ---------------------------------------------------------------------------
source("redcap-push.R")
