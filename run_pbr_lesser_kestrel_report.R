##
## Launcher for the BSH & DGY Lesser Kestrel (Falco naumanni) PBR threshold
## review. Source this file (Ctrl+Shift+S in RStudio, or
## source("run_pbr_lesser_kestrel_report.R") at the console) to generate the
## report.
##

source("inputs/pbrSettings_LesserKestrel_BSH_DGY.R")
source("R/pbr_lesser_kestrel_analysis.R")
source("R/report.R")

output_file <- "outputs/pbr_lesser_kestrel_technical_note_BSH_DGY.docx"

report_params <- run_pbr_lesser_kestrel_analysis(fig_dir = "outputs/figures")

build_idf_report(
  output_file    = output_file,
  report_params  = report_params,
  template       = "report/pbr_lesser_kestrel_technical_note.rmd",
  reference_docx = reference_docx_path
)
