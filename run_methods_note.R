##
## Nota metodologica dos relatorios mensais (BSH/DGY) -- documento separado, fixo entre meses
##
## Gera outputs/methods/IDF_monthly_reports_methods_note.docx com o capitulo de METODOS dos relatorios mensais
## (mesma numeracao e titulos do relatorio mensal). Os valores numericos do texto (limiares, janelas,
## tolerancias) sao lidos de inputs/monthlyReportSettings_BSH.R e _DGY.R (R/methods_note.R,
## read_setting_values()), por isso o documento acompanha sempre o que os relatorios mensais fazem -- basta
## voltar a correr este script depois de mudar um parametro nos settings. Se algum parametro tiver valor diferente
## entre os dois parques, e' assinalado no anexo "Parameter values".
##
## Uso: source("run_methods_note.R")
##

source("R/report.R")
source("R/methods_note.R")

farms <- c("BSH", "DGY")

source("R/curtailment_response_latency.R")   # valor por omissao dos cortes das bandas de latencia
mv <- build_methods_values(farms)
v <- mv$v; farm_differs <- mv$farm_differs; project_refs <- mv$project_refs
if (length(farm_differs) > 0L) {
  message("Parametros com valor DIFERENTE entre parques (valores do 1o parque usados no texto): ", paste(farm_differs, collapse = ", "))
}

## versao do codigo (mesma logica de IDF_monthly_report.R, get_code_version())
code_version <- tryCatch({
  h <- system2("git", c("log", "-1", "--format=%h"), stdout = TRUE, stderr = FALSE)
  d <- system2("git", c("log", "-1", "--format=%cs"), stdout = TRUE, stderr = FALSE)
  dirty <- length(system2("git", c("status", "--porcelain"), stdout = TRUE, stderr = FALSE)) > 0L
  paste0(h, " (", d, ")", if (dirty) " + uncommitted local changes" else "")
}, error = function(e) "not available")

figs <- build_methods_figures(v)

out_file <- file.path("outputs", "methods", "IDF_monthly_reports_methods_note.docx")
build_idf_report(
  out_file,
  list(
    title = "IDF Monthly Reports: Methods",
    project_refs = project_refs,
    document_date = format(Sys.Date(), "%Y-%m-%d"),
    authors = "Paulo E. Cardoso; Sandra Rodrigues",
    code_version = code_version,
    v = v, figs = figs, farm_differs = farm_differs
  ),
  template = "report/methods_note_template.rmd",
  reference_docx = "inputs/Mod.001.05_template_documentos_gerais.docx"
)
cat("Nota metodologica gravada em:", out_file, "\n")
