## Nota metodologica dos relatorios mensais: leitura de settings, estrutura espelhada no mensal e render do docx
suppressMessages({library(data.table); library(ggplot2)})
source("R/methods_note.R"); source("R/report.R"); source("R/curtailment_response_latency.R")

## 1. read_setting_values()/merge_setting_values(): so' avalia atribuicoes avaliaveis isoladamente
tf <- tempfile(fileext = ".R")
writeLines(c('a <- 5', 'b <- c(2, 1, 0)', 'c <- some_missing_object + 1', 'd <- "x"', 'f()', 'a2 <- 7'), tf)
vv <- read_setting_values(tf, c("a", "b", "c", "d", "a2"))
stopifnot(identical(vv$a, 5), identical(vv$b, c(2, 1, 0)), is.null(vv$c), identical(vv$d, "x"), identical(vv$a2, 7))
mg <- merge_setting_values(list(F1 = list(a = 1, b = 2), F2 = list(a = 1, b = 3)))
stopifnot(identical(mg$common, list(a = 1)), identical(mg$differs, "b"))

## 2. valores reais dos settings: todos os parametros do texto existem, para os 2 parques
mv <- build_methods_values(c("BSH", "DGY"))
stopifnot(all(setdiff(methods_setting_names, "project_ref") %in% names(mv$v)),
          identical(mv$v$shutdown_time_thresholds, c(2, 1, 0)), identical(mv$v$latency_cutoffs_sec, c(20, 30, 40, 60)),
          grepl("BSH", mv$project_refs), grepl("DGY", mv$project_refs))

## 3. a estrutura de titulos da nota espelha a do relatorio mensal (mesma ordem; um nivel abaixo do capitulo 1 'Methods' => numeracao 1.n)
headings <- function(file) {
  x <- readLines(file, warn = FALSE)
  fence <- cumsum(grepl("^```", x)) %% 2L == 1L        # dentro de um chunk de codigo
  x <- x[!fence & !grepl("^```", x)]
  h <- x[grepl("^#{1,4} ", x)]
  gsub("^(#+) +", "\\1 ", h)
}
h_month <- headings("report/monthly_report_template.rmd")
h_note  <- headings("report/methods_note_template.rmd")
## o relatorio mensal fecha com o capitulo curto "Methodology, Definitions and Data Notes" e os anexos: a nota substitui-os pelo seu proprio anexo
h_month_core <- h_month[seq_len(match("# Methodology, Definitions and Data Notes", h_month) - 1L)]
h_note_core  <- h_note[seq_len(match("# Annexes", h_note) - 1L)]
## a nota agrupa o conteudo no capitulo "# Methods" (1): todos os titulos do relatorio mensal descem um nivel (1.n.m = n.m do relatorio)
stopifnot(identical(h_note_core[1], "# Methods"))
h_note_core <- sub("^#", "", h_note_core[-1])
stopifnot(identical(h_note_core, h_month_core))

## 4. render completo (pandoc) com os valores reais: docx criado, sem "NA"/"NULL" nem marcas de inline code por avaliar
if (nzchar(Sys.which("pandoc")) || rmarkdown::pandoc_available()) {
  out <- file.path(tempdir(), "methods_note_test.docx")
  build_idf_report(out, list(title = "IDF Monthly Reports: Methods", project_refs = mv$project_refs, document_date = "2026-01-01",
                             authors = "A; B", code_version = "abc", v = mv$v, figs = build_methods_figures(mv$v), farm_differs = mv$farm_differs),
                   template = "report/methods_note_template.rmd")
  stopifnot(file.exists(out), file.size(out) > 50000)
  txt <- system2("pandoc", c(shQuote(out), "-t", "plain", "--wrap=none"), stdout = TRUE, stderr = FALSE)
  txt <- paste(txt, collapse = "\n")
  stopifnot(!grepl("\\bNA\\b|NULL|`r ", txt), grepl("1000 m", txt), grepl("20, 30, 40 and 60 s", txt), grepl("2, 1 and 0 rpm", txt),
            grepl("Steppe-Eagle", txt), grepl("reference line of 600 m", txt))
  ## parametros do template todos declarados no YAML (erro de render se faltar) -- ja coberto pelo render acima
}
cat("\nNota metodologica -- OK\n")
