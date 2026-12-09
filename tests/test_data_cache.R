##
## Teste com dados simulados para R/data_cache.R
##
## Verifica load_or_read_cache(): 1a chamada le e grava; 2a chamada (mesma
## cache, force_reread=FALSE) tem de usar a cache SEM voltar a chamar
## read_fn(); force_reread=TRUE tem de voltar a chamar read_fn() e regravar.
##
## Correr: source("tests/test_data_cache.R")
##
## Depende de: data.table, fst
##

library(data.table)
source("R/data_cache.R")

cache_file <- file.path(tempdir(), "test_data_cache.fst")
if (file.exists(cache_file)) file.remove(cache_file)

n_calls <- 0L

## read_fn muda o conteudo a cada chamada (via n_calls), para conseguirmos
## detetar se load_or_read_cache() esta mesmo a evitar chama-la quando ha cache
make_read_fn <- function() {
  function() {
    n_calls <<- n_calls + 1L
    data.table(id = 1:3, value = n_calls) # value = numero da chamada, muda sempre
  }
}


## 1a chamada -- sem cache -- tem de chamar read_fn() e gravar o ficheiro ----
dt1 <- load_or_read_cache(cache_file, make_read_fn(), force_reread = FALSE)

cat("\n===== 1a chamada (sem cache previa) =====\n")
cat(sprintf("n_calls: %d (esperado: 1) -- %s\n", n_calls, if (n_calls == 1L) "OK" else "FALHOU"))
cat(sprintf("ficheiro de cache criado: %s (esperado: TRUE) -- %s\n",
           file.exists(cache_file), if (file.exists(cache_file)) "OK" else "FALHOU"))
cat(sprintf("dt1$value[1]: %d (esperado: 1) -- %s\n",
           dt1$value[1], if (dt1$value[1] == 1L) "OK" else "FALHOU"))


## 2a chamada -- cache existe, force_reread=FALSE -- NAO pode chamar read_fn() ----
dt2 <- load_or_read_cache(cache_file, make_read_fn(), force_reread = FALSE)

cat("\n===== 2a chamada (cache existe, force_reread=FALSE) =====\n")
cat(sprintf("n_calls: %d (esperado: 1, NAO deve ter aumentado) -- %s\n",
           n_calls, if (n_calls == 1L) "OK" else "FALHOU"))
cat(sprintf("dt2$value[1]: %d (esperado: 1, valor da 1a leitura, vindo da cache) -- %s\n",
           dt2$value[1], if (dt2$value[1] == 1L) "OK" else "FALHOU"))
cat(sprintf("dt2 identico a dt1: %s (esperado: TRUE)\n", isTRUE(all.equal(as.data.frame(dt1), as.data.frame(dt2)))))


## 3a chamada -- force_reread=TRUE -- TEM de chamar read_fn() e regravar ----
dt3 <- load_or_read_cache(cache_file, make_read_fn(), force_reread = TRUE)

cat("\n===== 3a chamada (force_reread=TRUE) =====\n")
cat(sprintf("n_calls: %d (esperado: 2, tem de ter aumentado) -- %s\n",
           n_calls, if (n_calls == 2L) "OK" else "FALHOU"))
cat(sprintf("dt3$value[1]: %d (esperado: 2, nova leitura) -- %s\n",
           dt3$value[1], if (dt3$value[1] == 2L) "OK" else "FALHOU"))


## 4a chamada -- confirma que a cache foi mesmo regravada com o novo conteudo ----
dt4 <- load_or_read_cache(cache_file, make_read_fn(), force_reread = FALSE)

cat("\n===== 4a chamada (cache regravada na 3a chamada, force_reread=FALSE) =====\n")
cat(sprintf("n_calls: %d (esperado: 2, NAO deve ter aumentado) -- %s\n",
           n_calls, if (n_calls == 2L) "OK" else "FALHOU"))
cat(sprintf("dt4$value[1]: %d (esperado: 2, cache atualizada na 3a chamada) -- %s\n",
           dt4$value[1], if (dt4$value[1] == 2L) "OK" else "FALHOU"))

file.remove(cache_file)
cat("\n(ficheiro de teste removido)\n")


## Timezone: fst NAO preserva o atributo tzone dos POSIXct no round-trip --
## so o instante em si (sempre UTC internamente). load_or_read_cache(tz=...)
## tem de reaplicar a tz depois de carregar da cache. Teste REAL (nao
## simulado) -- passa mesmo pelo fst::write_fst()/read_fst() -----------------

cache_file_tz <- file.path(tempdir(), "test_data_cache_tz.fst")
if (file.exists(cache_file_tz)) file.remove(cache_file_tz)

read_fn_tz <- function() {
  data.table(
    id = 1:2,
    ts = as.POSIXct(c("2026-06-01 01:00:00", "2026-06-01 02:00:00"), tz = "Asia/Samarkand")
  )
}

dt_tz_1 <- load_or_read_cache(cache_file_tz, read_fn_tz, force_reread = FALSE, tz = "Asia/Samarkand")
dt_tz_2 <- load_or_read_cache(cache_file_tz, read_fn_tz, force_reread = FALSE, tz = "Asia/Samarkand") # vem da cache

cat("\n===== load_or_read_cache(tz=...) preserva o timezone dos POSIXct =====\n")
cat(sprintf("tzone na 1a leitura (read_fn direto): '%s'\n", attr(dt_tz_1$ts, "tzone")))
cat(sprintf("tzone na 2a leitura (via cache fst):  '%s' (esperado: 'Asia/Samarkand') -- %s\n",
           attr(dt_tz_2$ts, "tzone"),
           if (identical(attr(dt_tz_2$ts, "tzone"), "Asia/Samarkand")) "OK" else "FALHOU"))
cat(sprintf("Instante preservado (mesmo valor absoluto, so a etiqueta e' que se perdia): %s -- %s\n",
           isTRUE(all.equal(as.numeric(dt_tz_1$ts), as.numeric(dt_tz_2$ts))),
           if (isTRUE(all.equal(as.numeric(dt_tz_1$ts), as.numeric(dt_tz_2$ts)))) "OK" else "FALHOU"))

file.remove(cache_file_tz)
cat("\n(ficheiro de teste removido)\n")

## PROTECAO: releitura que devolve 0 linhas NAO apaga uma cache existente com dados
cache_prot <- file.path(tempdir(), "test_data_cache_prot.fst")
if (file.exists(cache_prot)) file.remove(cache_prot)
load_or_read_cache(cache_prot, function() data.table(id = 1:3), force_reread = FALSE)
err_prot <- tryCatch({ load_or_read_cache(cache_prot, function() NULL, force_reread = TRUE); NULL }, error = function(e) conditionMessage(e))
stopifnot(!is.null(err_prot), grepl("NAO foi alterada", err_prot), nrow(fst::read_fst(cache_prot)) == 3L)
err_prot2 <- tryCatch({ load_or_read_cache(cache_prot, function() data.table(id = integer()), force_reread = TRUE); NULL }, error = function(e) conditionMessage(e))
stopifnot(!is.null(err_prot2), nrow(fst::read_fst(cache_prot)) == 3L)
## sem cache anterior: grava vazia como antes (gap genuino); com cache ja vazia tambem
cache_prot2 <- file.path(tempdir(), "test_data_cache_prot2.fst"); if (file.exists(cache_prot2)) file.remove(cache_prot2)
stopifnot(nrow(suppressMessages(load_or_read_cache(cache_prot2, function() NULL, force_reread = FALSE))) == 0L,
          nrow(suppressMessages(load_or_read_cache(cache_prot2, function() NULL, force_reread = TRUE))) == 0L)
## releitura com dados novos substitui normalmente
load_or_read_cache(cache_prot, function() data.table(id = 1:5), force_reread = TRUE)
stopifnot(nrow(fst::read_fst(cache_prot)) == 5L)
file.remove(cache_prot, cache_prot2)
cat("\nProtecao contra cache vazia -- OK\n")

## reuse_or_load_cache(): o objeto em memoria so' e' reutilizado se a cache em disco nao for mais recente
cf_mem <- file.path(tempdir(), "test_data_cache_mem.fst"); if (file.exists(cf_mem)) file.remove(cf_mem)
mem1 <- reuse_or_load_cache(NULL, "x", cf_mem, function() data.table(id = 1:3))
out_same <- capture.output(mem2 <- reuse_or_load_cache(mem1, "x", cf_mem, function() stop("nao devia ler")))
stopifnot(any(grepl("ja em memoria", out_same)), nrow(mem2) == 3L)
## outra corrida regrava a cache (mais recente) -> o objeto em memoria fica desatualizado e e' recarregado do disco
Sys.sleep(1.1); fst::write_fst(data.table(id = 1:7), cf_mem)
out_stale <- capture.output(mem3 <- reuse_or_load_cache(mem1, "x", cf_mem, function() stop("nao devia reler os brutos")))
stopifnot(any(grepl("desatualizada", out_stale)), nrow(mem3) == 7L)
## objeto sem data registada (ex: criado por codigo antigo) tambem e' recarregado
out_nomt <- capture.output(mem4 <- reuse_or_load_cache(data.table(id = 1:2), "x", cf_mem, function() stop("nao")))
stopifnot(any(grepl("desatualizada", out_nomt)), nrow(mem4) == 7L)
## sem ficheiro de cache em disco, o objeto em memoria e' sempre reutilizado
out_nofile <- capture.output(mem5 <- reuse_or_load_cache(data.table(id = 1:2), "y", file.path(tempdir(), "nao_existe.fst"), function() stop("nao")))
stopifnot(nrow(mem5) == 2L)
## force_reread continua a ir aos brutos
mem6 <- suppressMessages(reuse_or_load_cache(mem4, "x", cf_mem, function() data.table(id = 1:2), force_reread = TRUE)); stopifnot(nrow(mem6) == 2L)
file.remove(cf_mem)
cat("\nReutilizacao em memoria com verificacao da data da cache -- OK\n")
