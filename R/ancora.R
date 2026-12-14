# Indicadores da edição mensal (decisões 15 e 18 e manchete aprovada em 10/12/2026).
# Lê as saídas de scripts/26_ancora_mensal.R; embargos federais (Ibama + ICMBio), corte raso.
ANC <- file.path(V4, "ancora")
an_A <- fread(file.path(ANC, "alertas.csv.gz"))[grupo == "corte_raso"]
an_A[, `:=`(vd = as.Date(vd), mes = substr(as.character(vd), 1, 7))]
an_L <- fread(file.path(ANC, "ha_por_dias.csv.gz"))[grupo_org == "federal" & dias <= 182, .(h6 = sum(ha)), by = aid]
an_A <- merge(an_A, an_L, by = "aid", all.x = TRUE)[is.na(h6), h6 := 0]
an_P <- fread(file.path(ANC, "serie_mensal.csv"))
ult <- function(col) max(an_P$mes[!is.na(an_P[[col]])])
M6 <- ult("federal_m6_pct_12m"); MJA <- ult("ha_ja_pct_12m")
MEDIANA <- fread(file.path(ANC, "mediana_tempo.csv"))[janela == "a2"]
FAIXAS <- fread(file.path(ANC, "faixas_5anos.csv"))
mes_fim <- function(m) seq(as.Date(paste0(m, "-01")), by = "month", length.out = 2)[2] - 1
MDET <- { z <- max(an_A$mes); if (mes_fim(z) <= max(an_A$vd)) z else sort(unique(an_A$mes), decreasing = TRUE)[2] }  # último mês completo do Deter
d1 <- function(m) as.Date(paste0(m, "-01"))
janela <- function(m, recuo = 0) { f <- seq(d1(m), by = "-1 month", length.out = 12 * recuo + 12); format(range(tail(f, 12)), "%Y-%m") }
no_periodo <- function(m, j) m >= j[1] & m <= j[2]
tx <- function(x) 100 * sum(x$h6) / sum(x$area_ha)
# manchete: 12 meses até M6; gráfico e tabela: ano civil (Marco, 10/12/2026), só anos com o prazo de 6 meses fechado
jm <- janela(M6); x_m <- an_A[no_periodo(mes, jm)]
ATUAL <- list(de = jm[1], ate = jm[2], amazonia = tx(x_m))
an_A[, ano := as.integer(substr(mes, 1, 4))]
ANO_6M <- as.integer(substr(M6, 1, 4)) - (substr(M6, 6, 7) != "12")
x_a <- an_A[ano %in% 2017:ANO_6M]
SERIE <- x_a[, .(amazonia = 100 * sum(h6) / sum(area_ha), am = 100 * sum(h6[uf == "AM"]) / sum(area_ha[uf == "AM"]),
                 resto = 100 * sum(h6[uf != "AM"]) / sum(area_ha[uf != "AM"])), by = .(rot = as.character(ano))][order(rot)]
SERIE_UF <- x_a[, .(pct = 100 * sum(h6) / sum(area_ha), peq = .N < 50 | sum(area_ha) < 1000), by = .(uf, rot = as.character(ano))]
para(abs(ATUAL$amazonia - an_P[mes == M6, federal_m6_pct_12m]) < 1e-6, "site: manchete não bate com o script 26")
DET12 <- an_A[no_periodo(mes, janela(MDET)), sum(area_ha)]; DET12_ANT <- an_A[no_periodo(mes, janela(MDET, 1)), sum(area_ha)]
JA12 <- an_P[mes == MJA, ha_ja_pct_12m]
mp <- function(m) sub(" ", " de ", mes_pt(d1(m)))
ab <- function(m) paste0(c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez")[as.integer(substr(m, 6, 7))], "/", substr(m, 1, 4))
# Revisão da manchete: mesma conta, mesmo período, com a base da edição anterior (rodar o script 26 na base anterior e atualizar a cada edição).
REV <- fread("R/revisoes.csv", encoding = "UTF-8")[periodo_ate == M6]
para(nrow(REV) == 1, "site: falta em R/revisoes.csv a conta da manchete com a base anterior")
