# =====================================================================
# .funcoes_q4.R -- funcoes reutilizaveis da Questao 4
# Autores: grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs: nenhum | Outputs: nenhum (so define funcoes e constantes)
# =====================================================================

# ---------------------------------------------------------------------
# 1. Contas do FINBRA/SICONFI (DCA Anexo I-C), por periodo do ementario.
#    Conferidas no crosswalk da Base dos Dados
#    (pipelines/models/br_me_siconfi/code/crosswalk/receitas_orcamentarias.xlsx).
#    Convenios = corrente (1.x) + capital (2.x).
# ---------------------------------------------------------------------
CONTAS_Q4 <- tribble(
  ~tipo,  ~ano_ini, ~ano_fim, ~portaria,            ~descricao,
  "conv",  2013,     2017,    "1.7.6.2.00.00.00",   "Conv. dos Estados - corrente",
  "conv",  2013,     2017,    "2.4.7.2.00.00.00",   "Conv. dos Estados - capital",
  "conv",  2018,     2021,    "1.7.2.8.10.0.0",     "Conv. dos Estados - corrente",
  "conv",  2018,     2021,    "2.4.2.8.10.0.0",     "Conv. dos Estados - capital",
  "conv",  2022,     2024,    "1.7.2.4.00.0.0",     "Conv. dos Estados - corrente",
  "conv",  2022,     2024,    "2.4.2.2.00.0.0",     "Conv. dos Estados - capital",
  "icms",  2013,     2017,    "1.7.2.2.01.01.00",   "Cota-parte do ICMS",
  "icms",  2018,     2021,    "1.7.2.8.01.1.0",     "Cota-parte do ICMS",
  "icms",  2022,     2024,    "1.7.2.1.50.0.0",     "Cota-parte do ICMS",
  "rcor",  2013,     2017,    "1.0.0.0.00.00.00",   "Receitas correntes",
  "rcor",  2018,     2024,    "1.0.0.0.00.0.0",     "Receitas correntes"
)

# ---------------------------------------------------------------------
# 2. Deflator: IPCA acumulado no ano (dez/dez, %), IBGE (valores oficiais divulgados).
#    Valores levados a precos de dez/2024.
# ---------------------------------------------------------------------
IPCA_ANUAL <- c(`2013` = 5.91, `2014` = 6.41, `2015` = 10.67, `2016` = 6.29,
                `2017` = 2.95, `2018` = 3.75, `2019` = 4.31, `2020` = 4.52,
                `2021` = 10.06, `2022` = 5.79, `2023` = 4.62, `2024` = 4.83)

deflator_2024 <- function(ano) {
  # Fator que leva um fluxo do ano 'ano' (aprox. meio do ano) a R$ de dez/2024:
  # inflacao dos anos seguintes inteira + metade da inflacao do proprio ano.
  sapply(ano, function(a) {
    depois <- IPCA_ANUAL[as.numeric(names(IPCA_ANUAL)) > a]
    prod(1 + depois / 100) * sqrt(1 + IPCA_ANUAL[as.character(a)] / 100)
  }) |> unname()
}

# ---------------------------------------------------------------------
# 3. Partidos: renomeacoes (sempre) e fusoes (a partir do ano da fusao).
#    Renomeacao = mesmo partido com outro nome -> uniformiza em todo o periodo.
#    Fusao = partidos diferentes que viram um so -> so conta a partir do ano.
# ---------------------------------------------------------------------
limpa_sigla <- function(x) {
  x |> toupper() |> iconv(to = "ASCII//TRANSLIT") |> str_replace_all("[^A-Z0-9]", "")
}

RENOMEIA <- c(PMDB = "MDB", PR = "PL", PRB = "REPUBLICANOS", PPS = "CIDADANIA",
              PTN = "PODE", PODEMOS = "PODE", PEN = "PATRIOTA", PSDC = "DC",
              PTDOB = "AVANTE", PROGRESSISTAS = "PP", PPB = "PP", SD = "SOLIDARIEDADE",
              UNIAOBRASIL = "UNIAO", PCDOB = "PCDOB")

FUSOES <- tribble(
  ~de,        ~para,           ~desde,
  "PHS",      "PODE",          2019,
  "PPL",      "PCDOB",         2019,
  "PRP",      "PATRIOTA",      2019,
  "DEM",      "UNIAO",         2022,
  "PSL",      "UNIAO",         2022,
  "PROS",     "SOLIDARIEDADE", 2023,
  "PSC",      "PODE",          2023,
  "PTB",      "PRD",           2024,
  "PATRIOTA", "PRD",           2024
)

harmoniza_partido <- function(sigla, ano, fusoes = TRUE) {
  s <- limpa_sigla(sigla)
  s <- ifelse(s %in% names(RENOMEIA), RENOMEIA[s], s)
  if (fusoes) {
    for (i in seq_len(nrow(FUSOES))) {
      trocar <- !is.na(s) & s == FUSOES$de[i] & ano >= FUSOES$desde[i]
      s[trocar] <- FUSOES$para[i]
    }
  }
  unname(s)
}

# Partido do presidente em exercicio na maior parte de cada ano
PRESIDENTE <- tibble(
  ano = 2013:2024,
  partido_pres = c("PT", "PT", "PT", "MDB", "MDB", "MDB",
                   "PSL", NA, NA, "PL", "PT", "PT")   # Bolsonaro sem partido nov/2019-nov/2021
)

# ---------------------------------------------------------------------
# 4. Tabela LaTeX simples (booktabs), so o tabular: o \begin{table} fica no q4.tex
# ---------------------------------------------------------------------
escreve_tabela_tex <- function(df, arquivo, alinhamento = NULL, digitos = 2) {
  fmt <- function(x) {
    inteiro <- !is.na(x) & abs(x) >= 10 & x == round(x)
    out <- formatC(x, format = "f", digits = digitos, big.mark = ".", decimal.mark = ",")
    out[inteiro] <- formatC(x[inteiro], format = "d", big.mark = ".", decimal.mark = ",")
    out[is.na(x)] <- ""
    out
  }
  df <- df |> mutate(across(where(is.numeric), fmt))
  if (is.null(alinhamento)) alinhamento <- paste0("l", strrep("r", ncol(df) - 1))
  esc <- function(x) gsub("([%&_#$])", "\\\\\\1", x)
  linhas <- c(
    sprintf("\\begin{tabular}{%s}", alinhamento), "\\toprule",
    paste(esc(names(df)), collapse = " & ") |> paste("\\\\"), "\\midrule",
    apply(df, 1, function(r) paste(esc(r), collapse = " & ") |> paste("\\\\")),
    "\\bottomrule", "\\end{tabular}"
  )
  writeLines(linhas, arquivo)
  invisible(arquivo)
}

# Combinacao linear de coeficientes (ex.: beta1 + beta2) com o vcov do modelo
lincom <- function(modelo, pesos) {
  b <- coef(modelo); V <- vcov(modelo)
  w <- setNames(rep(0, length(b)), names(b)); w[names(pesos)] <- pesos
  est <- sum(w * b); ep <- sqrt(as.numeric(t(w) %*% V %*% w))
  gl <- fixest::degrees_freedom(modelo, "t")
  tibble(estimativa = est, ep = ep, t = est / ep, p = 2 * pt(-abs(est / ep), gl))
}

# Registro de numeros para o texto do artigo
registra <- function(..., arquivo = file.path(OUTDIR, "q4_numeros.txt")) {
  cat(paste0(format(Sys.time(), "%H:%M"), " | ", ...), "\n", file = arquivo, append = TRUE)
}

# ---------------------------------------------------------------------
# 5. Nomes das variaveis nas tabelas (fixest::etable)
# ---------------------------------------------------------------------
DICT <- c(
  alinhado = "Alinhado ao governador",
  "alinhado:ele_mun" = "Alinhado $\\times$ ano de eleição municipal",
  "alinhado:ele_est" = "Alinhado $\\times$ ano de eleição estadual",
  ln_pop = "ln(população)", alinhado_pres = "Alinhado ao presidente",
  ln_pib_pc = "ln(PIB per capita), $t-1$", alinhado_lead = "Alinhado em $t+1$",
  ln_tve = "ln(1 + TVE pc)", "log(tve_pc)" = "ln(TVE pc)", recebeu = "Recebeu convênio (0/1)",
  ln_icms = "ln(1 + ICMS pc)", tve_w = "TVE pc (R\\$, p99)", asinh_tve = "asinh(TVE pc)",
  alinhado_bruto = "Alinhado ao governador",
  "alinhado_bruto:ele_mun" = "Alinhado $\\times$ ano de eleição municipal",
  "alinhado_bruto:ele_est" = "Alinhado $\\times$ ano de eleição estadual", id_municipio = "Município", uf_ano = "Estado $\\times$ ano",
  sigla_uf = "Estado", partido_pref = "Partido do prefeito", ano = "Ano"
)
setFixest_dict(DICT)

# ---------------------------------------------------------------------
# 6. Traduz as tabelas do fixest::etable para portugues e virgula decimal
#    (revisao /brutal-reviewer rodada 2, critica A18)
# ---------------------------------------------------------------------
traduz_tex <- function(arquivo) {
  if (!file.exists(arquivo)) return(invisible(NULL))
  x <- readLines(arquivo, encoding = "UTF-8")
  trad <- c(
    "Dependent Variables:" = "Variável dependente:", "Dependent Variable:" = "Variável dependente:",
    "Model:" = "Modelo:", "Variables" = "Variáveis", "Fixed-effects" = "Efeitos fixos",
    "Fit statistics" = "Estatísticas", "Observations" = "Observações",
    "Within R$^2$" = "R$^2$ within", "Dependent variable mean" = "Média da variável dependente",
    "Pseudo R$^2$" = "Pseudo R$^2$", "Clustered" = "Erros clusterizados", "standard-errors in parentheses" =
      "entre parênteses", "Signif. Codes" = "Signif.", "Heteroskedasticity-robust" = "Erros robustos",
    "Two-way" = "Duas vias", "IID" = "Erros usuais", "Yes" = "Sim", "No" = "Não",
    "OLS" = "MQO", "logit" = "Logit"
  )
  for (k in names(trad)) x <- gsub(k, trad[[k]], x, fixed = TRUE)
  # milhar com virgula -> marcador; decimal com ponto -> virgula; marcador -> ponto
  x <- gsub("(\\d),(\\d{3})(?!\\d)", "\\1\u00a7\\2", x, perl = TRUE)
  x <- gsub("(\\d)\\.(\\d)", "\\1,\\2", x, perl = TRUE)
  x <- gsub("\u00a7", ".", x, fixed = TRUE)
  writeLines(x, arquivo, useBytes = TRUE)
  invisible(arquivo)
}
