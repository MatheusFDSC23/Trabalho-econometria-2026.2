# =====================================================================
# 4_q4_2_monta_painel.R
# Objetivo: montar o painel municipio x ano (2013-2024) com alinhamento
#           partidario prefeito-governador e transferencias voluntarias
#           estaduais (convenios) per capita.
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   input/q4/*.csv (gerados por 4_q4_1_baixa_dados.R)
# Outputs:  tmp/q4_painel.rds, output/q4_log_montagem.txt
# =====================================================================

Q4IN <- file.path(INPDIR, "q4")
LOG  <- file.path(OUTDIR, "q4_log_montagem.txt")
cat("Log de montagem da base da Q4 --", format(Sys.time()), "\n\n", file = LOG)
loga <- function(...) { msg <- paste0(...); message(msg); cat(msg, "\n", file = LOG, append = TRUE) }

le <- function(arq) {
  d <- readr::read_csv(file.path(Q4IN, arq), show_col_types = FALSE, guess_max = 1e5)
  if ("id_municipio" %in% names(d)) d$id_municipio <- as.character(d$id_municipio)
  d
}

ANOS <- 2013:2024

# ---------------------------------------------------------------------
# 1. Governadores: partido em exercicio por UF e ano
#    eleicao 2010 -> 2011-2014; 2014 -> 2015-2018; 2018 -> 2019-2022; 2022 -> 2023-2026
# ---------------------------------------------------------------------
gov_raw <- le("tse_governadores.csv")

gov <- gov_raw |>
  filter(str_detect(str_to_lower(tipo_eleicao), "ordin")) |>
  group_by(sigla_uf, ano) |>
  slice_max(turno, n = 1, with_ties = FALSE) |>          # eleito no turno decisivo
  ungroup() |>
  select(sigla_uf, ano_eleicao = ano, partido_gov_raw = sigla_partido)

loga("Governadores eleitos (UF x eleicao): ", nrow(gov), " (esperado: 27 x 4 = 108)")

gov_ano <- gov |>
  tidyr::crossing(k = 1:4) |>
  mutate(ano = ano_eleicao + k) |>
  filter(ano %in% ANOS) |>
  select(sigla_uf, ano, partido_gov_raw)

# ---------------------------------------------------------------------
# 2. Prefeitos: partido em exercicio por municipio e ano
#    eleicao 2012 -> 2013-2016; 2016 -> 2017-2020; 2020 -> 2021-2024
#    Eleicoes suplementares: o novo prefeito assume a partir do ano seguinte
#    a eleicao (aproximacao) ate o fim do mandato; municipio fica marcado.
# ---------------------------------------------------------------------
pref_raw <- le("tse_prefeitos.csv") |> filter(!is.na(id_municipio))

pref_ord <- pref_raw |>
  filter(ano %in% c(2012, 2016, 2020), str_detect(str_to_lower(tipo_eleicao), "ordin")) |>
  group_by(id_municipio, ano) |>
  slice_max(turno, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(id_municipio, ano_eleicao = ano, partido_pref_raw = sigla_partido)

loga("Prefeitos eleitos em eleicoes ordinarias (municipio x eleicao): ", nrow(pref_ord),
     " (esperado: cerca de 5.568 x 3)")

pref_ano <- pref_ord |>
  tidyr::crossing(k = 1:4) |>
  mutate(ano = ano_eleicao + k) |>
  filter(ano %in% ANOS) |>
  select(id_municipio, ano, partido_pref_raw)

# Suplementares
supl <- pref_raw |>
  filter(str_detect(str_to_lower(tipo_eleicao), "suplem")) |>
  mutate(ano_eleicao = as.integer(ano)) |>
  group_by(id_municipio, ano_eleicao) |>
  slice_max(turno, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(fim_mandato = case_when(ano_eleicao <= 2016 ~ 2016,
                                 ano_eleicao <= 2020 ~ 2020,
                                 TRUE ~ 2024)) |>
  select(id_municipio, ano_eleicao, fim_mandato, partido_supl = sigla_partido)

loga("Eleicoes suplementares de prefeito 2013-2024: ", nrow(supl),
     " em ", n_distinct(supl$id_municipio), " municipios")

if (nrow(supl) > 0) {
  supl_ano <- supl |>
    rowwise() |>
    mutate(ano = list(seq(ano_eleicao + 1, fim_mandato))) |>
    ungroup() |>
    tidyr::unnest(ano) |>
    filter(ano <= fim_mandato) |>
    group_by(id_municipio, ano) |>
    slice_max(ano_eleicao, n = 1, with_ties = FALSE) |>   # a mais recente vale
    ungroup() |>
    select(id_municipio, ano, partido_supl)

  pref_ano <- pref_ano |>
    left_join(supl_ano, by = c("id_municipio", "ano")) |>
    mutate(partido_pref_raw = coalesce(partido_supl, partido_pref_raw)) |>
    select(-partido_supl)
}
mun_supl <- unique(supl$id_municipio)

# ---------------------------------------------------------------------
# 3. FINBRA: convenios estaduais, ICMS (placebo), receitas correntes
# ---------------------------------------------------------------------
fin_raw <- le("finbra_contas.csv")

fin <- fin_raw |>
  inner_join(CONTAS_Q4 |> select(tipo, ano_ini, ano_fim, portaria),
             by = "portaria", relationship = "many-to-many") |>
  filter(ano >= ano_ini, ano <= ano_fim) |>                # codigo valido naquele ano
  group_by(id_municipio, ano, tipo) |>
  summarise(valor = sum(valor, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = tipo, values_from = valor)

declarantes <- le("finbra_declarantes.csv") |> distinct(id_municipio, ano) |> mutate(declarou = 1L)

loga("Municipio-ano que declararam ao FINBRA: ", nrow(declarantes))

# ---------------------------------------------------------------------
# 4. IBGE: populacao (interpola anos faltantes) e PIB
# ---------------------------------------------------------------------
pop <- le("ibge_populacao.csv") |>
  select(id_municipio, sigla_uf, ano, populacao) |>
  tidyr::complete(tidyr::nesting(id_municipio, sigla_uf), ano = 2012:2024) |>
  group_by(id_municipio) |>
  arrange(ano, .by_group = TRUE) |>
  mutate(pop_interpolada = is.na(populacao),
         populacao = approx(ano, populacao, xout = ano, rule = 2)$y) |>
  ungroup()

loga("Municipio-ano com populacao interpolada: ", sum(pop$pop_interpolada & pop$ano %in% ANOS))

pib <- le("ibge_pib.csv") |> select(id_municipio, ano, pib)

# ---------------------------------------------------------------------
# 5. Painel
# ---------------------------------------------------------------------
painel <- pop |>
  filter(ano %in% ANOS) |>
  left_join(gov_ano,  by = c("sigla_uf", "ano")) |>
  left_join(pref_ano, by = c("id_municipio", "ano")) |>
  left_join(PRESIDENTE, by = "ano") |>
  left_join(declarantes, by = c("id_municipio", "ano")) |>
  left_join(fin, by = c("id_municipio", "ano")) |>
  left_join(pib |> mutate(ano = ano + 1) |> rename(pib_lag = pib), by = c("id_municipio", "ano")) |>
  left_join(pop |> select(id_municipio, ano, populacao) |> mutate(ano = ano + 1) |>
              rename(pop_lag = populacao), by = c("id_municipio", "ano"))

loga("\nPainel bruto (municipio x ano, 2013-2024): ", nrow(painel), " linhas, ",
     n_distinct(painel$id_municipio), " municipios")

painel <- painel |>
  mutate(
    # partidos harmonizados
    partido_pref   = harmoniza_partido(partido_pref_raw, ano),
    partido_gov    = harmoniza_partido(partido_gov_raw,  ano),
    alinhado       = as.integer(partido_pref == partido_gov),
    alinhado_bruto = as.integer(limpa_sigla(partido_pref_raw) == limpa_sigla(partido_gov_raw)),
    alinhado_pres  = as.integer(!is.na(partido_pres) & partido_pref == partido_pres),
    # quem nao declarou fica NA; quem declarou e nao tem a conta recebeu 0
    declarou = coalesce(declarou, 0L),
    across(c(conv, icms, rcor), ~ if_else(declarou == 1L, coalesce(.x, 0), NA_real_)),
    # valores reais (R$ de dez/2024) per capita
    defl      = deflator_2024(ano),
    tve_pc    = conv * defl / populacao,
    icms_pc   = icms * defl / populacao,
    # valores negativos sao estornos contabeis: ficam NA (saem da amostra)
    tve_negativo = !is.na(tve_pc) & tve_pc < 0,
    tve_pc    = if_else(tve_negativo, NA_real_, tve_pc),
    icms_pc   = if_else(!is.na(icms_pc) & icms_pc < 0, NA_real_, icms_pc),
    ln_tve    = log1p(tve_pc),
    asinh_tve = asinh(tve_pc),
    ln_icms   = log1p(icms_pc),
    recebeu   = as.integer(tve_pc > 0),
    ln_pop    = log(populacao),
    # PIB per capita defasado em log: unidade e deflator variam so por ano,
    # entao sao absorvidos pelo EF estado x ano
    ln_pib_pc = log(pib_lag / pop_lag),
    # calendario eleitoral
    ele_mun = as.integer(ano %in% c(2016, 2020, 2024)),
    ele_est = as.integer(ano %in% c(2014, 2018, 2022)),
    uf_ano  = paste(sigla_uf, ano, sep = "_"),
    teve_suplementar = as.integer(id_municipio %in% mun_supl)
  ) |>
  group_by(id_municipio) |>
  arrange(ano, .by_group = TRUE) |>
  mutate(alinhado_lead = lead(alinhado)) |>
  ungroup()

# Perdas, passo a passo (vao para o texto da secao de dados)
loga("Sem partido do governador: ", sum(is.na(painel$partido_gov)))
loga("Sem partido do prefeito:   ", sum(is.na(painel$partido_pref)))
loga("Nao declararam ao FINBRA:  ", sum(painel$declarou == 0))
loga("Convenio negativo (estorno), excluidos: ", sum(painel$tve_negativo))

base <- painel |>
  filter(!is.na(alinhado), declarou == 1L, !is.na(tve_pc), is.finite(ln_pop))

loga("\nAmostra final: ", nrow(base), " municipio-ano, ", n_distinct(base$id_municipio),
     " municipios, ", n_distinct(base$sigla_uf), " UFs")
loga("Fracao alinhada: ", round(mean(base$alinhado), 3))
loga("Fracao que recebeu algum convenio: ", round(mean(base$recebeu), 3))
loga("Alinhamento: harmonizado x bruto discordam em ",
     sum(base$alinhado != base$alinhado_bruto, na.rm = TRUE), " municipio-ano")

# Checagem de chave unica (todo merge merece uma conferencia)
dup <- base |> count(id_municipio, ano) |> filter(n > 1)
if (nrow(dup) > 0) stop("Chave municipio-ano duplicada: ", nrow(dup), " casos")

saveRDS(base, file.path(TMPDIR, "q4_painel.rds"))
# Painel antes de filtrar quem declarou (para o teste de selecao da amostra)
saveRDS(painel |> filter(!is.na(alinhado)), file.path(TMPDIR, "q4_painel_completo.rds"))
loga("\nSalvo em tmp/q4_painel.rds")
