# =====================================================================
# 4_q4_7_rodada_brutal1.R
# Objetivo: testes pedidos na revisao /brutal-reviewer rodada 1
#           (quality_reports/02_brutal_estrategia.md), criticas E1 a E9.
#   E1  so a variacao da troca de governador (EF municipio x mandato do prefeito)
#       + dinamica (alinhamento em t-1 e t+1)
#   E2  modelo SEM interacoes como principal
#   E3  efeito em reais (nivel winsorizado) no modelo principal
#   E4  dummy "os tres partidos coincidem"
#   E5  cluster por estado (26 grupos) e F das interacoes nesse nivel
#   E6  primeiras diferencas: entrada x saida do alinhamento
#   E7  sem controles
#   E8  ponderado pela populacao
#   E9  tabela de trocas de alinhamento por tipo e direcao
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds
# Outputs:  output/q4_tab_brutal1.tex, output/q4_tab_trocas.tex,
#           output/q4_tab_fd.tex, output/q4_numeros.txt
# =====================================================================

base <- readRDS(file.path(TMPDIR, "q4_painel.rds")) |>
  group_by(id_municipio) |>
  arrange(ano, .by_group = TRUE) |>
  mutate(
    alinhado_lag  = if_else(lag(ano) == ano - 1, lag(alinhado), NA_integer_),
    mandato       = case_when(ano <= 2016 ~ 1L, ano <= 2020 ~ 2L, TRUE ~ 3L),
    # tipo de troca de alinhamento no ano t (em relacao a t-1)
    troca = !is.na(alinhado_lag) & alinhado != alinhado_lag,
    tipo_troca = case_when(
      !troca                         ~ "sem troca",
      ano %in% c(2017, 2021)         ~ "troca de prefeito",
      ano %in% c(2015, 2019, 2023)   ~ "troca de governador",
      TRUE                           ~ "outra (suplementar ou fusão de partidos)"
    ),
    direcao = case_when(troca & alinhado == 1 ~ "entrou", troca & alinhado == 0 ~ "saiu",
                        TRUE ~ NA_character_),
    # primeiras diferencas (so anos consecutivos)
    consec    = !is.na(lag(ano)) & lag(ano) == ano - 1,
    d_ln_tve  = if_else(consec, ln_tve - lag(ln_tve), NA_real_),
    d_ln_pop  = if_else(consec, ln_pop - lag(ln_pop), NA_real_),
    d_pres    = if_else(consec, alinhado_pres - lag(alinhado_pres), NA_real_),
    entrou    = as.integer(troca & alinhado == 1),
    saiu      = as.integer(troca & alinhado == 0)
  ) |>
  ungroup()

p99  <- quantile(base$tve_pc, 0.99, na.rm = TRUE)
base <- base |> mutate(tve_w = pmin(tve_pc, p99))

CLUF <- ~ sigla_uf   # E5: cluster por estado (fixest usa t com G-1 = 25 g.l.)

# ---------------------------------------------------------------------
# E9: quem identifica beta1? (2013 nao tem t-1 no painel)
# ---------------------------------------------------------------------
trocas <- base |>
  filter(troca) |>
  count(tipo_troca, direcao, name = "municipio_ano") |>
  tidyr::pivot_wider(names_from = direcao, values_from = municipio_ano, values_fill = 0) |>
  mutate(total = entrou + saiu)

mun_trocam  <- base |> group_by(id_municipio) |> summarise(t = any(troca)) |> summarise(sum(t)) |> pull()
mun_gov     <- base |> group_by(id_municipio) |> summarise(t = any(tipo_troca == "troca de governador")) |> summarise(sum(t)) |> pull()
ufs_variam  <- base |> group_by(sigla_uf, ano) |> summarise(v = n_distinct(alinhado) > 1, .groups = "drop") |>
  group_by(sigla_uf) |> summarise(v = any(v)) |> summarise(sum(v)) |> pull()
uf_ano_sem  <- base |> group_by(uf_ano) |> summarise(v = n_distinct(alinhado) == 1) |> summarise(sum(v)) |> pull()

tab_trocas <- trocas |>
  rename(`Tipo de troca` = tipo_troca, `Entrou no alinhamento` = entrou,
         `Saiu do alinhamento` = saiu, Total = total) |>
  arrange(desc(Total))
escreve_tabela_tex(tab_trocas, file.path(OUTDIR, "q4_tab_trocas.tex"), digitos = 0)

registra("Brutal1 E9: municipios que trocam de alinhamento ao menos uma vez = ", mun_trocam,
         " de ", n_distinct(base$id_municipio), "; com troca de governador = ", mun_gov,
         "; UFs com variacao dentro do estado-ano = ", ufs_variam,
         "; estado-anos sem variacao (nao contribuem) = ", uf_ano_sem, " de ", n_distinct(base$uf_ano))
registra("Brutal1 E9: trocas por tipo: ",
         paste(trocas$tipo_troca, "= entrou", trocas$entrou, "/ saiu", trocas$saiu, collapse = "; "))

# ---------------------------------------------------------------------
# Modelos (todos com cluster por estado)
# ---------------------------------------------------------------------
k1 <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, cluster = CLUF)                                        # E2: principal
k2 <- feols(ln_tve ~ alinhado + alinhado:ele_mun + alinhado:ele_est + ln_pop + alinhado_pres |
              id_municipio + uf_ano, data = base, cluster = CLUF)                # E2: extensao
k3 <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio^mandato + uf_ano,
            data = base, cluster = CLUF)                                        # E1: so troca de governador
k4 <- feols(ln_tve ~ alinhado_lag + alinhado + alinhado_lead + ln_pop + alinhado_pres |
              id_municipio + uf_ano, data = base, cluster = CLUF)                # E1: dinamica
k5 <- feols(ln_tve ~ alinhado + alinhado:alinhado_pres + ln_pop + alinhado_pres |
              id_municipio + uf_ano, data = base, cluster = CLUF)                # E4
k6 <- feols(ln_tve ~ alinhado | id_municipio + uf_ano, data = base, cluster = CLUF)  # E7
k7 <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, weights = ~ populacao, cluster = CLUF)                  # E8
k8 <- feols(tve_w ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, cluster = CLUF)                                        # E3: em reais

setFixest_dict(c(getFixest_dict(),
  alinhado_lag = "Alinhado em $t-1$", "alinhado:alinhado_pres" = "Alinhado $\\times$ alinhado ao presidente",
  "id_municipio^mandato" = "Município $\\times$ mandato", tve_w = "TVE pc (R\\$, p99)"))

etable(k1, k2, k3, k4, k5, k6, k7, k8,
       headers = c("Principal", "Interações", "Só troca gov.", "Dinâmica",
                   "Três coincidem", "Sem controles", "Ponderado", "Em R\\$"),
       fitstat = ~ n + wr2 + my, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_brutal1.tex"), replace = TRUE)

b <- function(m, v = "alinhado") sprintf("%.4f (EP %.4f; p = %.3g)", coef(m)[v], se(m)[v], pvalue(m)[v])
registra("Brutal1 k1 PRINCIPAL (sem interacoes, cluster UF): b1 = ", b(k1), "; N = ", nobs(k1))
F_uf <- wald(k2, keep = "^alinhado:ele_", print = FALSE)
registra("Brutal1 k2 interacoes (cluster UF): b1 = ", b(k2), "; mun = ", b(k2, "alinhado:ele_mun"),
         "; est = ", b(k2, "alinhado:ele_est"), "; F = ", round(F_uf$stat, 3), " (gl ", F_uf$df1,
         ", ", F_uf$df2, "); p = ", signif(F_uf$p, 3))
registra("Brutal1 k3 E1 so troca de governador (EF municipio x mandato): b1 = ", b(k3), "; N = ", nobs(k3))
registra("Brutal1 k4 E1 dinamica: lag = ", b(k4, "alinhado_lag"), "; atual = ", b(k4),
         "; lead = ", b(k4, "alinhado_lead"))
registra("Brutal1 k5 E4: b1 = ", b(k5), "; interacao com pres = ", b(k5, "alinhado:alinhado_pres"))
registra("Brutal1 k6 E7 sem controles: b1 = ", b(k6))
registra("Brutal1 k7 E8 ponderado por populacao: b1 = ", b(k7))
registra("Brutal1 k8 E3 em reais (p99): b1 = ", b(k8), "; media = ", round(mean(base$tve_w), 2))
registra("Brutal1: media de ln(1+TVE pc) = ", round(mean(base$ln_tve), 3))

# ---------------------------------------------------------------------
# E6: primeiras diferencas, entrada x saida
#   Se o efeito e simetrico, b(entrou) = -b(saiu), ou seja, b(entrou) + b(saiu) = 0
# ---------------------------------------------------------------------
fd <- feols(d_ln_tve ~ entrou + saiu + d_ln_pop + d_pres | uf_ano,
            data = filter(base, consec), cluster = CLUF)
sim <- lincom(fd, c(entrou = 1, saiu = 1))

setFixest_dict(c(getFixest_dict(), entrou = "Entrou no alinhamento", saiu = "Saiu do alinhamento",
                 d_ln_tve = "$\\Delta$ ln(1 + TVE pc)", d_ln_pop = "$\\Delta$ ln(população)",
                 d_pres = "$\\Delta$ alinhado ao presidente"))
etable(fd, fitstat = ~ n + wr2, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_fd.tex"), replace = TRUE)

registra("Brutal1 E6 (primeiras diferencas, cluster UF): entrou = ", b(fd, "entrou"),
         "; saiu = ", b(fd, "saiu"), "; teste de simetria entrou + saiu = 0: soma = ",
         round(sim$estimativa, 4), " (EP ", round(sim$ep, 4), "; p = ", signif(sim$p, 3), ")")
