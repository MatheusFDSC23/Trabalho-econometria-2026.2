# =====================================================================
# 4_q4_8_rodada_brutal2.R
# Objetivo: testes pedidos na revisao /brutal-reviewer rodada 2
#           (quality_reports/03_brutal_artigo.md) e traducao das tabelas.
#   A2  fluxo da amostra recontado a partir dos dados
#   A3  placebo do ICMS: teste F conjunto dos coeficientes de alinhamento
#   A7  TVE por ano (media e fracao de zeros); convenios correntes x capital
#   A12 efeito fixo de partido do prefeito x ano
#   A18 tabelas do fixest em portugues e com virgula decimal
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds, tmp/q4_painel_completo.rds, input/q4/finbra_contas.csv
# Outputs:  output/q4_tab_brutal2.tex, output/q4_tab_ano.tex, output/q4_numeros.txt
#           e todas as tabelas .tex do fixest traduzidas
# =====================================================================

base   <- readRDS(file.path(TMPDIR, "q4_painel.rds"))
painel <- readRDS(file.path(TMPDIR, "q4_painel_completo.rds"))
CLUF <- ~ sigla_uf

# ---------------------------------------------------------------------
# A2: fluxo da amostra
# ---------------------------------------------------------------------
ids_pop   <- unique(as.character(readr::read_csv(file.path(INPDIR, "q4", "ibge_populacao.csv"),
                                                   show_col_types = FALSE)$id_municipio))
pop_total <- length(ids_pop) * length(2013:2024)               # painel bruto: municipio x ano
sem_partido <- pop_total - nrow(painel)                       # sem partido do prefeito (inclui DF e Noronha)
nao_decl    <- sum(painel$declarou == 0)
negativos   <- nrow(painel) - nao_decl - nrow(base)
registra("Brutal2 A2 fluxo: painel bruto = ", pop_total, "; sem partido do prefeito (inclui DF e ",
         "Fernando de Noronha) = ", sem_partido, "; restam ", nrow(painel), "; nao declararam = ",
         nao_decl, "; negativos = ", negativos, "; amostra final = ", nrow(base))
registra("Brutal2 A2: municipios sem prefeito em nenhum ano: ",
         paste(setdiff(ids_pop, unique(painel$id_municipio)), collapse = ", "))

# ---------------------------------------------------------------------
# A7: media e fracao de zeros por ano (quebras de ementario em 2018 e 2022?)
# ---------------------------------------------------------------------
por_ano <- base |>
  group_by(ano) |>
  summarise(`TVE pc média (R$)` = mean(tve_pc), `Fração com zero` = mean(tve_pc == 0),
            `Fração alinhada` = mean(alinhado), `Municípios` = n(), .groups = "drop") |>
  mutate(ano = as.character(ano)) |> rename(Ano = ano)
escreve_tabela_tex(por_ano, file.path(OUTDIR, "q4_tab_ano.tex"))

# A7: convenios correntes (1.x) x de capital (2.x)
fin_tipo <- readr::read_csv(file.path(INPDIR, "q4", "finbra_contas.csv"), show_col_types = FALSE,
                            col_types = readr::cols(id_municipio = "c", .default = "?")) |>
  inner_join(CONTAS_Q4 |> filter(tipo == "conv") |> select(ano_ini, ano_fim, portaria),
             by = "portaria", relationship = "many-to-many") |>
  filter(ano >= ano_ini, ano <= ano_fim) |>
  mutate(cat = if_else(substr(portaria, 1, 1) == "2", "capital", "corrente")) |>
  group_by(id_municipio, ano, cat) |>
  summarise(v = sum(valor, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = cat, values_from = v, values_fill = 0)

base <- base |>
  left_join(fin_tipo, by = c("id_municipio", "ano")) |>
  mutate(across(any_of(c("corrente", "capital")), ~ coalesce(.x, 0)),
         ln_corr = log1p(pmax(corrente, 0) * defl / populacao),
         ln_cap  = log1p(pmax(capital, 0)  * defl / populacao))

registra("Brutal2 A7: fracao de zeros por ano: ",
         paste(por_ano$Ano, round(por_ano$`Fração com zero`, 3), sep = "=", collapse = "; "))
registra("Brutal2 A7: media TVE pc por ano: ",
         paste(por_ano$Ano, round(por_ano$`TVE pc média (R$)`, 1), sep = "=", collapse = "; "))
registra("Brutal2 A7: fracao do valor em capital = ",
         round(sum(base$capital, na.rm = TRUE) / sum(base$capital + base$corrente, na.rm = TRUE), 3))

# ---------------------------------------------------------------------
# Modelos (cluster por estado)
# ---------------------------------------------------------------------
c1 <- feols(ln_corr ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, cluster = CLUF)                                          # A7 corrente
c2 <- feols(ln_cap ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, cluster = CLUF)                                          # A7 capital
c3 <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano + partido_pref^ano,
            data = base, cluster = CLUF)                                          # A12
c4 <- feols(ln_icms ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, cluster = CLUF)                                          # A3 sem interacoes
c5 <- feols(ln_icms ~ alinhado + alinhado:ele_mun + alinhado:ele_est + ln_pop + alinhado_pres |
              id_municipio + uf_ano, data = base, cluster = CLUF)                 # A3 com interacoes

setFixest_dict(c(getFixest_dict(), ln_corr = "ln(1 + conv. correntes pc)",
                 ln_cap = "ln(1 + conv. de capital pc)", "partido_pref^ano" = "Partido do prefeito $\\times$ ano"))

etable(c1, c2, c3, c4, c5,
       headers = c("Correntes", "Capital", "EF partido x ano", "ICMS", "ICMS"),
       fitstat = ~ n + wr2 + my, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_brutal2.tex"), replace = TRUE)

b <- function(m, v = "alinhado") sprintf("%.4f (EP %.4f; p = %.3g)", coef(m)[v], se(m)[v], pvalue(m)[v])
registra("Brutal2 A7 correntes: b1 = ", b(c1), "; capital: b1 = ", b(c2))
registra("Brutal2 A12 EF partido do prefeito x ano: b1 = ", b(c3), "; N = ", nobs(c3))
registra("Brutal2 A3 ICMS sem interacoes (cluster UF): b1 = ", b(c4))
F_icms <- wald(c5, keep = "^alinhado($|:)", print = FALSE)
registra("Brutal2 A3 ICMS com interacoes (cluster UF): b1 = ", b(c5), "; mun = ", b(c5, "alinhado:ele_mun"),
         "; est = ", b(c5, "alinhado:ele_est"), "; F conjunto (3 coef.) = ", round(F_icms$stat, 3),
         " (gl ", F_icms$df1, ", ", F_icms$df2, "); p = ", signif(F_icms$p, 3))

# ---------------------------------------------------------------------
# A18: traduz todas as tabelas do fixest
# ---------------------------------------------------------------------
for (f in c("q4_tab_principal", "q4_tab_extensiva", "q4_tab_robustez", "q4_tab_respostas",
            "q4_tab_brutal1", "q4_tab_fd", "q4_tab_brutal2")) {
  traduz_tex(file.path(OUTDIR, paste0(f, ".tex")))
}
registra("Brutal2 A18: tabelas traduzidas para portugues")
