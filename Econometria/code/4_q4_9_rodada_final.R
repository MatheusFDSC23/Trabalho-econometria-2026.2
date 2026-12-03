# =====================================================================
# 4_q4_9_rodada_final.R
# Objetivo: testes pedidos na rodada final do /brutal-reviewer
#           (quality_reports/04_brutal_pos_correcao.md)
#   N1  lacuna de 2014: quem sai da amostra por ano; selecao em 2014
#   A7  alinhamento x periodo do ementario (2013-17, 2018-21, 2022-24)
#   N2  convenios de capital e correntes EM REAIS
#   N3  so troca de governador, por onda (2015, 2019, 2023) e por direcao
#   N4  sem 2016 e sem 2020-2021 (codificacao do partido do presidente)
#   E5  margens extensiva e intensiva com erros por estado
#   A6  decomposicao em reais: dp * E[Y|Y>0] + p * dE[Y|Y>0]
#   A18 traduz o quadro do sensemakr e a tabela nova
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds, tmp/q4_painel_completo.rds, input/q4/finbra_contas.csv
# Outputs:  output/q4_tab_final.tex, output/q4_numeros.txt
# =====================================================================

base   <- readRDS(file.path(TMPDIR, "q4_painel.rds"))
painel <- readRDS(file.path(TMPDIR, "q4_painel_completo.rds"))
CLUF <- ~ sigla_uf
b <- function(m, v = "alinhado") sprintf("%.4f (EP %.4f; p = %.3g)", coef(m)[v], se(m)[v], pvalue(m)[v])

# ---------------------------------------------------------------------
# N1: quem sai da amostra em cada ano
# ---------------------------------------------------------------------
ids_pop <- unique(as.character(readr::read_csv(file.path(INPDIR, "q4", "ibge_populacao.csv"),
                                               show_col_types = FALSE)$id_municipio))
por_ano <- tibble(ano = 2013:2024) |>
  left_join(painel |> count(ano, name = "com_partido"), by = "ano") |>
  left_join(painel |> group_by(ano) |> summarise(nao_declarou = sum(declarou == 0)), by = "ano") |>
  left_join(base |> count(ano, name = "amostra"), by = "ano") |>
  mutate(sem_partido = length(ids_pop) - com_partido)
registra("Final N1: por ano (sem partido / nao declarou / amostra): ",
         paste(por_ano$ano, paste(por_ano$sem_partido, por_ano$nao_declarou, por_ano$amostra, sep = "/"),
               sep = "=", collapse = "; "))

sel14 <- feols(declarou ~ alinhado + ln_pop + alinhado_pres | sigla_uf,
               data = filter(painel, ano == 2014), cluster = CLUF)
registra("Final N1: selecao so em 2014 (declarou ~ alinhado, EF estado): b = ", b(sel14),
         "; media de declarou em 2014 = ", round(mean(painel$declarou[painel$ano == 2014]), 4))

# ---------------------------------------------------------------------
# A7: alinhamento x periodo do ementario
# ---------------------------------------------------------------------
base <- base |>
  mutate(p1821 = as.integer(ano %in% 2018:2021), p2224 = as.integer(ano >= 2022),
         mandato = case_when(ano <= 2016 ~ 1L, ano <= 2020 ~ 2L, TRUE ~ 3L))

f1 <- feols(ln_tve ~ alinhado + alinhado:p1821 + alinhado:p2224 + ln_pop + alinhado_pres |
              id_municipio + uf_ano, data = base, cluster = CLUF)
W_per <- wald(f1, keep = "^alinhado:p", print = FALSE)
registra("Final A7: alinhado (2013-17) = ", b(f1), "; x 2018-21 = ", b(f1, "alinhado:p1821"),
         "; x 2022-24 = ", b(f1, "alinhado:p2224"), "; F igualdade entre periodos = ",
         round(W_per$stat, 3), " (gl ", W_per$df1, ", ", W_per$df2, "); p = ", signif(W_per$p, 3))

# ---------------------------------------------------------------------
# N4: sem 2016 (troca de presidente) e sem 2020-2021 (presidente sem partido)
# ---------------------------------------------------------------------
f2 <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = filter(base, !ano %in% c(2016, 2020, 2021)), cluster = CLUF)
registra("Final N4: sem 2016 e 2020-21: b = ", b(f2))

# ---------------------------------------------------------------------
# N2: capital e correntes em reais (winsorizados no p99 de cada conta)
# ---------------------------------------------------------------------
fin_tipo <- readr::read_csv(file.path(INPDIR, "q4", "finbra_contas.csv"), show_col_types = FALSE,
                            col_types = readr::cols(id_municipio = "c", .default = "?")) |>
  inner_join(CONTAS_Q4 |> filter(tipo == "conv") |> select(ano_ini, ano_fim, portaria),
             by = "portaria", relationship = "many-to-many") |>
  filter(ano >= ano_ini, ano <= ano_fim) |>
  mutate(cat = if_else(substr(portaria, 1, 1) == "2", "capital", "corrente")) |>
  group_by(id_municipio, ano, cat) |>
  summarise(v = sum(valor, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = cat, values_from = v, values_fill = 0)

w99 <- function(x) pmin(x, quantile(x, 0.99, na.rm = TRUE))
base <- base |>
  left_join(fin_tipo, by = c("id_municipio", "ano")) |>
  mutate(across(any_of(c("corrente", "capital")), ~ coalesce(.x, 0)),
         cap_pc  = pmax(capital, 0)  * defl / populacao,
         corr_pc = pmax(corrente, 0) * defl / populacao,
         cap_w = w99(cap_pc), corr_w = w99(corr_pc), tve_w = w99(tve_pc))

f3 <- feols(cap_w ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CLUF)
f4 <- feols(corr_w ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CLUF)
registra("Final N2: em reais, capital = ", b(f3), " (media ", round(mean(base$cap_w), 2), "); correntes = ",
         b(f4), " (media ", round(mean(base$corr_w), 2), ")")

# ---------------------------------------------------------------------
# N3: so troca de governador, por onda e por direcao
# ---------------------------------------------------------------------
onda <- lapply(1:3, function(k)
  feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
        data = filter(base, mandato == k), cluster = CLUF))
registra("Final N3: por onda (EF municipio dentro do mandato do prefeito): troca de 2015 = ", b(onda[[1]]),
         "; 2019 = ", b(onda[[2]]), "; 2023 = ", b(onda[[3]]))

base_fd <- base |>
  group_by(id_municipio) |> arrange(ano, .by_group = TRUE) |>
  mutate(consec = !is.na(lag(ano)) & lag(ano) == ano - 1,
         lagal  = lag(alinhado),
         entrou = as.integer(consec & alinhado == 1 & lagal == 0),
         saiu   = as.integer(consec & alinhado == 0 & lagal == 1),
         d_ln_tve = ln_tve - lag(ln_tve), d_ln_pop = ln_pop - lag(ln_pop),
         d_pres = alinhado_pres - lag(alinhado_pres)) |>
  ungroup() |>
  filter(consec, ano %in% c(2015, 2019, 2023))
f5 <- feols(d_ln_tve ~ entrou + saiu + d_ln_pop + d_pres | uf_ano, data = base_fd, cluster = CLUF)
registra("Final N3: primeiras diferencas so nos anos de troca de governador: entrou = ", b(f5, "entrou"),
         "; saiu = ", b(f5, "saiu"))

# ---------------------------------------------------------------------
# E5 e A6: margens com erros por estado e decomposicao em reais
# ---------------------------------------------------------------------
g1 <- feols(recebeu ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CLUF)
g2 <- feols(tve_w ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = filter(base, recebeu == 1), cluster = CLUF)
g3 <- feols(log(tve_pc) ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = filter(base, recebeu == 1), cluster = CLUF)
p_bar  <- mean(base$recebeu)
EY_pos <- mean(base$tve_w[base$recebeu == 1])
ext <- coef(g1)["alinhado"] * EY_pos
int <- p_bar * coef(g2)["alinhado"]
registra("Final E5: MPL (cluster UF) = ", b(g1), "; intensiva em log (cluster UF) = ", b(g3),
         "; intensiva em reais (cluster UF) = ", b(g2))
registra("Final A6: decomposicao em reais: p = ", round(p_bar, 3), "; E[Y|Y>0] = ", round(EY_pos, 2),
         "; extensiva dp*E = ", round(ext, 2), "; intensiva p*dE = ", round(int, 2),
         "; soma = ", round(ext + int, 2), " (as partes condicionais tem vies de composicao)")

# ---------------------------------------------------------------------
# Tabela e traducoes
# ---------------------------------------------------------------------
setFixest_dict(c(getFixest_dict(), "alinhado:p1821" = "Alinhado $\\times$ 2018--2021",
                 "alinhado:p2224" = "Alinhado $\\times$ 2022--2024", cap_w = "Capital (R\\$ pc)",
                 corr_w = "Correntes (R\\$ pc)", recebeu = "Recebeu (0/1)",
                 entrou = "Entrou no alinhamento", saiu = "Saiu do alinhamento",
                 d_ln_tve = "$\\Delta$ ln(1 + TVE pc)", d_ln_pop = "$\\Delta$ ln(população)",
                 d_pres = "$\\Delta$ alinhado ao presidente"))
etable(f1, f2, f3, f4, onda[[1]], onda[[2]], onda[[3]], f5,
       headers = c("Ementário", "Sem 2016/20/21", "Capital R\\$", "Correntes R\\$",
                   "Onda 2015", "Onda 2019", "Onda 2023", "Dif. troca gov."),
       fitstat = ~ n + my, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_final.tex"), replace = TRUE)
traduz_tex(file.path(OUTDIR, "q4_tab_final.tex"))

# quadro do sensemakr em portugues
sm <- file.path(OUTDIR, "q4_sensemakr.tex")
if (file.exists(sm)) {
  x <- readLines(sm, encoding = "UTF-8")
  tr <- c("Outcome:" = "Variável dependente:", "Treatment:" = "Tratamento:", "S.E." = "EP",
          "t-value" = "t", "Bound" = "Limite", "df = " = "g.l. = ", "Est." = "Coef.")
  for (k in names(tr)) x <- gsub(k, tr[[k]], x, fixed = TRUE)
  writeLines(x, sm, useBytes = TRUE)
  traduz_tex(sm)
}
registra("Final: tabela q4_tab_final.tex e quadro do sensemakr traduzidos")
