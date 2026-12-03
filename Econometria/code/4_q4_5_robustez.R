# =====================================================================
# 4_q4_5_robustez.R
# Objetivo: checagens de robustez e analise de sensibilidade (sensemakr)
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds
# Outputs:  output/q4_tab_robustez.tex, output/q4_sensemakr.tex,
#           output/q4_fig_sensemakr.pdf, output/q4_numeros.txt
# =====================================================================

base <- readRDS(file.path(TMPDIR, "q4_painel.rds"))
CL <- ~ id_municipio   # erros clusterizados por municipio em todas as regressoes

CTRL <- "alinhado + alinhado:ele_mun + alinhado:ele_est + ln_pop + alinhado_pres"
fe   <- "| id_municipio + uf_ano"
f    <- function(y, x = CTRL) as.formula(paste(y, "~", x, fe))

p99 <- quantile(base$tve_pc, 0.99, na.rm = TRUE)
base <- base |> mutate(tve_w = pmin(tve_pc, p99))

# ---------------------------------------------------------------------
# 1. Robustez
# ---------------------------------------------------------------------
r1 <- feols(f("tve_w"), data = base, cluster = CL)                                   # nivel em R$, winsorizado
r2 <- feols(f("asinh_tve"), data = base, cluster = CL)                               # outra transformacao
r3 <- feols(f("ln_tve"), data = filter(base, teve_suplementar == 0), cluster = CL)   # sem suplementares
r4 <- feols(f("ln_tve"), data = filter(base, !ano %in% 2020:2021), cluster = CL)     # sem pandemia
r5 <- feols(f("ln_tve", sub("^alinhado ", "alinhado_bruto ", CTRL) |>
                gsub("alinhado:", "alinhado_bruto:", x = _)), data = base, cluster = CL)  # sem fusoes
r6 <- feols(f("ln_tve"), data = base, cluster = ~ sigla_uf)            # cluster por UF (26)
r7 <- feols(f("ln_tve", paste(CTRL, "+ alinhado_lead")), data = base, cluster = CL)  # placebo temporal
r8 <- feols(f("ln_tve", paste(CTRL, "+ ln_pib_pc")), data = base, cluster = CL)      # + PIB pc defasado

etable(r1, r2, r3, r4, r5, r6, r7, r8,
       headers = c("Nível p99", "asinh", "Sem supl.", "Sem 2020-21",
                   "Partido bruto", "Cluster UF", "Lead", "+ PIB"),
       keep = c("^Alinhado", "PIB"),
       fitstat = ~ n + wr2, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_robustez.tex"), replace = TRUE)

coef_alin <- function(m) {
  nm <- grep("^alinhado(_bruto)?$", names(coef(m)), value = TRUE)[1]
  sprintf("%.4f (p = %.3g)", coef(m)[nm], pvalue(m)[nm])
}
registra("Robustez, b1: ",
         paste(c("nivel", "asinh", "sem_supl", "sem_pand", "bruto", "clusterUF", "lead", "pib"),
               sapply(list(r1, r2, r3, r4, r5, r6, r7, r8), coef_alin), sep = " = ",
               collapse = "; "))
registra("Placebo temporal: coef de alinhado_lead = ", round(coef(r7)["alinhado_lead"], 4),
         " (p = ", signif(pvalue(r7)["alinhado_lead"], 3), ")")
registra("Nivel (R$ de 2024 por habitante, p99): b1 = ", round(coef(r1)["alinhado"], 2),
         "; media da dependente = ", round(mean(base$tve_w), 2))

# ---------------------------------------------------------------------
# 2. Sensibilidade a variavel omitida (Cinelli e Hazlett, 2020)
#    sensemakr precisa de um lm. Pelo teorema de Frisch-Waugh-Lovell,
#    tiramos os EF (municipio e estado x ano) de todas as variaveis e
#    rodamos MQO sem intercepto: o coeficiente e igual ao do feols.
#    O lm nao sabe que gastamos graus de liberdade com os EF; por isso
#    recalculamos o valor de robustez com os g.l. corretos logo abaixo.
#    Usamos o modelo sem interacoes (b1 = efeito medio).
# ---------------------------------------------------------------------
vars_s <- c("ln_tve", "alinhado", "ln_pop", "alinhado_pres")
bs <- base |> select(all_of(vars_s), id_municipio, uf_ano) |> tidyr::drop_na()

dm <- fixest::demean(X = as.matrix(bs[, vars_s]),
                     f = bs[, c("id_municipio", "uf_ano")]) |> as.data.frame()
# nomes sem sublinhado, para a tabela LaTeX do sensemakr sair limpa
names(dm) <- c("lnTVE", "Alinhado", "lnPop", "AlinhPres")
fwl <- lm(lnTVE ~ 0 + Alinhado + lnPop + AlinhPres, data = dm)

sens <- sensemakr(model = fwl, treatment = "Alinhado",
                  benchmark_covariates = c("lnPop", "AlinhPres"),
                  kd = 1:3)
registra("sensemakr: estimativa no modelo sem interacoes = ", round(coef(fwl)["Alinhado"], 4))

# Graus de liberdade corretos (descontando os EF) e erros usuais (sensemakr
# supoe erros homocedasticos; ver limitacoes no texto)
m_iid <- feols(ln_tve ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
               data = bs, vcov = "iid")
t_iid <- tstat(m_iid)["alinhado"]
gl    <- fixest::degrees_freedom(m_iid, "resid")
rv    <- sensemakr::robustness_value(t_statistic = t_iid, dof = gl)
pr2   <- sensemakr::partial_r2(t_statistic = t_iid, dof = gl)

registra("sensemakr (g.l. corretos = ", gl, "): R2 parcial de alinhado = ", signif(pr2, 3),
         "; RV(q=1) = ", signif(rv, 3),
         " -> um confundidor teria de explicar ", round(100 * rv, 2),
         "% da variancia residual de Y e de D para zerar b1")
registra("sensemakr (FWL, g.l. do lm): RV(q=1) = ", signif(sens$sensitivity_stats$rv_q, 3))

sx <- capture.output(ovb_minimal_reporting(sens, format = "latex"))
sx <- gsub("lnTVE", "ln(1 + TVE pc)", sx, fixed = TRUE)
sx <- gsub("lnPop", "ln(pop.)", sx, fixed = TRUE)
sx <- sub("\\\\end\\{table\\}",
          "\\\\caption{Sensibilidade a variável omitida (sensemakr), modelo sem interações}\\\\label{tab:q4-sensemakr}\n\\\\end{table}", sx)
writeLines(sx, file.path(OUTDIR, "q4_sensemakr.tex"))

pdf(file.path(OUTDIR, "q4_fig_sensemakr.pdf"), width = 6, height = 5)
plot(sens)
dev.off()

sink(file.path(OUTDIR, "q4_sensemakr_resumo.txt")); print(summary(sens)); sink()
