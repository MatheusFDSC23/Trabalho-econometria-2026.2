# =====================================================================
# 4_q4_3_descritivas.R
# Objetivo: estatisticas descritivas e graficos da Q4.
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds
# Outputs:  output/q4_descritivas.tex, output/q4_fig_alinhamento.pdf,
#           output/q4_fig_tve_ano.pdf, output/q4_numeros.txt
# =====================================================================

base <- readRDS(file.path(TMPDIR, "q4_painel.rds"))

# Arquivo com os numeros citados no texto: recomeca a cada rodada do pipeline
cat("Numeros da Q4 -- rodada de", format(Sys.time()), "\n", file = file.path(OUTDIR, "q4_numeros.txt"))

# ---------------------------------------------------------------------
# 1. Tabela: medias por grupo (alinhado x nao alinhado) e diferenca bruta
# ---------------------------------------------------------------------
vars <- c(
  "TVE per capita (R$ de 2024)"          = "tve_pc",
  "Recebeu algum convênio (0/1)"          = "recebeu",
  "ln(1 + TVE per capita)"                = "ln_tve",
  "Cota-parte do ICMS per capita (R$)"    = "icms_pc",
  "População (mil hab.)"                  = "pop_mil",
  "Alinhado ao presidente (0/1)"          = "alinhado_pres"
)

d <- base |> mutate(pop_mil = populacao / 1000)

desc <- purrr::map_dfr(names(vars), function(rot) {
  v <- vars[[rot]]
  tibble(
    variavel = rot,
    todos    = mean(d[[v]], na.rm = TRUE),
    dp       = sd(d[[v]], na.rm = TRUE),
    alin     = mean(d[[v]][d$alinhado == 1], na.rm = TRUE),
    nao_alin = mean(d[[v]][d$alinhado == 0], na.rm = TRUE)
  )
}) |>
  mutate(dif = alin - nao_alin)

n_linha <- tibble(variavel = "Observações (município-ano)", todos = nrow(d), dp = NA,
                  alin = sum(d$alinhado == 1), nao_alin = sum(d$alinhado == 0), dif = NA)

tab <- bind_rows(desc, n_linha)
names(tab) <- c("Variável", "Média", "DP", "Alinhados", "Não alinhados", "Diferença")
escreve_tabela_tex(tab, file.path(OUTDIR, "q4_descritivas.tex"))

registra("Descritivas: N = ", nrow(d), "; municipios = ", n_distinct(d$id_municipio),
         "; fracao alinhada = ", round(mean(d$alinhado), 3),
         "; TVE pc media alinhados = ", round(mean(d$tve_pc[d$alinhado == 1]), 2),
         "; nao alinhados = ", round(mean(d$tve_pc[d$alinhado == 0]), 2))

# ---------------------------------------------------------------------
# 2. Figura: fracao de municipios alinhados por ano
# ---------------------------------------------------------------------
fig1 <- d |>
  group_by(ano) |>
  summarise(alinhados = mean(alinhado), .groups = "drop") |>
  ggplot(aes(ano, alinhados)) +
  geom_line() + geom_point() +
  geom_vline(xintercept = c(2014.5, 2018.5, 2022.5), linetype = "dashed", colour = "grey50") +
  geom_vline(xintercept = c(2016.5, 2020.5), linetype = "dotted", colour = "grey50") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(breaks = 2013:2024) +
  labs(x = NULL, y = "Prefeitos alinhados (%)",
       caption = "Tracejado: troca de governador. Pontilhado: troca de prefeito.") +
  theme_minimal(base_size = 11)

ggsave(file.path(OUTDIR, "q4_fig_alinhamento.pdf"), fig1, width = 6.5, height = 3.5)

# ---------------------------------------------------------------------
# 3. Figura: TVE per capita media por ano, alinhados x nao alinhados
# ---------------------------------------------------------------------
fig2 <- d |>
  mutate(grupo = if_else(alinhado == 1, "Alinhados", "Não alinhados")) |>
  group_by(ano, grupo) |>
  summarise(media = mean(tve_pc), .groups = "drop") |>
  ggplot(aes(ano, media, linetype = grupo, shape = grupo)) +
  geom_line() + geom_point() +
  scale_x_continuous(breaks = 2013:2024) +
  labs(x = NULL, y = "TVE per capita média (R$ de 2024)", linetype = NULL, shape = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(OUTDIR, "q4_fig_tve_ano.pdf"), fig2, width = 6.5, height = 3.5)
