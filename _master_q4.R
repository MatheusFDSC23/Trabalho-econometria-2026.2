# =====================================================================
# _master_q4.R -- Questao 4 (mini-artigo), Econometria I 2026.2, IE/UFRJ
# Pergunta: prefeitos do partido do governador recebem mais transferencias
#           voluntarias (convenios) do estado?
# Autores:  Gabriel Alves Batista, Miguel Bomfim Cumeira,
#           Matheus Ferreira da Silva Costa, Victoria de Mattos Amado
# Data:     02/12/2026
# Uso:      rode este arquivo inteiro com Source (Ctrl+Shift+S).
# =====================================================================

if (!require("pacman")) install.packages("pacman")

# tidyverse por ultimo, para dplyr vencer os conflitos de nomes
pacman::p_load(basedosdados, fixest, sensemakr, tidyverse)

ROOT   <- "C:/Users/matheus.scosta/OneDrive - FGV/Documentos/Econometria"
INPDIR <- file.path(ROOT, "input")
OUTDIR <- file.path(ROOT, "output")
TMPDIR <- file.path(ROOT, "tmp")
CODDIR <- file.path(ROOT, "code")

# ID do projeto no Google Cloud (console.cloud.google.com), so para baixar os dados
BILLING_ID   <- "econometria-q4-matheus2026"
EMAIL_GOOGLE <- "matheusfdsc.contato@gmail.com"   # mesma conta do projeto

# Cria as pastas que faltarem
for (d in c(INPDIR, OUTDIR, TMPDIR, CODDIR, file.path(ROOT, "misc")))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

# Confere se os scripts estao em code/
scripts <- c(".funcoes_q4.R", "4_q4_1_baixa_dados.R", "4_q4_2_monta_painel.R",
             "4_q4_3_descritivas.R", "4_q4_4_estimacao.R", "4_q4_5_robustez.R",
             "4_q4_6_respostas_revisao.R", "4_q4_7_rodada_brutal1.R",
             "4_q4_8_rodada_brutal2.R", "4_q4_9_rodada_final.R")
faltam <- scripts[!file.exists(file.path(CODDIR, scripts))]
if (length(faltam) > 0)
  stop("Estes scripts nao estao em ", CODDIR, ":\n  ", paste(faltam, collapse = "\n  "),
       "\nMovam todos os arquivos .R para a pasta code/.")

# ----------------------------- Q4 ------------------------------------
for (s in scripts) {
  message("\n==== Rodando ", s, " ====")
  source(file.path(CODDIR, s), encoding = "UTF-8")
}
message("\nPronto. Resultados em ", OUTDIR)
