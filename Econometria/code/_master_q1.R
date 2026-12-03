# Master
# Objetivo: Carregar os pacotes e rodar script para montar a base na questão1
# Data: 01/12/2026
# Inputs: input/Data.zip
# Autores: Grupo Nigéria

# Instalar pacotes
if(!require("pacman")) install.packages("pacman")
pacman::p_load(haven, modelsummary, lmtest, sandwich, car, plm, fixest, marginaleffects, tidyverse)

# Caminhos 
ROOT <- "C:/Users/victo/Documents/Trabalho_Econometria"
INPDIR <- file.path(ROOT, "input")
OUTDIR <- file.path(ROOT, "output")
TMPDIR <- file.path(ROOT, "tmp")
CODDIR <- file.path(ROOT, "code")

# Descompactar os arquivos
if (!file.exists(file.path(TMPDIR, "Data/Plot_dataset.dta"))) {
  unzip(file.path(INPDIR, "Data.zip"), exdir = TMPDIR)
}

# Rodando script  
source(file.path(CODDIR, "1_q1_montagem_base.R"))

source(file.path(CODDIR, "2_q1_regressoes.R"))

source(file.path(CODDIR, "3_q1_heterocedasticidade.R"))

source(file.path(CODDIR, "4_q1_binaria.R"))
