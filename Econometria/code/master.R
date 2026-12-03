#Questao 3
#Gabriel Alves
#01/12/2026
#tmp/Data/Plot_dataset.dta
#tabelas e graficos em output

library(haven)
library(modelsummary)
library(lmtest)
library(sandwich)
library(car)
library(plm)
library(fixest)
library(marginaleffects)
library(tidyr)
library(ggplot2)
library(dplyr)

ROOT <- getwd()
INPDIR <- file.path(ROOT, "input")
OUTDIR <- file.path(ROOT, "output")
TMPDIR <- file.path(ROOT, "tmp")
CODDIR <- file.path(ROOT, "code")

if (!file.exists(file.path(TMPDIR, "Data/Plot_dataset.dta"))){
  unzip(file.path(INPDIR, "Data.zip"), exdir = TMPDIR)
}

source(file.path(CODDIR, "3_q3_painel_tanzania.R"))
