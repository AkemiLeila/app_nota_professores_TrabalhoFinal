# Load required packages
library(rvest)
library(xml2)
library(stringr)
library(dplyr)
library(tibble)

# Load extraction functions
source("funcoes_lattes.R")

# Load ZIP processing function
source("processar_zip.R")

# Process the test ZIP file
dados_teste_zip <- processar_zip(
  "curriculo_teste.zip"
)

# Display extracted publications
print(dados_teste_zip, n = Inf)

# Check number of publications
nrow(dados_teste_zip)
