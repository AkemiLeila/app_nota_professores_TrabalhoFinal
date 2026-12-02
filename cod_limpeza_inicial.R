library(tidyverse)
library(stringi)

#### 1. Importação do arquivo ####
tabela1 <- read_delim("scimagojr 2025  Subject Area - Agricultural and Biological Sciences.csv", delim = ";")

#### 2. Função de limpeza das tabelas ####
limpar_dados<- function(dados) {
  
  # Validação do ISSN
  
  validar_issn <- function(x) {
    
    if (is.na(x) || x == "") {return(NA)} # Retorna NA quando o ISSN está ausente
    issns <- stringr::str_split(x, ",")[[1]] # Separa os ISSNs quando há mais de um
    
    # Verifica cada ISSN informado
    resultados <- purrr::map_lgl(issns, function(issn) {
      
      issn <- toupper(issn) # Padroniza as letras
      
      if (!stringr::str_detect(issn, "^[0-9]{7}[0-9X]$")) { # Confere o formato
        return(FALSE)
      }
      
      digitos <- as.numeric(strsplit(issn, "")[[1]][1:7]) # Extrai os sete primeiros dígitos
      soma <- sum(digitos * 8:2) # Calcula a soma ponderada
      resto <- soma %% 11 # Calcula o resto da divisão
      digito_calculado <- (11 - resto) %% 11 # Calcula o dígito verificador
      
      # Trata o dígito verificador X
      if (digito_calculado == 10) {
        digito_calculado <- "X"
      } else {
        digito_calculado <- as.character(digito_calculado)
      }
      
      substr(issn, 8, 8) == digito_calculado
    })
    
    all(resultados)
  }
  
  # Limpeza dos dados
  dados %>%
    
    # Mantém apenas os periódicos do tipo journal
    filter(str_to_lower(str_trim(Type)) == "journal") %>%
    
    mutate(
      # Padroniza os títulos
      titulo_com_espaco = str_detect(Title, "^\\s"), # Identifica títulos com espaço no início
      Title = str_squish(Title), # Remove espaços extras
      Title = str_to_upper(Title), # Padroniza em letras maiúsculas
      Title = stringi::stri_trans_general(Title, "Latin-ASCII"), # Remove acentos
      
      # Padroniza os ISSNs
      Issn = as.character(Issn), # Garante que a coluna seja texto
      Issn = str_replace_all(Issn, "-", ""), # Remove hífens
      Issn = str_replace_all(Issn, "\\s+", ""), # Remove espaços
      Issn = str_replace_all(Issn, ";", ","), # Padroniza o separador
      Issn = na_if(Issn, ""), # Converte textos vazios em NA
      
      # Valida os ISSNs
      Issn_valido = purrr::map_lgl(Issn, validar_issn),
      
      # Converte a pontuação SJR para número, se necessário
      SJR = if (is.character(SJR)) {
        readr::parse_number(
          SJR,
          locale = readr::locale(
            decimal_mark = ",",
            grouping_mark = "."
          )
        )
      } else {
        as.numeric(SJR)
      }
    ) %>%
    
    
    # Remove registros sem pontuação SJR
    filter(!is.na(SJR)) %>% 
    
    # Calcula a distribuição acumulada empírica
    mutate(
      SJR_novo = ecdf(SJR)(SJR)
    ) %>%
    
    # Ordena da maior para a menor pontuação
    arrange(desc(SJR))
}

#### 3. Aplicação da função ####
tabela1_limpa <- limpar_dados(tabela1)

#### 4. Seleção das colunas ####
tabela1_limpa_filtrada <-  tabela1_limpa %>%
  select(Title, Issn, Issn_valido, SJR, SJR_novo) 

# Verifica quantos ISSNs foram considerados inválidos
sum(tabela1_limpa_filtrada$Issn_valido == FALSE, na.rm = TRUE)

# Visualiza as primeiras linhas
head(tabela1_limpa_filtrada)

# Exporta a tabela limpa
write.csv2(  tabela1_limpa_filtrada,
             "Agricultural and Biological Sciences_2025_limpo.csv",
             row.names = FALSE,
             fileEncoding = "UTF-8"
)
