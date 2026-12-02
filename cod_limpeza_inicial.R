library(tidyverse)
library(stringi)


#### 1 Importação do arquivo ####
tabela1 <- read_delim("scimagojr 2025  Subject Area - Agricultural and Biological Sciences.csv", delim = ";")


#### 2 Função Limpeza Tabelas ####
limpar_dados<- function(dados) {
  
  #VALIDAÇÃO DO ISSN
  
  validar_issn <- function(x) {
    
    if (is.na(x) || x == "") {return(NA)} #se valor ausente transforma em NA
    issns <- stringr::str_split(x, ",")[[1]] # separa os valores se encontrar vírgula, serve para ISSN duplo
    
    #Função de validação percorre o issn  e retorna TRUE or FALSE (caso de dois issn ele percorre a validação duas vezes)
    resultados <- purrr::map_lgl(issns, function(issn) {
      
      issn <- toupper(issn) #padroniza maiúsculas
      
      if (!stringr::str_detect(issn, "^[0-9]{7}[0-9X]$")) { #verifica formato
        return(FALSE)
      }
      
      digitos <- as.numeric(strsplit(issn, "")[[1]][1:7]) #extrai 7 primeiros números
      soma <- sum(digitos * 8:2) #Cálculo da soma ponderada (padrão internacional ISSN)
      resto <- soma %% 11 #Calculo do resto da divisão
      digito_calculado <- (11 - resto) %% 11 #Calculo do dígito verificador
      
      #Tratamento especial para o X
      if (digito_calculado == 10) {
        digito_calculado <- "X"
      } else {
        digito_calculado <- as.character(digito_calculado)
      }
      
      substr(issn, 8, 8) == digito_calculado
    })
    
    all(resultados)
  }
  
  #LIMPEZA DOS DADOS
  dados %>%
    
    #filtra todas as revistas (journal)
    filter(str_to_lower(str_trim(Type)) == "journal") %>%
    
    mutate(
      #Limpeza nos títulos
      titulo_com_espaco = str_detect(Title, "^\\s"), # Identifica os espaços em branco no início do título
      Title = str_squish(Title), #deleta espaços em branco no começo e no final do título
      Title = str_to_upper(Title), #deixa tudo padronizado com letras maiúsculas
      Title = stringi::stri_trans_general(Title, "Latin-ASCII"), #retira acentos
      
      # Limpeza do Issn
      Issn = as.character(Issn), #garante que coluna é caractere
      Issn = str_replace_all(Issn, "-", ""), #remove hifen
      Issn = str_replace_all(Issn, "\\s+", ""), #remove espaço em branco
      Issn = str_replace_all(Issn, ";", ","), #padroniza os separadores para ,
      Issn = na_if(Issn, ""), #converte valores vazios em NA
      
      #Validação do ISSN
      Issn_valido = purrr::map_lgl(Issn, validar_issn),
      
      # Caso alguma coluna SRJ não seja numerica, converte para número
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
    
    
    #remove notas ausentes
    filter(!is.na(SJR)) %>% 
    
    # Calcula a acumulada empírica
    mutate(
      SJR_novo = ecdf(SJR)(SJR)
    ) %>%
    
    #ordena de forma decrescente
    arrange(desc(SJR))
}


#### 3 Aplicação da função #####
tabela1_limpa <- limpar_dados(tabela1)


#### 4 seleção das colunas ####
tabela1_limpa_filtrada <-  tabela1_limpa %>%
  select(Title, Issn, Issn_valido, SJR, SJR_novo) 

#verifica se há e quantos issn invalidos
sum(tabela1_limpa_filtrada$Issn_valido == FALSE, na.rm = TRUE)

#visualização
head(tabela1_limpa_filtrada)


#Exportar como tabela
write.csv2(  tabela1_limpa_filtrada,
             "Agricultural and Biological Sciences_2025_limpo.csv",
             row.names = FALSE,
             fileEncoding = "UTF-8"
)

