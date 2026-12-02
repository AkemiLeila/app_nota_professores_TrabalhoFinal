library(dplyr)
library(readr)

# Importar os arquivos CSV

ano_2022 <- read_delim("Arts and Humanities_2022_limpo.csv", delim = ";")
ano_2023 <- read_delim("Arts and Humanities_2023_limpo.csv", delim = ";")
ano_2024 <- read_delim("Arts and Humanities_2024_limpo.csv", delim = ";")
ano_2025 <- read_delim("Arts and Humanities_2025_limpo.csv", delim = ";")

# FUll join entre 2022 e 2023
primeiro_fj <- ano_2022 %>%
  full_join(
    ano_2023,
    by = "Issn",
    suffix = c("_2022", "_2023")
  )

# FUll join entre 2024 e 2025
segundo_fj <- ano_2024 %>%
  full_join(
    ano_2025,
    by = "Issn",
    suffix = c("_2024", "_2025")
  )

# Visualizar as primeiras linhas (para ter ctz do full join)
head(primeiro_fj) # 1º full join
head(segundo_fj) # 2º full join


# planilha completa dos 2 full join anteriores
os_4a_juntos <- primeiro_fj %>% 
  full_join(segundo_fj, by = "Issn")

#verifica se há algum Issn nao valido  (NAO HÁ)
os_4a_juntos %>%
  summarise(
    across(
      starts_with("Issn_valido_"),
      ~ any(. == FALSE, na.rm = TRUE)
    )
 )


# Full join final, com as 4 tabelas e com colunas especificas (sem SJR e Issn valido)
os_4a_juntos_limpos <- os_4a_juntos %>%
  select(
    Title_2022, Issn, SJR_novo_2022, 
    Title_2023, SJR_novo_2023, 
    Title_2024, SJR_novo_2024, 
    Title_2025, SJR_novo_2025
  )

head(os_4a_juntos_limpos) # conferir a seleção das colunas

# Substitui a vírgula por ponto e converte todas as colunas SJR para formato numérico (dessa form carregou mais leve)
resultado_final <- os_4a_juntos_limpos %>%
  mutate(across(starts_with("SJR_novo_"), ~ as.numeric(gsub(",", ".", .)))) %>%
  # calculo vetorizado e mais rapido do que o rowwise 
  mutate(Maior_SJR = do.call(pmax, c(select(., starts_with("SJR_novo_")), na.rm = TRUE)))



resultado_final <- resultado_final %>%
  mutate(
    #Deixar apenas uma coluna com nome Title
    Title = coalesce(Title_2022,Title_2023,Title_2024,Title_2025),
    #escolhe o maximo entre os SRJ_novo
    SJR_novo_final = pmax(SJR_novo_2022,SJR_novo_2023,SJR_novo_2024,SJR_novo_2025,na.rm = TRUE)) %>%
    #seleciona colunas de interesse
    select(Title, Issn, SJR_novo_final)

head(resultado_final)

# Escreve o arquivo pro comptador
resultado_final %>%
  write_excel_csv2(
    file = "Arts and Humanities 22-25 completo.csv", # exemplo de nome para salvar 
    na = ""
  )

