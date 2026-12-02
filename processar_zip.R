
# Processa o arquivo ZIP com o Currículo Lattes
# Leitura e extração do Currículo Lattes

processar_zip <- function(caminho_zip) {
  
  # Confere se o arquivo foi encontrado
  if (!file.exists(caminho_zip)) {
    stop("Arquivo ZIP não encontrado.")
  }
  
  # Lista os arquivos que estão dentro do ZIP
  conteudo_zip <- unzip(
    caminho_zip,
    list = TRUE
  )
  
  nomes <- conteudo_zip$Name
  
  # Localiza o arquivo HTML do currículo
  arquivos_html <- nomes[
    grepl("\\.html?$", nomes, ignore.case = TRUE)
  ]
  
  # O ZIP precisa conter apenas um arquivo HTML
  if (length(arquivos_html) != 1) {
    stop("O ZIP deve conter exatamente um arquivo HTML.")
  }
  
  # Verifica se o caminho do arquivo é válido
  caminhos <- gsub("\\\\", "/", arquivos_html)
  
  if (grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))", caminhos)) {
    stop("O ZIP contém um caminho de arquivo inválido.")
  }
  
  # Limita o tamanho do arquivo HTML a 50 MB
  tamanho <- conteudo_zip$Length[
    match(arquivos_html, nomes)
  ]
  
  if (tamanho > 50 * 1024^2) {
    stop("O arquivo HTML excede o limite de 50 MB.")
  }
  
  # Cria uma pasta temporária para a extração
  pasta_temp <- tempfile()
  dir.create(pasta_temp)
  
  # Apaga a pasta temporária ao terminar o processamento
  on.exit(
    unlink(pasta_temp, recursive = TRUE),
    add = TRUE
  )
  
  # Extrai o arquivo HTML
  unzip(
    caminho_zip,
    files = arquivos_html,
    exdir = pasta_temp
  )
  
  caminho_html <- file.path(
    pasta_temp,
    arquivos_html
  )
  
  # Lê o conteúdo do HTML
  pagina <- read_html(
    caminho_html,
    encoding = "Windows-1252"
  )
  
  # Trata arquivos salvos a partir da visualização do código-fonte
  linhas <- pagina |>
    html_elements(".line-content") |>
    html_text()
  
  if (length(linhas) > 0) {
    codigo_html <- paste(linhas, collapse = "\n")
    pagina <- read_html(codigo_html)
  }
  
  # Localiza as publicações no currículo
  artigos <- pagina |>
    html_elements(".artigo-completo")
  
  if (length(artigos) == 0) {
    stop("Nenhuma publicação foi identificada no HTML.")
  }
  
  # Extrai os dados de cada publicação
  lista_artigos <- lapply(
    artigos,
    extrair_artigo
  )
  
  dados_artigos <- bind_rows(lista_artigos)
  
  # Padroniza os tipos de dados e o DOI
  dados_artigos <- dados_artigos |>
    mutate(
      volume = as.numeric(volume),
      ano = as.integer(ano),
      doi = str_remove(
        doi,
        "^https?://(dx\\.)?doi\\.org/"
      )
    )
  
  return(dados_artigos)
}
