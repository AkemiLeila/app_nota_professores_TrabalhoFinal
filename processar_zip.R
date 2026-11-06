
# Process a ZIP file containing a Lattes HTML curriculum
processar_zip <- function(caminho_zip) {
  
  # Check whether the ZIP file exists
  if (!file.exists(caminho_zip)) {
    stop("Arquivo ZIP não encontrado.")
  }
  
  # List files inside the ZIP
  conteudo_zip <- unzip(
    caminho_zip,
    list = TRUE
  )
  
  nomes <- conteudo_zip$Name
  
  # Find HTML files
  arquivos_html <- nomes[
    grepl("\\.html?$", nomes, ignore.case = TRUE)
  ]
  
  # Require exactly one HTML file
  if (length(arquivos_html) != 1) {
    stop("O ZIP deve conter exatamente um arquivo HTML.")
  }
  
  # Check for unsafe file paths
  caminhos <- gsub("\\\\", "/", arquivos_html)
  
  if (grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))", caminhos)) {
    stop("O ZIP contém um caminho de arquivo inválido.")
  }
  
  # Limit the uncompressed HTML file size to 50 MB
  tamanho <- conteudo_zip$Length[
    match(arquivos_html, nomes)
  ]
  
  if (tamanho > 50 * 1024^2) {
    stop("O arquivo HTML excede o limite de 50 MB.")
  }
  
  # Create a temporary directory
  pasta_temp <- tempfile()
  dir.create(pasta_temp)
  
  # Remove temporary files when processing ends
  on.exit(
    unlink(pasta_temp, recursive = TRUE),
    add = TRUE
  )
  
  # Extract the HTML file
  unzip(
    caminho_zip,
    files = arquivos_html,
    exdir = pasta_temp
  )
  
  caminho_html <- file.path(
    pasta_temp,
    arquivos_html
  )
  
  # Read the HTML file
  pagina <- read_html(
    caminho_html,
    encoding = "Windows-1252"
  )
  
  # Handle browser source-view HTML files
  linhas <- pagina |>
    html_elements(".line-content") |>
    html_text()
  
  if (length(linhas) > 0) {
    codigo_html <- paste(linhas, collapse = "\n")
    pagina <- read_html(codigo_html)
  }
  
  # Identify publications
  artigos <- pagina |>
    html_elements(".artigo-completo")
  
  if (length(artigos) == 0) {
    stop("Nenhuma publicação foi identificada no HTML.")
  }
  
  # Extract publication information
  lista_artigos <- lapply(
    artigos,
    extrair_artigo
  )
  
  dados_artigos <- bind_rows(lista_artigos)
  
  # Standardize data types and DOI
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
