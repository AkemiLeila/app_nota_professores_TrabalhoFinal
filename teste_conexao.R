
library(xml2)
library(rvest)
library(dplyr)
library(stringr)

# Read the source file using Windows-1252 encoding
pagina <- read_html(
  "view-source_https___buscatextual.cnpq.br_buscatextual_visualizacv.do.html",
  encoding = "Windows-1252"
)

# Extract the source code lines
linhas <- pagina |>
  html_elements(".line-content") |>
  html_text()

# Combine the lines
codigo_html <- paste(linhas, collapse = "\n")

# Preview the recovered HTML
cat(substr(codigo_html, 1, 3000))

# Reconstruct the original HTML document
html_curriculo <- read_html(codigo_html)

# Find all complete journal articles
artigos <- html_curriculo |>
  html_elements(".artigo-completo")

# Count the articles
length(artigos)

# Extract the first article
primeiro_artigo <- artigos[[1]]

# Display its text
html_text2(primeiro_artigo)

# Extract the text of all articles
textos_artigos <- artigos |>
  html_text2()

# Display the extracted articles
textos_artigos

# Inspect the HTML structure of the first article
html_structure(primeiro_artigo)

# Extract the article number
numero <- primeiro_artigo |>
  html_element(".layout-cell-1 b") |>
  html_text2()

# Extract author and year information
informacoes <- primeiro_artigo |>
  html_elements(".informacao-artigo") |>
  html_text2()

# Extract the DOI link
doi <- primeiro_artigo |>
  html_element("a.icone-doi") |>
  html_attr("href")

# Extract the journal ISSN
issn <- primeiro_artigo |>
  html_element(".ajaxJCR") |>
  html_attr("data-issn")

# Display the results
numero
informacoes
doi
issn

# Inspect the publication details
detalhes <- primeiro_artigo |>
  html_element(".transform")

html_structure(detalhes)

# Inspect the attributes and text of each information element
elementos_info <- primeiro_artigo |>
  html_elements(".informacao-artigo")

for (i in seq_along(elementos_info)) {
  cat("\nElemento:", i, "\n")
  print(html_attrs(elementos_info[[i]]))
  print(html_text2(elementos_info[[i]]))
}

# Extract bold text from the publication details
elemento_negrito <- detalhes |>
  html_element("b")

html_text2(elemento_negrito)


# Inspect the direct children of the publication details
filhos <- detalhes |>
  html_children()

data.frame(
  elemento = html_name(filhos),
  classe = html_attr(filhos, "class"),
  texto = html_text2(filhos)
)

# Extract the text nodes outside the child elements
texto_completo <- html_text2(detalhes)

# Remove the author and year
texto_limpo <- texto_completo |>
  str_remove_all("TRUCÍOS, CARLOS") |>
  str_remove_all("2026")

texto_limpo

# Display the original HTML of the publication details
as.character(detalhes)

# Extract direct text nodes from the publication details
textos <- detalhes |>
  html_nodes(xpath = "./text()") |>
  html_text()

textos

# Extract the title and journal
titulo_periodico <- str_trim(textos[1])

titulo <- str_extract(
  titulo_periodico,
  ".*(?=\\. [^\\.]+$)"
)

periodico <- str_extract(
  titulo_periodico,
  "(?<=\\. )[^\\.]+$"
)

titulo
periodico

# Extract publication details
volume <- str_extract(textos[2], "(?<=v\\. )\\d+")

pagina <- str_extract(textos[2], "(?<=p\\. )\\d+")

ano <- str_extract(textos[2], "\\d{4}")
volume
pagina
ano

titulo <- titulo |>
  str_remove("^\\.\\s*") |>
  str_trim()

titulo

# Create a data frame with the extracted publication data
artigo_teste <- tibble(
  autor = informacoes[2],
  ano = ano,
  titulo = titulo,
  periodico = periodico,
  volume = volume,
  pagina = pagina,
  doi = doi,
  issn = issn
)

artigo_teste

# Inspect the text nodes of the first five publications
for (i in 1:5) {
  cat("\nARTIGO:", i, "\n")
  
  detalhes_artigo <- artigos[[i]] |>
    html_element(".transform")
  
  print(
    detalhes_artigo |>
      html_nodes(xpath = "./text()") |>
      html_text()
  )
}

# Inspect the HTML structure of the second publication
detalhes_2 <- artigos[[2]] |>
  html_element(".transform")

cat(as.character(detalhes_2))


detalhes_3 <- artigos[[3]] |>
  html_element(".transform")

cat(as.character(detalhes_3))

# Extract all authors from the publication
extrair_autores <- function(detalhes) {
  
  texto_autores <- detalhes |>
    html_text2()
  
  texto_autores <- texto_autores |>
    str_remove(".*data-tipo-ordenacao=\"ano\">\\d{4}</span>")
  
  texto_autores
}

# Extract direct text nodes before and after the bold element
nos_texto <- detalhes_2 |>
  html_nodes(xpath = "./text()") |>
  html_text()

nos_texto

nos_texto_3 <- detalhes_3 |>
  html_nodes(xpath = "./text()") |>
  html_text()

nos_texto_3

# Extract the publication text nodes
nos_texto_3 <- detalhes_3 |>
  html_nodes(xpath = "./text()") |>
  html_text()

# Extract the highlighted author
autor_destacado <- detalhes_3 |>
  html_element("b") |>
  html_text2()

# Reconstruct the author list and reference
autores_e_referencia <- paste0(
  nos_texto_3[1],
  autor_destacado,
  nos_texto_3[2]
)

autores_e_referencia

# Separate the author list from the publication reference
partes <- str_split(
  autores_e_referencia,
  " \\. ",
  n = 2
)[[1]]

autores <- str_trim(partes[1])
referencia <- str_trim(partes[2])

autores
referencia

detalhes_1 <- artigos[[1]] |>
  html_element(".transform")

nos_texto_1 <- detalhes_1 |>
  html_nodes(xpath = "./text()") |>
  html_text()

autor_destacado_1 <- detalhes_1 |>
  html_element("b") |>
  html_text2()

nos_texto_1
autor_destacado_1

# Extract all direct child nodes in their original order
nos <- detalhes_3 |>
  html_nodes(xpath = "./node()")

# Display each node
for (i in seq_along(nos)) {
  cat("\nNó:", i, "\n")
  cat("Elemento:", xml_name(nos[[i]]), "\n")
  cat("Texto:", xml_text(nos[[i]]), "\n")
}

# Inspect the HTML nodes of the first three publications
for (i in seq_along(artigos)){
  
  detalhes <- artigos[[i]] |>
    html_element(".transform")
  
  nos <- detalhes |>
    html_nodes(xpath = "./node()")
  
  cat("\n========== ARTIGO", i, "==========\n")
  
  for (j in seq_along(nos)) {
    
    cat(
      "Nó:", j,
      "| Elemento:", xml_name(nos[[j]]),
      "| Texto:", xml_text(nos[[j]]),
      "\n"
    )
  }
}


# Extract authors and publication reference
extrair_autores_referencia <- function(artigo) {
  
  detalhes <- artigo |>
    html_element(".transform")
  
  nos <- detalhes |>
    html_nodes(xpath = "./node()")
  
  elementos <- xml_name(nos)
  
  # Identify the relevant HTML elements
  indice_b <- which(elementos == "b")[1]
  indice_a <- which(elementos == "a")[1]
  indice_sup <- which(elementos == "sup")[1]
  
  # Define the beginning and end of the publication text
  inicio <- if (!is.na(indice_a)) {
    indice_a + 1
  } else {
    indice_b
  }
  
  fim <- if (!is.na(indice_sup)) {
    indice_sup - 1
  } else {
    length(nos)
  }
  
  # Keep only text nodes and bold elements
  indices <- inicio:fim
  indices <- indices[elementos[indices] %in% c("text", "b")]
  
  texto <- paste0(
    xml_text(nos[indices]),
    collapse = ""
  )
  
  texto <- str_trim(texto)
  
  # Separate authors from the publication reference
  if (str_detect(texto, " \\. ")) {
    
    partes <- str_split(texto, " \\. ", n = 2)[[1]]
    
    autores <- str_trim(partes[1])
    referencia <- str_trim(partes[2])
    
  } else {
    
    # Handle publications with a single highlighted author
    autor <- html_element(detalhes, "b") |>
      html_text2()
    
    autores <- autor
    
    referencia <- texto |>
      str_remove(fixed(autor)) |>
      str_remove("^\\s*\\.\\s*") |>
      str_trim()
  }
  
  tibble(
    autores = autores,
    referencia = referencia
  )
}
# Extract authors and references from all publications
resultado_teste <- map_dfr(
  artigos,
  extrair_autores_referencia
)

resultado_teste
# Standardize author separators
resultado_teste <- resultado_teste |>
  mutate(
    autores = str_replace_all(autores, "\\s*;\\s*", " ; "),
    autores = str_trim(autores)
  )
resultado_teste |>
  select(autores) |>
  print(n = Inf, width = Inf)


# Display complete publication references
resultado_teste |>
  select(referencia) |>
  print(n = Inf, width = Inf)

# Inspect the citation metadata of the first publication
cvuri_1 <- artigos[[1]] |>
  html_element(".citacoes") |>
  html_attr("cvuri")

cvuri_1
cvuri_5 <- artigos[[5]] |>
  html_element(".citacoes") |>
  html_attr("cvuri")

cvuri_5

# Extract a parameter from the citation URL
extrair_parametro <- function(cvuri, parametro) {
  
  if (is.na(cvuri) || length(cvuri) == 0) {
    return(NA_character_)
  }
  
  consulta <- sub("^.*\\?", "", cvuri)
  
  pares <- strsplit(consulta, "&", fixed = TRUE)[[1]]
  
  nomes <- sub("=.*$", "", pares)
  
  valores <- sub("^[^=]*=", "", pares)
  
  valores <- vapply(
    valores,
    utils::URLdecode,
    character(1)
  )
  
  resultado <- valores[nomes == parametro]
  
  if (length(resultado) == 0) {
    return(NA_character_)
  }
  
  resultado[1]
}
# Extract citation metadata
tibble(
  titulo = extrair_parametro(cvuri_1, "titulo"),
  periodico = extrair_parametro(cvuri_1, "nomePeriodico"),
  volume = extrair_parametro(cvuri_1, "volume"),
  pagina = extrair_parametro(cvuri_1, "paginaInicial"),
  doi = extrair_parametro(cvuri_1, "doi"),
  issn = extrair_parametro(cvuri_1, "issn")
)

ano <- detalhes |>
  html_element(".informacao-artigo[data-tipo-ordenacao='ano']") |>
  html_text2()
# Extract all information from one publication
extrair_artigo <- function(artigo) {
  
  detalhes <- artigo |>
    html_element(".transform")
  
  # Extract authors
  dados_autores <- extrair_autores_referencia(artigo)
  
  # Extract citation metadata
  cvuri <- detalhes |>
    html_element(".citacoes") |>
    html_attr("cvuri")
  
  # Extract publication year
  ano <- detalhes |>
    html_element(".informacao-artigo[data-tipo-ordenacao='ano']") |>
    html_text2()
  
  # Extract DOI
  doi <- detalhes |>
    html_element("a.icone-doi") |>
    html_attr("href")
  
  # Extract ISSN
  issn <- detalhes |>
    html_element(".ajaxJCR") |>
    html_attr("data-issn")
  
  tibble(
    autores = dados_autores$autores,
    titulo = extrair_parametro(cvuri, "titulo"),
    periodico = extrair_parametro(cvuri, "nomePeriodico"),
    volume = extrair_parametro(cvuri, "volume"),
    pagina = extrair_parametro(cvuri, "paginaInicial"),
    ano = ano,
    doi = doi,
    issn = issn
  )
}
# Extract all publications
lista_artigos <- lapply(
  artigos,
  extrair_artigo
)

dados_artigos <- bind_rows(lista_artigos)
# Display all extracted publications
dados_artigos |>
  print(n = Inf, width = Inf)

# Count missing values in each column
dados_artigos |>
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  )
# Inspect the original reference text
resultado_teste |>
  slice(c(13, 17)) |>
  select(autores, referencia)
# Check citation metadata availability
lapply(
  artigos[c(13, 17)],
  function(x) {
    x |>
      html_element(".citacoes") |>
      html_attr("cvuri")
  }
)

# Standardize author separators
dados_artigos <- dados_artigos |>
  mutate(
    autores = str_replace_all(autores, "\\s*;\\s*", " ; "),
    autores = str_squish(autores)
  )
# Extract DOI identifiers
dados_artigos <- dados_artigos |>
  mutate(
    doi = str_remove(doi, "^https?://(dx\\.)?doi\\.org/")
  )
# Extract a parameter from the citation URL
extrair_parametro <- function(cvuri, parametro) {
  
  if (is.na(cvuri) || length(cvuri) == 0) {
    return(NA_character_)
  }
  
  # Remove everything before the first question mark
  consulta <- sub("^[^?]*\\?", "", cvuri)
  
  pares <- strsplit(consulta, "&", fixed = TRUE)[[1]]
  
  nomes <- sub("=.*$", "", pares)
  
  valores <- sub("^[^=]*=", "", pares)
  
  valores <- vapply(
    valores,
    utils::URLdecode,
    character(1)
  )
  
  resultado <- valores[nomes == parametro]
  
  if (length(resultado) == 0 || resultado[1] == "") {
    return(NA_character_)
  }
  
  resultado[1]
}
# Extract all information from each publication
lista_artigos <- lapply(artigos, extrair_artigo)

dados_artigos <- bind_rows(lista_artigos)
dados_artigos |>
  slice(c(13, 17))
dados_artigos |>
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  )

# Standardize author separators
dados_artigos <- dados_artigos |>
  mutate(
    autores = str_replace_all(autores, "\\s*;\\s*", "; "),
    autores = str_squish(autores)
  )
# Convert columns to appropriate data types
dados_artigos <- dados_artigos |>
  mutate(
    volume = as.numeric(volume),
    ano = as.integer(ano)
  )
glimpse(dados_artigos)

# Extract DOI identifiers
dados_artigos <- dados_artigos |>
  mutate(
    doi = str_remove(
      doi,
      "^https?://(dx\\.)?doi\\.org/"
    )
  )
dados_artigos |>
  select(titulo, doi)
# Check duplicated DOIs
dados_artigos |>
  filter(!is.na(doi)) |>
  count(doi) |>
  filter(n > 1)

# Check publication dataset
nrow(dados_artigos)

# Check column types
glimpse(dados_artigos)

# Check missing values
colSums(is.na(dados_artigos))

