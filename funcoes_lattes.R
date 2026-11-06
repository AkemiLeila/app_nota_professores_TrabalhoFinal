# Extract a parameter from the citation URL
extrair_parametro <- function(cvuri, parametro) {
  
  if (is.na(cvuri) || length(cvuri) == 0) {
    return(NA_character_)
  }
  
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
  
  indices <- indices[
    elementos[indices] %in% c("text", "b")
  ]
  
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