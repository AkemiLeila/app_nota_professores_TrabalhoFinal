
# Ensure that extracted values are valid single-character strings
normalizar_valor <- function(x) {
  
  if (length(x) == 0 || is.na(x[1])) {
    return(NA_character_)
  }
  
  x <- trimws(as.character(x[1]))
  
  if (x == "") {
    return(NA_character_)
  }
  
  x
}


# Extract a parameter from the citation URL
extrair_parametro <- function(cvuri, parametro) {
  
  if (length(cvuri) == 0 || is.na(cvuri) || cvuri == "") {
    return(NA_character_)
  }
  
  consulta <- sub("^[^?]*\\?", "", cvuri)
  
  if (identical(consulta, cvuri)) {
    return(NA_character_)
  }
  
  pares <- strsplit(consulta, "&", fixed = TRUE)[[1]]
  
  nomes <- sub("=.*$", "", pares)
  valores <- sub("^[^=]*=", "", pares)
  
  valores <- vapply(
    valores,
    function(x) {
      utils::URLdecode(gsub("\\+", " ", x))
    },
    character(1)
  )
  
  resultado <- valores[nomes == parametro]
  
  if (length(resultado) == 0 ||
      is.na(resultado[1]) ||
      trimws(resultado[1]) == "") {
    return(NA_character_)
  }
  
  resultado[1]
}


# Extract authors and publication reference
extrair_autores_referencia <- function(artigo) {
  
  detalhes <- artigo |>
    html_element(".transform")
  
  # Return missing values if the expected structure is absent
  if (length(detalhes) == 0 ||
      inherits(detalhes, "xml_missing")) {
    return(tibble(
      autores = NA_character_,
      referencia = NA_character_
    ))
  }
  
  nos <- detalhes |>
    html_nodes(xpath = "./node()")
  
  if (length(nos) == 0) {
    return(tibble(
      autores = NA_character_,
      referencia = NA_character_
    ))
  }
  
  elementos <- xml_name(nos)
  
  indice_b <- which(elementos == "b")[1]
  indice_a <- which(elementos == "a")[1]
  indice_sup <- which(elementos == "sup")[1]
  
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
  
  # Check whether valid text nodes were found
  if (is.na(inicio) || inicio > fim ||
      inicio > length(nos)) {
    return(tibble(
      autores = NA_character_,
      referencia = NA_character_
    ))
  }
  
  indices <- seq.int(inicio, fim)
  
  indices <- indices[
    elementos[indices] %in% c("text", "b")
  ]
  
  texto <- if (length(indices) > 0) {
    paste0(xml_text(nos[indices]), collapse = "")
  } else {
    ""
  }
  
  texto <- str_trim(texto)
  
  if (texto == "") {
    return(tibble(
      autores = NA_character_,
      referencia = NA_character_
    ))
  }
  
  if (str_detect(texto, " \\. ")) {
    
    partes <- str_split(texto, " \\. ", n = 2)[[1]]
    
    autores <- str_trim(partes[1])
    referencia <- str_trim(partes[2])
    
  } else {
    
    autor <- detalhes |>
      html_element("b") |>
      html_text2() |>
      normalizar_valor()
    
    autores <- autor
    
    referencia <- if (is.na(autor)) {
      texto
    } else {
      texto |>
        str_remove(fixed(autor)) |>
        str_remove("^\\s*\\.\\s*") |>
        str_trim()
    }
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
  
  # Check whether publication details are available
  if (length(detalhes) == 0 ||
      inherits(detalhes, "xml_missing")) {
    detalhes <- artigo
  }
  
  # Extract authors
  dados_autores <- extrair_autores_referencia(artigo)
  
  # Extract citation metadata
  cvuri <- detalhes |>
    html_element(".citacoes, .citado") |>
    html_attr("cvuri")
  
  # Extract publication year
  ano <- detalhes |>
    html_element(".informacao-artigo[data-tipo-ordenacao='ano']") |>
    html_text2() |>
    normalizar_valor()
  
  # Extract DOI
  doi <- detalhes |>
    html_element("a.icone-doi") |>
    html_attr("href") |>
    normalizar_valor()
  
  # Extract ISSN
  issn <- detalhes |>
    html_element(".ajaxJCR") |>
    html_attr("data-issn") |>
    normalizar_valor()
  
  # Return all publication fields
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
