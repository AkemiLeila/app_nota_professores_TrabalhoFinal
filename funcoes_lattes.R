
# Garante que o valor extraído seja um texto válido
# Padronização dos valores extraídos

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

# Extrai uma informação da referência do artigo
# Leitura dos dados da referência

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

# Separa os autores da referência da publicação
# Extração dos autores e da referência

extrair_autores_referencia <- function(artigo) {
  
  detalhes <- artigo |>
    html_element(".transform")
  
  # Se a estrutura esperada não existir, retorna valores vazios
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
  
  # Verifica se foi encontrado algum texto válido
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

# Extrai as informações de um artigo
# Extração dos dados de cada artigo

extrair_artigo <- function(artigo) {
  
  detalhes <- artigo |>
    html_element(".transform")
  
  # Usa os detalhes do artigo quando estiverem disponíveis
  if (length(detalhes) == 0 ||
      inherits(detalhes, "xml_missing")) {
    detalhes <- artigo
  }
  
  # Extrai os autores
  dados_autores <- extrair_autores_referencia(artigo)
  
  # Localiza os dados da referência
  cvuri <- detalhes |>
    html_element(".citacoes, .citado") |>
    html_attr("cvuri")
  
  # Extrai o ano de publicação
  ano <- detalhes |>
    html_element(".informacao-artigo[data-tipo-ordenacao='ano']") |>
    html_text2() |>
    normalizar_valor()
  
  # Extrai o DOI
  doi <- detalhes |>
    html_element("a.icone-doi") |>
    html_attr("href") |>
    normalizar_valor()
  
  # Extrai o ISSN
  issn <- detalhes |>
    html_element(".ajaxJCR") |>
    html_attr("data-issn") |>
    normalizar_valor()
  
  # Organiza as informações extraídas em uma tabela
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
