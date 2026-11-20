#Pacotes
library(shiny)
library(bslib)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(tibble)
library(readxl)
library(DBI)
library(RSQLite)

#####    Carregamento do banco de dados SQL

# Conexão com SQL
con <- dbConnect( SQLite(), "database/classificacao.sqlite")


# Nota Geral
sjr_geral <- read_excel(
  "dados/Tabela_Nota-Geral.xlsx"
)

# Nota matematica
sjr_matematica <- read_excel(
  "dados/Mathematics_area.xlsx"
)

# Separate multiple ISSNs into individual rows
sjr_matematica_issn <- sjr_matematica |>
  tidyr::separate_rows(Issn, sep = ",") |>
  mutate(Issn = trimws(Issn))

# Save the Mathematics table in SQLite
DBI::dbWriteTable(
  con,
  "sjr_matematica_issn",
  sjr_matematica_issn,
  overwrite = TRUE,
  row.names = FALSE
)

# Renomeando colunas
sjr_geral <- sjr_geral |>
  rename(sjr_geral = SJR_geral)

sjr_matematica <- sjr_matematica |>
  rename(sjr_matematica = SJR_geral)

#separea Issn duplos nas tabelas
sjr_geral_issn <- sjr_geral |>
  tidyr::separate_rows(Issn, sep = ",") |>
  mutate(Issn = trimws(Issn))

#salva tabelas de ISSNs no SQLite
DBI::dbWriteTable(
  con,
  "sjr_geral_issn",
  sjr_geral_issn,
  overwrite = TRUE,
  row.names = FALSE
)

# Se aS tabelaS não existirE, a função "dbExistsTable" cria, senão ele mantem a que já foi carregada
if (!dbExistsTable(con, "sjr_geral")) {
  dbWriteTable(con,
               "sjr_geral",
               sjr_geral,
               row.names = FALSE
  )
}

if (!dbExistsTable(con, "sjr_matematica")) {
  dbWriteTable(con,
               "sjr_matematica",
               sjr_matematica,
               row.names = FALSE
  )
  
}


# verifica tabelas existentes
dbListTables(con)


# Carregamento dos arquivos do lattes
source("funcoes_lattes.R")
source("processar_zip.R")

# Identidade Visual
tema_app <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  
  primary = "#20334D",
  secondary = "#526780",
  success = "#C39A52",
  warning = "#C39A52",
  
  bg = "#FAF9F6",
  fg = "#20334D"
)


####### Interface do usuário ####### 

ui_principal <- navbarPage(
  
  title = "Classificação Acadêmica",
  id = "pagina",
  theme = tema_app,
  
  
  # Diagramação em CSS (arquivo auxliar)
  header = tagList(
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "estilo.css"
    ),
    tags$style(HTML("
      /* Compact layout for the four publication-summary cards */
      .summary-section {
        padding: 14px 16px !important;
        margin-top: 12px !important;
        margin-bottom: 10px !important;
      }
      .summary-section h4 {
        font-size: 18px;
        margin-bottom: 6px;
      }
      .summary-section > p {
        font-size: 13px;
        margin-bottom: 10px;
      }
      .summary-metric-card {
        padding: 12px 14px !important;
        margin-bottom: 8px !important;
        min-height: 112px;
      }
      .summary-metric-card h5 {
        font-size: 14px !important;
        margin-bottom: 5px !important;
      }
      .summary-metric-card .score {
        font-size: 25px !important;
        line-height: 1.15;
        margin-bottom: 4px !important;
      }
      .summary-metric-card p {
        font-size: 11px !important;
        line-height: 1.25;
        margin-bottom: 0 !important;
      }
      @media (max-width: 767px) {
        .summary-metric-card {
          min-height: 100px;
        }
      }
    "))
  ),
  
  ##### PAGINA DE APRESENTAÇÃO #####
  
  tabPanel(
    "Apresentação",
    value = "inicio",
    
    fluidPage(
      
      div(class = "hero",
          h1("Dados para Credenciamento"),
          p("Consulta de artigos com as maiores notas nos últimos quatro anos"),
          br(),
          actionButton(
            inputId = "entrar",
            label = "Acessar plataforma",
            class = "btn-light btn-lg"
          )
      )
    )
  ),
  
  #####  CONSULTA #####
  
  tabPanel( "Consulta",
            value = "consulta",
            fluidPage(
              h2("Consulta de produção científica",
                 class = "section-title"),
              p("Informe seus dados para consultar sua classificação."),
              
              fluidRow(
                
                # Barra lateral com opções
                column(
                  width = 3,
                  div(
                    class = "sidebar-box",
                    h4("Identificação"),
                    
                    # Receb arquivo .zip com o lattes
                    fileInput(
                      inputId = "arquivo_lattes",
                      label = "Envie seu currículo Lattes compactado",
                      accept = ".zip",
                      placeholder = "Nenhum arquivo selecionado",
                      buttonLabel = "Selecionar arquivo"
                    ),
                    
                    
                    textOutput("status_upload"),
                    
                    # Help button: instructions and tutorial download are grouped together
                    actionButton(
                      inputId = "ajuda_arquivo",
                      label = "Ajuda: como enviar meu currículo?",
                      class = "btn-outline-primary w-100"
                    ),
                    
                    hr(),
                    #acrescimo no tempo de avaliação
                    h4("Informações complementares"),
                    checkboxInput(
                      inputId = "licenca_parental",
                      label = "Teve licença-maternidade ou paternidade?",
                      value = FALSE
                    ),
                    checkboxInput(
                      inputId = "medica",
                      label = "Teve licença médica?",
                      value = FALSE
                    ),
                    conditionalPanel(
                      condition = "input.medica == true",
                      
                      numericInput(
                        inputId = "tempo_saude_meses",
                        label = "Tempo de afastamento (meses)",
                        value = 0,
                        min = 0,
                        step = 1
                      )
                    ),
                    checkboxInput(
                      inputId = "pcd",
                      label = "Possui condição relacionada à deficiência (PcD)?",
                      value = FALSE
                    ),
                    
                    
                    #aplicar
                    actionButton(
                      inputId = "consultar",
                      label = "Consultar pontuação",
                      class = "btn-primary w-100"
                    )
                  )
                ),
                
                
                
                # AREA CENTRAL COM OS RESULTADOS
                column(
                  width = 9,
                  
                  h4("Resultado da classificação"),
                  
                  # Cards das notas
                  fluidRow(
                    
                    column(width = 6,
                           div(class = "metric-card",
                               h5("Nota total geral"),
                               div(class = "score", textOutput("nota_geral", inline = TRUE)),
                               p("Pontuação Geral")
                           )
                    ),
                    
                    column(width = 6,
                           div(class = "metric-card",
                               h5("Nota em Matemática"),
                               div(class = "score",
                                   textOutput("nota_matematica", inline = TRUE)),
                               p("Pontuação na Área de Matemática")
                           )
                    )
                  ),
                  
                  # Card do período de avaliação
                  div(class = "period-card",
                      h5("Período de avaliação"),
                      div(class = "period-value", textOutput("periodo_resultado", inline = TRUE)),
                      hr(),
                      uiOutput("status_credenciamento")
                  ),
                  
                  
                  
                  # Publication summary
                  div(
                    class = "result-card summary-section",
                    
                    h4("Resumo da produção científica"),
                    
                    p("Quantidade de artigos identificados e avaliados no currículo."),
                    
                    fluidRow(
                      
                      column(
                        width = 3,
                        div(
                          class = "metric-card summary-metric-card",
                          h5("Artigos extraídos"),
                          div(class = "score",
                              textOutput("total_extraidos", inline = TRUE)),
                          p("Total identificado no Lattes")
                        )
                      ),
                      
                      column(
                        width = 3,
                        div(
                          class = "metric-card summary-metric-card",
                          h5("Dentro do período"),
                          div(class = "score",
                              textOutput("total_periodo", inline = TRUE)),
                          p("Artigos considerados")
                        )
                      ),
                      
                      column(
                        width = 3,
                        div(
                          class = "metric-card summary-metric-card",
                          h5("Localizados"),
                          div(class = "score",
                              textOutput("total_localizados", inline = TRUE)),
                          p("Encontrados na base geral")
                        )
                      ),
                      
                      column(
                        width = 3,
                        div(
                          class = "metric-card summary-metric-card",
                          h5("Não localizados"),
                          div(class = "score",
                              textOutput("total_nao_localizados", inline = TRUE)),
                          p("Sem correspondência na base")
                        )
                      )
                      
                    )
                  )
                  
                  
                )
              )
            )
  ),
  
  ##### ARTIGOS #####
  
  tabPanel( "Artigos",
            value = "artigos",
            
            fluidPage(
              
              # DESTAQUE DOS QUATRO MELHORES ARTIGOS
              div(class = "result-card",
                  h4("Artigos em destaque",
                     class = "section-title"),
                  p("Até quatro artigos com as maiores pontuações na sua avaliação foram:."),
                  tableOutput("tabela_top4")),
              br(),
              
              # LISTA COMPLETA
              
              div(class = "result-card",
                  h4("Todas as publicações",
                     class = "section-title"),
                  p("Relação completa dos artigos identificados no arquivo enviado."),
                  tableOutput("tabela_artigos")
              )
              
            )
  ),
  
  
)

# Main application container
ui <- fluidPage(
  theme = tema_app,
  uiOutput("conteudo")
  
)

#### LOGÍCA INTERNA ####

server <- function(input, output, session) {
  
  # Senha de acesso
  senha_correta <- "Professor2026"
  
  # Autenticação
  autenticado <- reactiveVal(FALSE)
  
  # Se autenticação TRUE ele entra no app pricipal
  output$conteudo <- renderUI({
    if (isTRUE(autenticado())) {
      return(ui_principal)
    }
    
    
    #Config da tela da senha
    fluidPage(
      tags$div(style = " min-height: 90vh;
               display: flex;
               justify-content: center;
               align-items: center;
              padding: 20px;",
               tags$div(style = " width: 100%;
              max-width: 360px;
              padding: 28px;
              background-color: white;
              border: 1px solid #E1E8ED;
              border-radius: 15px;
              text-align: center;
              box-shadow: 0 4px 15px rgba(24, 59, 86, 0.06);",
                        icon("lock",
                             style = "font-size: 30px;
                           color: #183B56;
                           margin-bottom: 10px;"),
                        
                        tags$h2("Consulta de Credenciamento",
                                style = "color: #183B56;
                      font-size: 25px;
                      font-weight: 600;
                      margin-bottom: 8px;"),
                        passwordInput(inputId = "senha",
                                      label = "Digite sua senha de acesso:",
                                      placeholder = "Senha"),
                        
                        actionButton(inputId = "entrar_sistema",
                                     label = "Entrar",
                                     class = "btn-primary w-100"
                        )
               )
      )
    )
  })
  
  
  
  # Reatividade para Senha correta e incorreta
  observeEvent(input$entrar_sistema, {
    if (identical(input$senha, senha_correta)) {
      autenticado(TRUE)
    } else {
      showNotification(
        "Senha incorreta. Tente novamente.",
        type = "error"
      )
    }
  })
  
  # Objeto que armazena dados lidos no lattes (reatividade que começa vazio)
  dados_publicacoes <- reactiveVal(NULL)
  
  # Controla o final da consulta (reatividade começa no FALSE)
  consulta_realizada <- reactiveVal(FALSE)
  
  #Reatividade para publicação da nota
  resultado_avaliacao <- reactiveVal(NULL)
  
  
  # NAVEGAÇÃO ENTRE AS ABAS
  
  observeEvent(input$entrar, {
    updateNavbarPage(
      session,
      inputId = "pagina",
      selected = "consulta"
    )
    
  })
  
  
  
  #INSTRUÇÕES DE UPLOAD
  
  observeEvent(input$ajuda_arquivo, {
    req(autenticado())
    
    showModal(
      modalDialog(
        title = "Ajuda: como enviar meu currículo?",
        size = "m",
        easyClose = TRUE,
        
        tags$p("Siga estas etapas para preparar o arquivo do seu Currículo Lattes:"),
        tags$ol(
          tags$li("Acesse seu Currículo Lattes no navegador."),
          tags$li("No navegador, escolha a opção Salvar página como (ou pressione Ctrl + S)."),
          tags$li("Salve a página no formato HTML, mantendo também a pasta de arquivos criada pelo navegador (geralmente terminada em _files)."),
          tags$li("Selecione o arquivo HTML e a pasta _files e compacte os dois juntos em um único arquivo ZIP."),
          tags$li("Volte ao aplicativo, selecione o arquivo ZIP e clique em Consultar pontuação.")
        ),
        tags$p(
          "Importante: não envie somente a pasta _files. O arquivo ZIP precisa conter o arquivo HTML.",
          style = "font-weight: 600;"
        ),
        tags$hr(),
        tags$p("Se preferir, consulte o tutorial ilustrado passo a passo:"),
        downloadButton(
          "baixar_tutorial",
          "Baixar tutorial ilustrado (PDF)",
          class = "btn-outline-primary w-100"
        ),
        
        footer = modalButton("Fechar")
      )
    )
  })
  
  # Download the illustrated Lattes tutorial
  output$baixar_tutorial <- downloadHandler(
    
    filename = function() {
      "Guia_Unicamp_IMECC_Lattes.pdf"
    },
    
    content = function(file) {
      file.copy(
        "www/guia_unicamp_imecc_classificacao_lattes.pdf",
        file
      )
    },
    
    contentType = "application/pdf"
  )
  
  
  
  #Processamento do arquivo .zip
  
  observeEvent(input$consultar, { #começa no botão "consultar"
    #verificações iniciais
    req(autenticado())
    req(input$arquivo_lattes)
    
    #Limparesultados anteriores
    consulta_realizada(FALSE)
    dados_publicacoes(NULL)
    resultado_avaliacao(NULL)
    
    tryCatch({ 
      
      #extrai publicações do lattes
      resultado <- processar_zip( 
        input$arquivo_lattes$datapath
      )
      
      #prepara dados das publicações
      artigos_lattes <- resultado |>
        mutate(
          across(
            c(autores, titulo, periodico, doi, issn),
            ~ trimws(as.character(.x))
          )
        )
      
      
      # Check the structure of the SJR tables
      print(DBI::dbGetQuery(
        con,
        "PRAGMA table_info(sjr_geral_issn)"
      ))
      
      print(DBI::dbGetQuery(
        con,
        "PRAGMA table_info(sjr_matematica_issn)"
      ))
      dados_publicacoes(artigos_lattes)
      consulta_realizada(TRUE)
      
      
      #cria uma tabela temporaria SQL
      DBI::dbWriteTable(
        con,
        "artigos_lattes",
        publicacoes_periodo(),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )
      
      #checa os numeros das publicações
      print(
        DBI::dbGetQuery(
          con,
          "
    SELECT COUNT(*) AS total
    FROM artigos_lattes
    "
        )
      )
      
      #coombina com os dados da tabela de notas gerais
      resultado_sjr <- DBI::dbGetQuery(
        con,
        "
  SELECT
    a.autores,
    a.titulo,
    a.periodico,
    a.ano,
    a.issn,

    -- General SJR: ISSN first, title as fallback
    COALESCE(
      (
        SELECT MAX(g.sjr_geral)
        FROM sjr_geral_issn AS g
        WHERE TRIM(g.Issn) = TRIM(a.issn)
      ),
      (
        SELECT MAX(g.sjr_geral)
        FROM sjr_geral_issn AS g
        WHERE UPPER(TRIM(g.Title)) = UPPER(TRIM(a.periodico))
      )
    ) AS sjr_geral,

    -- Mathematics SJR: ISSN first, title as fallback
    COALESCE(
      (
        SELECT MAX(m.SJR_geral)
        FROM sjr_matematica_issn AS m
        WHERE TRIM(m.Issn) = TRIM(a.issn)
      ),
      (
        SELECT MAX(m.SJR_geral)
        FROM sjr_matematica_issn AS m
        WHERE UPPER(TRIM(m.Title)) = UPPER(TRIM(a.periodico))
      )
    ) AS sjr_matematica

  FROM artigos_lattes AS a
  "
      )
      
      print(resultado_sjr)
      
      # Calculate the sum of the four highest SJR scores
      calcular_soma_top4 <- function(dados, coluna) {
        
        notas <- dados[[coluna]]
        
        notas_validas <- notas[
          !is.na(notas) & notas >= 0.25
        ]
        
        notas_ordenadas <- sort(
          notas_validas,
          decreasing = TRUE
        )
        
        sum(head(notas_ordenadas, 4))
      }
      
      # Calculate general and Mathematics scores
      nota_geral_calculada <- calcular_soma_top4(
        resultado_sjr,
        "sjr_geral"
      )
      
      nota_matematica_calculada <- calcular_soma_top4(
        resultado_sjr,
        "sjr_matematica"
      )
      
      # Check credentialing eligibility
      credenciamento_apto <- nota_geral_calculada > 1.25
      
      #Calcula os resumos
      total_extraidos <- nrow(artigos_lattes)
      total_periodo <- nrow(resultado_sjr)
      total_localizados <- sum(
        !is.na(resultado_sjr$sjr_geral)
      )
      total_nao_localizados <- sum(
        is.na(resultado_sjr$sjr_geral)
      )
      
      # Store the evaluation results
      resultado_avaliacao(
        list(
          artigos = resultado_sjr,
          nota_geral = nota_geral_calculada,
          nota_matematica = nota_matematica_calculada,
          apto = credenciamento_apto,
          
          total_extraidos = total_extraidos,
          total_periodo = total_periodo,
          total_localizados = total_localizados,
          total_nao_localizados = total_nao_localizados
        )
      )
      
      # Display results in the Console
      print(nota_geral_calculada)
      print(nota_matematica_calculada)
      print(credenciamento_apto)
      
      
      
      
      # Check whether the ISSNs exist in the SJR table
      teste_issn <- DBI::dbGetQuery(
        con,
        "
  SELECT *
  FROM sjr_geral_issn
  WHERE Issn IN (
    '19845146',
    '16790731',
    '15372707',
    '1099131X',
    '24523062'
  )
  "
      )
      
      print(teste_issn)
      
      
      # Search for Journal of Forecasting by title
      teste_titulo <- DBI::dbGetQuery(
        con,
        "
  SELECT
    Title,
    Issn,
    sjr_geral
  FROM sjr_geral_issn
  WHERE UPPER(Title) LIKE '%JOURNAL OF FORECASTING%'
  "
      )
      
      print(teste_titulo)
      
      
      # Search for Brazilian Finance Review by title
      teste_revista <- DBI::dbGetQuery(
        con,
        "
  SELECT
    Title,
    Issn,
    sjr_geral
  FROM sjr_geral_issn
  WHERE
    UPPER(Title) LIKE '%BRAZILIAN FINANCE%'
    OR UPPER(Title) LIKE '%REVISTA BRASILEIRA DE FINANCAS%'
  "
      )
      
      print(teste_revista)
      
      
      # Quantidade de artigos por ano
      print(
        publicacoes_periodo() |>
          count(ano, sort = TRUE)
      )
      
      
      showNotification("Currículo processado com sucesso!",
                       type = "message")
      
      #se ocorrer erro, exibe a mensagem
    }, error = function(e) {
      showNotification(
        paste("Erro ao processar o arquivo:", e$message),
        type = "error",
        duration = NULL
      )
    })
  })
  
  
  
  
  # CALCULO DO PERIODO DE AVALIAÇÃO
  
  periodo_avaliacao <- reactive({
    
    anos <- 4
    
    if (isTRUE(input$licenca_parental)) {
      anos <- anos + 2
    }
    
    if (isTRUE(input$pcd)) {
      anos <- anos + 2
    }
    
    if (isTRUE(input$medica)) {
      
      meses <- input$tempo_saude_meses
      
      req(!is.null(meses), meses >= 0)
      
      anos <- anos + meses / 12
    }
    
    anos
  })
  
  #Filtro para periodo de avaliação
  publicacoes_periodo <- reactive({
    
    req(consulta_realizada())
    
    artigos <- dados_publicacoes()
    
    req(!is.null(artigos))
    
    # Get the current reference date
    data_referencia <- Sys.Date()
    
    # Calculate the total evaluation period in months
    total_meses <- round(periodo_avaliacao() * 12)
    
    intervalo <- lubridate::period(months = -total_meses)
    
    data_inicial <- lubridate::add_with_rollback(
      data_referencia,
      intervalo
    )
    
    # Extract calendar years
    ano_referencia <- as.integer(format(data_referencia, "%Y"))
    ano_inicial <- as.integer(format(data_inicial, "%Y"))
    
    # Filter publications
    artigos_filtrados <- artigos %>%
      filter(
        !is.na(ano),
        ano >= ano_inicial,
        ano < ano_referencia
      ) %>%
      arrange(desc(ano))
    
    return(artigos_filtrados)
    
  })
  
  
  
  
  #APRESENTA RESULTADOS
  
  output$periodo_resultado <- renderText({
    req(consulta_realizada())
    paste("Período de avaliação:",
          format(periodo_avaliacao(), decimal.mark = ","),
          "anos")
  })
  
  
  
  
  # NOTA GERAL
  output$nota_geral <- renderText({
    
    req(resultado_avaliacao())
    
    format(
      resultado_avaliacao()$nota_geral,
      nsmall = 4,
      decimal.mark = ","
    )
  })
  
  
  # nota matematica
  output$nota_matematica <- renderText({
    
    req(resultado_avaliacao())
    
    format(
      resultado_avaliacao()$nota_matematica,
      nsmall = 4,
      decimal.mark = ","
    )
  })
  
  # Publication summary outputs
  
  output$total_extraidos <- renderText({
    req(resultado_avaliacao())
    
    resultado_avaliacao()$total_extraidos
  })
  
  output$total_periodo <- renderText({
    req(resultado_avaliacao())
    
    resultado_avaliacao()$total_periodo
  })
  
  output$total_localizados <- renderText({
    req(resultado_avaliacao())
    
    resultado_avaliacao()$total_localizados
  })
  
  output$total_nao_localizados <- renderText({
    req(resultado_avaliacao())
    
    resultado_avaliacao()$total_nao_localizados
  })
  
  
  #STATUS DO CREDENDIAMENTO
  
  output$status_credenciamento <- renderUI({
    
    req(resultado_avaliacao())
    
    if (resultado_avaliacao()$apto) {
      
      div(
        class = "eligibility-status",
        style = "font-size: 16px; color: #198754;",
        icon("check-circle"),
        paste(
          "Apto ao credenciamento.",
          "Nota geral:",
          format(
            resultado_avaliacao()$nota_geral,
            nsmall = 4,
            decimal.mark = ","
          )
        )
      )
      
    } else {
      
      div(
        class = "eligibility-status",
        style = "font-size: 16px; color: #B45309;",
        icon("alert-circle"),
        paste(
          "Não apto ao credenciamento.",
          "Nota geral:",
          format(
            resultado_avaliacao()$nota_geral,
            nsmall = 4,
            decimal.mark = ","
          )
        )
      )
    }
  })
  
  
  
  
  # STATUS DE UPLOAD
  
  output$status_upload <- renderText({
    if (is.null(input$arquivo_lattes)) {
      return("Nenhum arquivo enviado.")
    }
    
    if (consulta_realizada()) {
      return("Arquivo processado com sucesso.")
    }
    "Arquivo selecionado. Clique em Consultar pontuação."
  })
  
  
  
  #top 4 artigos (melhores notas)
  
  output$tabela_top4 <- renderTable({
    
    req(resultado_avaliacao())
    
    resultado_avaliacao()$artigos |>
      filter(
        !is.na(sjr_geral),
        sjr_geral >= 0.25
      ) |>
      arrange(desc(sjr_geral)) |>
      slice_head(n = 4) |>
      select(
        autores,
        titulo,
        periodico,
        ano,
        sjr_geral
      )
    
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
  
  
  
  # LISTA COMPLETA DE PUBLICAÇÕES POR ORDEM DECRESCENTE DE NOTAS
  
  # Display all publications within the evaluation period
  output$tabela_artigos <- renderTable({
    
    req(resultado_avaliacao())
    
    resultado_avaliacao()$artigos |>
      mutate(
        situacao = if_else(
          is.na(sjr_geral),
          "Não localizado na base geral",
          "Localizado na base geral"
        )
      ) |>
      arrange(desc(sjr_geral), desc(ano)) |>
      select(
        autores,
        titulo,
        periodico,
        ano,
        issn,
        sjr_geral,
        sjr_matematica,
        situacao
      )
    
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
  
}
# Roda o APP
shinyApp(ui = ui, server = server)