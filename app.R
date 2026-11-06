# Load required packages
library(shiny)
library(bslib)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(tibble)

# Load Lattes processing functions
source("funcoes_lattes.R")
source("processar_zip.R")
# Interface do usuário
ui <- navbarPage(
  
  title = "Classificação Acadêmica",
  id = "pagina",
  
  # Visual,cores
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#183B56",
    secondary = "#6C8293",
    bg = "#F7F9FB",
    fg = "#263746"
  ),
  
  # Diagramação em CSS
  header = tags$style(HTML("
    .navbar {
      padding: 12px 25px;
    }
    
    .hero {
      background-color: #183B56;
      color: white;
      padding: 65px 45px;
      border-radius: 15px;
      margin-top: 30px;
      margin-bottom: 30px;
    }
    
    .hero h1 {
      font-size: 38px;
      font-weight: bold;
    }
    
    .hero p {
      font-size: 17px;
      color: #D6E5EF;
    }
    
    .section-title {
      color: #183B56;
      font-weight: bold;
      margin-bottom: 20px;
    }
    
    .result-card {
      background-color: white;
      padding: 22px;
      border-radius: 12px;
      border: 1px solid #E1E8ED;
      margin-bottom: 15px;
    }
    
    .score {
      font-size: 32px;
      font-weight: bold;
      color: #183B56;
    }
    
    .sidebar-box {
      background-color: white;
      padding: 22px;
      border-radius: 12px;
      border: 1px solid #E1E8ED;
    }
    
    .btn-primary {
      background-color: #183B56;
      border-color: #183B56;
    }
    
    .eligibility-card {
  background-color: white;
  padding: 25px;
  border-radius: 12px;
  border: 1px solid #E1E8ED;
  margin-top: 15px;
  margin-bottom: 25px;
}

.eligibility-title {
  color: #183B56;
  font-weight: bold;
  margin-bottom: 15px;
}

.eligibility-status {
  font-size: 28px;
  font-weight: bold;
  margin-bottom: 10px;
}

.eligibility-rule {
  background-color: #F7F9FB;
  padding: 10px 15px;
  border-radius: 8px;
  margin-top: 10px;
}

.eligibility-rule h6 {
  font-weight: bold;
  color: #183B56;
  margin-bottom: 5px;
}

.eligibility-rule p {
  font-size: 13px;
  margin-bottom: 5px;
}

.eligibility-rule small {
  font-size: 11px;
  color: #6C8293;
}
    /* Compact layout */
    body {
      font-size: 14px;
    }

    /* Main titles */
    h1 {
      font-size: 30px !important;
    }

    h2 {
      font-size: 23px !important;
    }

    h3 {
      font-size: 19px !important;
    }

    h4 {
      font-size: 17px !important;
    }

    /* Sidebar spacing */
    .sidebar-box {
      padding: 15px;
    }

    .form-group {
      margin-bottom: 8px !important;
    }

    .control-label {
      font-size: 13px;
      margin-bottom: 3px;
    }

    .checkbox {
      margin-top: 4px;
      margin-bottom: 4px;
    }

    /* Input fields */
    .form-control {
      min-height: 32px;
      padding: 4px 8px;
      font-size: 13px;
    }

    /* Buttons */
    .btn {
      padding: 5px 9px;
      font-size: 13px;
    }

    /* Result cards */
    .result-card {
      padding: 16px;
    }

    .score {
      font-size: 27px;
    }

    /* Evaluation period */
    .eligibility-card {
      padding: 16px;
      margin-top: 10px;
      margin-bottom: 15px;
    }

    .eligibility-status {
      font-size: 22px;
    }
  ")),
  
##### APRESENTAÇÃO #####

  tabPanel(
    "Apresentação",
    value = "inicio",
    
    fluidPage(
      div(
        class = "hero",
        h1("Dados para Credenciamento"),
        p("Consulta de artigos com as maiores notas",
          "nos últimos quatro anos"),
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

  tabPanel(
    "Consulta",
    value = "consulta",
      fluidPage(
      h2(
        "Consulta de produção científica",
        class = "section-title"
      ),
      p(
        "Informe seus dados para consultar sua classificação."
      ),
      fluidRow(
        
        # Barra lateral com opções
        column(
          width = 3,
          div(
            class = "sidebar-box",
            h4("Identificação"),
            
            # Upload the Lattes ZIP file
            fileInput(
              inputId = "arquivo_lattes",
              label = "Envie seu currículo Lattes compactado",
              accept = ".zip",
              placeholder = "Nenhum arquivo selecionado",
              buttonLabel = "Selecionar arquivo"
            ),
            
            helpText(
              "Envie um arquivo ZIP contendo um único arquivo HTML do currículo Lattes."
            ),
            
            textOutput("status_upload"),
            
            # Botão de instruções
            actionButton(
              inputId = "ajuda_arquivo",
              label = tagList(
                icon("circle-question"),
                " Como obter meu arquivo?"
              ),
              class = "btn-outline-primary w-100"
            ),
            
            hr(),
            #acrescimo no tempo de avaliação
            h4("Informações complementares"),
            checkboxInput(
              inputId = "maternidade",
              label = "Teve licença-maternidade?",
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
              label = "Tem filho(a) com deficiência (PCD)?",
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
        
        # AREA CENTRAL CO RESULTADOS
        column(
          width = 9,
          h4("Resultado da classificação"),
          fluidRow(
            column(
              width = 6,
              div(
                class = "result-card",
                h5("Nota total geral"),
                div(
                  class = "score",
                  textOutput("nota_geral", inline = TRUE)
                ),
                p("Pontuação Geral")
              )
            ),
            column(
              width = 6,
              div(
                class = "result-card",
                h5("Nota em Matemática"),
                div(
                  class = "score",
                  textOutput("nota_matematica", inline = TRUE)
                ),
                p("Pontuação na Área de Matemática")
              )
            )
          ),
        
          
          div(
            class = "eligibility-rule",
            uiOutput("status_credenciamento"),
            
            textOutput("periodo_resultado"),
            
            hr(),
            h6("Critérios de Pontuação"),
            
            p(
              "Pontuação mínima de 1,25, considerando até
    quatro artigos dos últimos quatro anos."
            ),
            
            withMathJax(
              helpText(
                "$$\\sum_{i=1}^{4}p_i I(p_i \\geq 0,25) \\geq 1,25$$"
              )
            ),
            
            tags$small(
              "São considerados apenas periódicos indexados no SJR
    com pontuação igual ou superior a 0,25."
            )
          )
          )
      )
    )
  ),

##### ARTIGOS #####

tabPanel(
  "Artigos",
  value = "artigos",
  
  fluidPage(
    
    br(),
    
    h2(
      "Produção científica",
      class = "section-title"
    ),
    
    p(
      "Consulte suas publicações e confira os critérios
      de pontuação utilizados no credenciamento."
    ),
    
    br(),
    
    # DESTAQUE DOS QUATRO MELHORES ARTIGOS
    
    div(
      class = "result-card",
      
      h4(
        "Artigos em destaque",
        class = "section-title"
      ),
      
      p(
        "Os quatro artigos com as maiores pontuações
        na avaliação."
      ),
      
      tableOutput("tabela_top4")
    ),
    
    br(),
    
    # LISTA COMPLETA
    
    div(
      class = "result-card",
      
      h4(
        "Todas as publicações",
        class = "section-title"
      ),
      
      p(
        "Relação completa dos artigos identificados
        no arquivo enviado."
      ),
      
      tableOutput("tabela_artigos")
    )
    
  )
)
)

#### LOGÍCA INTERNA ####

server <- function(input, output, session) {
  
  # Store uploaded publication data
  dados_publicacoes <- reactiveVal(NULL)
  
  # Control whether a consultation was completed
  consulta_realizada <- reactiveVal(FALSE)
  
  # ==========================================
  # 1. NAVIGATION BETWEEN TABS
  # ==========================================
  
  observeEvent(input$entrar, {
    
    updateNavbarPage(
      session,
      inputId = "pagina",
      selected = "consulta"
    )
    
  })
  
  # ==========================================
  # 2. UPLOAD INSTRUCTIONS
  # ==========================================
  
  observeEvent(input$ajuda_arquivo, {
    
    showModal(
      modalDialog(
        title = "Como obter seu arquivo?",
        
        "Salve seu currículo Lattes em formato HTML e compacte esse arquivo em ZIP antes de enviá-lo.",
        
        footer = modalButton("Entendi"),
        easyClose = TRUE
      )
    )
    
  })
  
  # ==========================================
  # 3. PROCESS THE UPLOADED ZIP
  # ==========================================
  
  observeEvent(input$consultar, {
    
    req(input$arquivo_lattes)
    
    consulta_realizada(FALSE)
    dados_publicacoes(NULL)
    
    tryCatch({
      
      # Process the uploaded ZIP file
      resultado <- processar_zip(
        input$arquivo_lattes$datapath
      )
      
      # Store extracted publications
      dados_publicacoes(resultado)
      
      consulta_realizada(TRUE)
      
      showNotification(
        "Currículo processado com sucesso!",
        type = "message"
      )
      
    }, error = function(e) {
      
      showNotification(
        paste("Erro ao processar o arquivo:", e$message),
        type = "error",
        duration = NULL
      )
      
    })
    
  })
  
  # ==========================================
  # 4. EVALUATION PERIOD
  # ==========================================
  
  periodo_avaliacao <- reactive({
    
    anos <- 4
    
    if (isTRUE(input$maternidade)) {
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
  
  output$periodo_resultado <- renderText({
    
    req(consulta_realizada())
    
    paste(
      "Período de avaliação:",
      format(periodo_avaliacao(), decimal.mark = ","),
      "anos"
    )
    
  })
  
  # ==========================================
  # 5. GENERAL SCORE - TEMPORARY EXAMPLE
  # ==========================================
  
  output$nota_geral <- renderText({
    
    req(consulta_realizada())
    
    "Aguardando cálculo"
    
  })
  
  # ==========================================
  # 6. MATHEMATICS SCORE - TEMPORARY EXAMPLE
  # ==========================================
  
  output$nota_matematica <- renderText({
    
    req(consulta_realizada())
    
    "Aguardando cálculo"
    
  })
  
  # ==========================================
  # 7. CREDENTIALING STATUS
  # ==========================================
  
  output$status_credenciamento <- renderUI({
    
    req(consulta_realizada())
    
    div(
      class = "eligibility-status",
      style = "font-size: 16px; color: #6C8293;",
      
      icon("clock"),
      " Publicações extraídas. Pontuação ainda não calculada."
      
    )
    
  })
  
  # ==========================================
  # 8. UPLOAD STATUS
  # ==========================================
  
  output$status_upload <- renderText({
    
    if (is.null(input$arquivo_lattes)) {
      return("Nenhum arquivo enviado.")
    }
    
    if (consulta_realizada()) {
      return("Arquivo processado com sucesso.")
    }
    
    "Arquivo selecionado. Clique em Consultar pontuação."
    
  })
  
  # ==========================================
  # 9. FOUR MOST RECENT PUBLICATIONS
  # ==========================================
  
  output$tabela_top4 <- renderTable({
    
    req(consulta_realizada())
    
    dados_publicacoes() |>
      arrange(desc(ano)) |>
      slice_head(n = 4) |>
      select(autores, titulo, periodico, ano)
    
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
  
  # ==========================================
  # 10. COMPLETE PUBLICATION LIST
  # ==========================================
  
  output$tabela_artigos <- renderTable({
    
    req(consulta_realizada())
    
    dados_publicacoes() |>
      select(
        autores,
        titulo,
        periodico,
        volume,
        pagina,
        ano,
        doi,
        issn
      )
    
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
  
}


# Roda o APP
shinyApp(ui = ui, server = server)