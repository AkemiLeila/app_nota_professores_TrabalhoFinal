#Pacotes
library(shiny)
library(bslib)
library(rvest)
library(xml2)
library(dplyr)
library(stringr)
library(tibble)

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
  header = tags$link(
    rel = "stylesheet",
    type = "text/css",
    href = "estilo.css"
  ),
  
##### PAGINA DE APRESENTAÇÃO #####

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
            
            
            textOutput("status_upload"),
            
            # Botão de instruções
            actionButton(
              inputId = "ajuda_arquivo",
              label = tagList(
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
        # AREA CENTRAL COM OS RESULTADOS
        column(
          width = 9,
          
          h4("Resultado da classificação"),
          
          # Cards das notas
          fluidRow(
            
            column(
              width = 6,
              
              div(
                class = "metric-card",
                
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
                class = "metric-card",
                
                h5("Nota em Matemática"),
                
                div(
                  class = "score",
                  textOutput("nota_matematica", inline = TRUE)
                ),
                
                p("Pontuação na Área de Matemática")
              )
            )
          ),
          
          # Card do período de avaliação
          div(
            class = "period-card",
            
            h5("Período de avaliação"),
            
            div(
              class = "period-value",
              textOutput("periodo_resultado", inline = TRUE)
            ),
            
            hr(),
            
            uiOutput("status_credenciamento")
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
    
    # DESTAQUE DOS QUATRO MELHORES ARTIGOS
    
    div(
      class = "result-card",
      
      h4(
        "Artigos em destaque",
        class = "section-title"
      ),
      
      p(
        "Os quatro artigos com as maiores pontuações
        na sua avaliação foram:."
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
),


)

# Main application container
ui <- fluidPage(
  theme = tema_app,
  uiOutput("conteudo")
  
)

#### LOGÍCA INTERNA ####

server <- function(input, output, session) {
  
  # Access password
  senha_correta <- "Professor2026"
  
  # Control user authentication
  autenticado <- reactiveVal(FALSE)
  
  # Display login screen or main application
  output$conteudo <- renderUI({
    
    if (isTRUE(autenticado())) {
      
      return(ui_principal)
      
    }
    
    fluidPage(
      
      tags$div(
        style = "
      min-height: 90vh;
      display: flex;
      justify-content: center;
      align-items: center;
      padding: 20px;
    ",
        
        tags$div(
          style = "
        width: 100%;
        max-width: 360px;
        padding: 28px;
        background-color: white;
        border: 1px solid #E1E8ED;
        border-radius: 15px;
        text-align: center;
        box-shadow: 0 4px 15px rgba(24, 59, 86, 0.06);
      ",
          
          icon(
            "lock",
            style = "
          font-size: 30px;
          color: #183B56;
          margin-bottom: 10px;
        "
          ),
          
          tags$h2(
            "Classificação Acadêmica",
            style = "
          color: #183B56;
          font-size: 25px;
          font-weight: 600;
          margin-bottom: 8px;
        "
          ),
          
          tags$p(
            "Acesso restrito aos professores.",
            style = "
          color: #6C8293;
          font-size: 14px;
          margin-bottom: 22px;
        "
          ),
          
          passwordInput(
            inputId = "senha",
            label = "Digite sua senha de acesso:",
            placeholder = "Senha"
          ),
          
          actionButton(
            inputId = "entrar_sistema",
            label = "Entrar",
            class = "btn-primary w-100"
          )
        )
      )
    )
  })
  
  # Check access password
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
  
      req(autenticado())
    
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
    
    req(autenticado())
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