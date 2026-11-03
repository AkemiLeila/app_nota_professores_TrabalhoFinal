#install.packages("bslib")
#install.packages("rvest")
library(rvest)
library(dplyr)
library(stringr)
library(shiny)
library(bslib)

# Interface do usuário
ui <- navbarPage(
  
  title = "Classifica Acadêmico",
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
  
  # Custom CSS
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
  ")),
  
##### APRESENTAÇÃO #####

  tabPanel(
    "Apresentação",
    value = "inicio",
    
    fluidPage(
      div(
        class = "hero",
        h1("Classifica Acadêmico"),
        p("Uma plataforma para consulta e classificação ",
          "da produção científica de professores."),
        br(),
        p("Consulte suas publicações, acompanhe suas ",
          "pontuações e conheça seu desempenho acadêmico ",
          "nos últimos quatro anos."),
        br(),
        actionButton(
          inputId = "entrar",
          label = "Acessar plataforma",
          class = "btn-light btn-lg"
        )
      ),
      
      fluidRow(
        column(
          4,
          h4("Consulta acadêmica"),
          p("Identifique seus artigos a partir do Currículo Lattes.")
        ),
        
        column(
          4,
          h4("Pontuação"),
          p("Visualize suas notas gerais e na área de Matemática.")
        ),
        
        column(
          4,
          h4("Classificação"),
          p("Consulte seus artigos organizados por pontuação.")
        )
      )
    )
  ),
  
#####  CONSULTA #####

  tabPanel(
    "Consulta",
    value = "consulta",
      fluidPage(
      br(),
      h2(
        "Consulta de produção científica",
        class = "section-title"
      ),
      p(
        "Informe seus dados para consultar sua classificação."
      ),
      br(),
      fluidRow(
        
        # LEFT SIDEBAR: USER INFORMATION
        column(
          width = 3,
          div(
            class = "sidebar-box",
            h4("Identificação"),
            textInput(
              inputId = "lattes",
              label = "Link do Currículo Lattes",
              placeholder = "https://lattes.cnpq.br/..."
            ),
            hr(),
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
           checkboxInput(
              inputId = "pcd",
              label = "Tem filha com deficiência (PCD)?",
              value = FALSE
            ),
            br(),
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
                p("Pontuação em todas as áreas")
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
                p("Pontuação exclusiva da área de Matemática")
              )
            )
          ),
          br(),
          h4("Artigos classificados"),
          p(
            "Publicações organizadas em ordem decrescente de nota."
          ),
          div(
            class = "result-card",
            tableOutput("tabela_artigos")
          )
        )
      )
    )
  )
)

#### LOGÍCA INTERNA ####

server <- function(input, output, session) {
  
  # Navigate to the consultation page
  observeEvent(input$entrar, {
    updateNavbarPage(
      session,
      inputId = "pagina",
      selected = "consulta"
    )
  })
  
  # Display example results after clicking the button
  consulta_realizada <- reactiveVal(FALSE)
  
  observeEvent(input$consultar, {
    consulta_realizada(TRUE)
  })
  
  # Display the overall score
  output$nota_geral <- renderText({
    
    req(consulta_realizada())
    
    "850,00"
  })
  
  # Display the Mathematics score
  output$nota_matematica <- renderText({
    
    req(consulta_realizada())
    
    "320,00"
  })
  
  # Example article classification
  output$tabela_artigos <- renderTable({
    
    req(consulta_realizada())
    
    data.frame(
      Artigo = c(
        "Artigo A - Exemplo",
        "Artigo B - Exemplo",
        "Artigo C - Exemplo"
      ),
      
      Area = c(
        "Matemática",
        "Educação",
        "Matemática"
      ),
      
      Nota = c(
        100,
        85,
        75
      )
    )
    
  }, striped = TRUE, bordered = FALSE, hover = TRUE)
  
}

# Run the application
shinyApp(ui = ui, server = server)