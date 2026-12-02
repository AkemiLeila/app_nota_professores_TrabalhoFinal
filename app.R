# Pacotes utilizados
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

# Conexão com o banco de dados
con <- dbConnect( SQLite(), "database/classificacao.sqlite")


# Base de pontuação geral
sjr_geral <- read_excel(
  "dados/Tabela_Nota-Geral.xlsx"
)

# Base de pontuação em Matemática
sjr_matematica <- read_excel(
  "dados/Mathematics_area.xlsx"
)

# Separa os ISSNs para deixar um por linha
sjr_matematica_issn <- sjr_matematica |>
  tidyr::separate_rows(Issn, sep = ",") |>
  mutate(
    Issn = toupper(gsub("[^[:alnum:]]", "", trimws(Issn)))
  )
# Salva a base de Matemática no banco de dados
DBI::dbWriteTable(
  con,
  "sjr_matematica_issn",
  sjr_matematica_issn,
  overwrite = TRUE,
  row.names = FALSE
)

# Padroniza os nomes das colunas de pontuação
sjr_geral <- sjr_geral |>
  rename(sjr_geral = SJR_final)

sjr_matematica <- sjr_matematica |>
  rename(sjr_matematica = SJR_geral)

# Separa os ISSNs da base geral
sjr_geral_issn <- sjr_geral |>
  tidyr::separate_rows(Issn, sep = ",") |>
  mutate(
    Issn = toupper(gsub("[^[:alnum:]]", "", trimws(Issn)))
  )

# Salva a base geral com os ISSNs separados
DBI::dbWriteTable(
  con,
  "sjr_geral_issn",
  sjr_geral_issn,
  overwrite = TRUE,
  row.names = FALSE
)


# Cria as tabelas originais caso ainda não existam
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




# Carrega as funções de leitura do Currículo Lattes
source("funcoes_lattes.R")
source("processar_zip.R")

# Tema visual do aplicativo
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
  
  
  # Carrega o arquivo de estilos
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
  
  # Página inicial
  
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
  
  # Página de consulta
  
  tabPanel( "Consulta",
            value = "consulta",
            fluidPage(
              h2("Consulta de produção científica",
                 class = "section-title"),
              p("Informe seus dados para consultar sua classificação."),
              
              fluidRow(
                
                # Opções da consulta
                column(
                  width = 3,
                  div(
                    class = "sidebar-box",
                    h4("Identificação"),
                    
                    # Recebe o arquivo ZIP do Currículo Lattes
                    fileInput(
                      inputId = "arquivo_lattes",
                      label = "Envie seu currículo Lattes compactado",
                      accept = ".zip",
                      placeholder = "Nenhum arquivo selecionado",
                      buttonLabel = "Selecionar arquivo"
                    ),
                    
                    
                    textOutput("status_upload"),
                    
                    # Ajuda para preparar e enviar o currículo
                    actionButton(
                      inputId = "ajuda_arquivo",
                      label = "Ajuda: como enviar meu currículo?",
                      class = "btn-outline-primary w-100"
                    ),
                    
                    hr(),
                    # Informações que ampliam o período de avaliação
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
                    
                    
                    # Botão para iniciar a consulta
                    actionButton(
                      inputId = "consultar",
                      label = "Consultar pontuação",
                      class = "btn-primary w-100"
                    )
                  )
                ),
                
                
                
                # Resultados da consulta
                column(
                  width = 9,
                  
                  h4("Resultado da classificação"),
                  
                  # Notas calculadas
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
                  
                  # Período considerado e situação do credenciamento
                  div(class = "period-card",
                      h5("Período de avaliação"),
                      div(class = "period-value", textOutput("periodo_resultado", inline = TRUE)),
                      hr(),
                      uiOutput("status_credenciamento")
                  ),
                  
                  
                  
                  # Resumo das publicações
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
  
  # Página com a relação de artigos
  
  tabPanel( "Artigos",
            value = "artigos",
            
            fluidPage(
              
              # Destaque para os quatro artigos com maiores notas
              div(class = "result-card",
                  h4("Artigos em destaque",
                     class = "section-title"),
                  p("Até quatro artigos com as maiores pontuações na sua avaliação foram:"),
                  tableOutput("tabela_top4")),
              br(),
              
              # Relação completa das publicações
              
              div(class = "result-card",
                  h4("Todas as publicações",
                     class = "section-title"),
                  p("Relação completa dos artigos identificados no arquivo enviado."),
                  tableOutput("tabela_artigos")
              )
              
            )
  ),
  
  
)

# Estrutura principal do aplicativo
ui <- fluidPage(
  theme = tema_app,
  uiOutput("conteudo")
  
)



#### LOGÍCA INTERNA ####

server <- function(input, output, session) {
  
  # Senha de acesso
  senha_correta <- "Professor2026"
  
  # Controle de acesso
  autenticado <- reactiveVal(FALSE)
  
  # Exibe o aplicativo após a autenticação
  output$conteudo <- renderUI({
    if (isTRUE(autenticado())) {
      return(ui_principal)
    }
    
    
    # Tela de acesso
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
  
  
  
  # Verifica a senha informada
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
  
  # Armazena as publicações extraídas do currículo
  dados_publicacoes <- reactiveVal(NULL)
  
  # Indica se a consulta foi concluída
  consulta_realizada <- reactiveVal(FALSE)
  
  # Armazena os resultados da avaliação
  resultado_avaliacao <- reactiveVal(NULL)
  
  
  # Navegação entre as abas
  
  observeEvent(input$entrar, {
    updateNavbarPage(
      session,
      inputId = "pagina",
      selected = "consulta"
    )
    
  })
  
  
  
  # Instruções para envio do currículo
  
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
  
  # Disponibiliza o tutorial ilustrado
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
  
  
  
  # Processa o arquivo ZIP enviado
  observeEvent(input$consultar, {
    
    # Confere o acesso e o arquivo enviado
    req(autenticado())
    req(input$arquivo_lattes)
    
    # Limpa os resultados da consulta anterior
    consulta_realizada(FALSE)
    dados_publicacoes(NULL)
    resultado_avaliacao(NULL)
    
    tryCatch({
      
      # Extrai as publicações do Currículo Lattes
      resultado <- processar_zip(
        input$arquivo_lattes$datapath
      )
      
      # Padroniza os dados extraídos
      artigos_lattes <- resultado |>
        mutate(
          across(
            c(autores, titulo, periodico, doi, issn),
            ~ trimws(as.character(.x))
          ),
          issn = toupper(gsub("[^[:alnum:]]", "", issn)),
          periodico = if_else(
            grepl("REVISTA BRASILEIRA DE FINANÇAS", toupper(periodico)),
            "REVISTA BRASILEIRA DE FINANÇAS",
            periodico
          )
        )
      
      dados_publicacoes(artigos_lattes)
      consulta_realizada(TRUE)
      
      # Cria uma tabela temporária com os artigos do período
      DBI::dbWriteTable(
        con,
        "artigos_lattes",
        publicacoes_periodo(),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )
      
      # Busca as pontuações nas bases SJR
      resultado_sjr <- DBI::dbGetQuery(
        con,
        "
      SELECT
        a.autores,
        a.titulo,
        a.periodico,
        a.ano,
        a.issn,

        COALESCE(
          (
            SELECT MAX(g.sjr_geral)
            FROM sjr_geral_issn AS g
            WHERE TRIM(g.Issn) = TRIM(a.issn)
          ),
          (
            SELECT MAX(g.sjr_geral)
            FROM sjr_geral_issn AS g
            WHERE
              g.Title IS NOT NULL
              AND TRIM(g.Title) <> ''
              AND UPPER(TRIM(g.Title)) = UPPER(TRIM(a.periodico))
          )
        ) AS sjr_geral,

        COALESCE(
          (
            SELECT MAX(m.SJR_geral)
            FROM sjr_matematica_issn AS m
            WHERE TRIM(m.Issn) = TRIM(a.issn)
          ),
          (
            SELECT MAX(m.SJR_geral)
            FROM sjr_matematica_issn AS m
            WHERE
              m.Title IS NOT NULL
              AND TRIM(m.Title) <> ''
              AND UPPER(TRIM(m.Title)) = UPPER(TRIM(a.periodico))
          )
        ) AS sjr_matematica

      FROM artigos_lattes AS a
      "
      )
      
      # Soma as quatro maiores pontuações válidas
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
      
      # Calcula as pontuações geral e de Matemática
      nota_geral_calculada <- calcular_soma_top4(
        resultado_sjr,
        "sjr_geral"
      )
      
      nota_matematica_calculada <- calcular_soma_top4(
        resultado_sjr,
        "sjr_matematica"
      )
      
      # Verifica se a pontuação atende ao critério de credenciamento
      credenciamento_apto <- nota_geral_calculada > 1.25
      
      # Conta as publicações extraídas, avaliadas e localizadas
      total_extraidos <- nrow(artigos_lattes)
      total_periodo <- nrow(resultado_sjr)
      
      total_localizados <- sum(
        !is.na(resultado_sjr$sjr_geral)
      )
      
      total_nao_localizados <- sum(
        is.na(resultado_sjr$sjr_geral)
      )
      
      # Guarda os resultados para exibição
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
  
  
  
  
  # Cálculo do período de avaliação
  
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
  
  # Seleciona as publicações dentro do período
  publicacoes_periodo <- reactive({
    
    req(consulta_realizada())
    
    artigos <- dados_publicacoes()
    
    req(!is.null(artigos))
    
    # Usa a data atual como referência
    data_referencia <- Sys.Date()
    
    # Converte o período de avaliação para meses
    total_meses <- round(periodo_avaliacao() * 12)
    
    intervalo <- lubridate::period(months = -total_meses)
    
    data_inicial <- lubridate::add_with_rollback(
      data_referencia,
      intervalo
    )
    
    # Obtém os anos inicial e final
    ano_referencia <- as.integer(format(data_referencia, "%Y"))
    ano_inicial <- as.integer(format(data_inicial, "%Y"))
    
    # Mantém as publicações dentro do intervalo de anos
    artigos_filtrados <- artigos %>%
      filter(
        !is.na(ano),
        ano >= ano_inicial,
        ano < ano_referencia
      ) %>%
      arrange(desc(ano))
    
    return(artigos_filtrados)
    
  })
  
  
  
  
  # Exibição dos resultados
  
  output$periodo_resultado <- renderText({
    req(consulta_realizada())
    paste("Período de avaliação:",
          format(periodo_avaliacao(), decimal.mark = ","),
          "anos")
  })
  
  
  
  
  # Pontuação geral
  output$nota_geral <- renderText({
    
    req(resultado_avaliacao())
    
    format(
      resultado_avaliacao()$nota_geral,
      nsmall = 4,
      decimal.mark = ","
    )
  })
  
  
  # Pontuação em Matemática
  output$nota_matematica <- renderText({
    
    req(resultado_avaliacao())
    
    format(
      resultado_avaliacao()$nota_matematica,
      nsmall = 4,
      decimal.mark = ","
    )
  })
  
  # Quantidade de publicações
  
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
  
  
  # Situação do credenciamento
  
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
  
  
  
  
  # Situação do envio do arquivo
  
  output$status_upload <- renderText({
    if (is.null(input$arquivo_lattes)) {
      return("Nenhum arquivo enviado.")
    }
    
    if (consulta_realizada()) {
      return("Arquivo processado com sucesso.")
    }
    "Arquivo selecionado. Clique em Consultar pontuação."
  })
  
  
  
  # Quatro artigos com maiores pontuações
  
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
  
  
  
  # Lista de publicações em ordem decrescente de pontuação
  
  # Exibe as publicações consideradas na avaliação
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
# Inicia o aplicativo
shinyApp(ui = ui, server = server)
