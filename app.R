# Painel: nascimentos no Paraná, 2024 (SINASC)
# Precisa do arquivo sinasc_final.rds na mesma pasta

# ---- 1. Pacotes ----
library(shiny)
library(dplyr)
library(ggplot2)

# ---- 2. Dados ----
final <- readRDS("sinasc_final.rds")

final$gestacao <- factor(final$gestacao,
  levels = c("Menos de 22 semanas", "22 a 27 semanas", "28 a 31 semanas",
             "32 a 36 semanas", "37 a 41 semanas", "42 semanas ou mais"))

# Números no padrão brasileiro
br <- function(x, casas = 0) {
  formatC(x, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")
}

variaveis <- c("Consultas de pré-natal" = "consultas",
               "Escolaridade da mãe"    = "escolaridade",
               "Semanas de gestação"    = "gestacao",
               "Tipo de gravidez"       = "gravidez")

# ---- 3. Aparência da tela ----
ui <- fluidPage(
  titlePanel("Nascimentos no Paraná, 2024"),
  sidebarLayout(
    sidebarPanel(
      selectInput("gravidez", "Tipo de gravidez",
                  choices = c("Todas", levels(droplevels(final$gravidez)))),
      sliderInput("idade", "Idade da mãe",
                  min = min(final$idade), max = max(final$idade),
                  value = range(final$idade), step = 1),
      selectInput("variavel", "Comparar o baixo peso por",
                  choices = variaveis),
      helpText("Fonte: SINASC/DATASUS. Baixo peso: menos de 2.500 g.")
    ),
    mainPanel(
      h4(textOutput("indicadores")),
      tabsetPanel(
        tabPanel("Peso ao nascer", plotOutput("hist")),
        tabPanel("Baixo peso", plotOutput("barras")),
        tabPanel("Tabela", tableOutput("tabela"))
      )
    )
  )
)

# ---- 4. Cálculos ----
server <- function(input, output) {

  # Base filtrada conforme as escolhas do usuário
  filtrada <- reactive({
    d <- filter(final, between(idade, input$idade[1], input$idade[2]))
    if (input$gravidez != "Todas") d <- filter(d, gravidez == input$gravidez)
    validate(need(nrow(d) > 0, "Nenhum registro com esses filtros."))
    d
  })

  resumo <- reactive({
    filtrada() %>%
      group_by(grupo = .data[[input$variavel]]) %>%
      summarise(n = n(),
                pct = 100 * mean(baixo_peso == "Sim"),
                .groups = "drop")
  })

  output$indicadores <- renderText({
    d <- filtrada()
    paste0(br(nrow(d)), " nascimentos | peso médio: ", br(mean(d$peso)),
           " g | baixo peso: ", br(100 * mean(d$baixo_peso == "Sim"), 1), "%")
  })

  output$hist <- renderPlot({
    ggplot(filtrada(), aes(x = peso)) +
      geom_histogram(binwidth = 100, fill = "steelblue", color = "white") +
      geom_vline(xintercept = 2500, linetype = "dashed") +
      labs(x = "Peso ao nascer (g)", y = "Nascimentos") +
      theme_minimal(base_size = 14)
  })

  output$barras <- renderPlot({
    ggplot(resumo(), aes(x = grupo, y = pct)) +
      geom_col(fill = "steelblue") +
      geom_text(aes(label = paste0(br(pct, 1), "%")), hjust = -0.15) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      coord_flip() +
      labs(x = NULL, y = "% com baixo peso") +
      theme_minimal(base_size = 14)
  })

  output$tabela <- renderTable({
    r <- resumo()
    data.frame(Grupo = r$grupo,
               Nascimentos = br(r$n),
               "Baixo peso (%)" = br(r$pct, 1),
               check.names = FALSE)
  })
}

# ---- 5. Iniciar ----
shinyApp(ui, server)
