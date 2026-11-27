library(shiny)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

datos <- read_excel(
  "Rendimientos_decada.xlsx",
  sheet = "rendimiento",
  na = c("", "NA", "SD")
)

cultivos <- sort(unique(datos$Cultivo[!is.na(datos$Cultivo)]))

ui <- fluidPage(
  titlePanel("Superficie sembrada y cosechada por campaña"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "cultivo", "Seleccionar cultivo:",
        choices = cultivos,
        selected = cultivos[[1]],
        selectize = FALSE
      )
    ),
    mainPanel(
      plotOutput("superficies"),
      textOutput("faltantes")
    )
  )
)

server <- function(input, output, session) {
  datos_cultivo <- reactive({
    datos %>%
      filter(Cultivo == input$cultivo)
  })

  output$superficies <- renderPlot({
    resumen <- datos_cultivo() %>%
      filter(!is.na(Campaña)) %>%
      group_by(Campaña) %>%
      summarise(
        across(
          c(`Sup. Sembrada`, `Sup. Cosechada`),
          ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
        ),
        .groups = "drop"
      ) %>%
      mutate(Campaña = factor(Campaña, levels = sort(unique(Campaña)))) %>%
      pivot_longer(
        cols = c(`Sup. Sembrada`, `Sup. Cosechada`),
        names_to = "Superficie",
        values_to = "Total"
      ) %>%
      group_by(Superficie) %>%
      mutate(segmento = cumsum(is.na(Total))) %>%
      ungroup()

    validate(need(nrow(resumen) > 0, "No hay campañas disponibles para este cultivo."))

    ggplot(
      resumen,
      aes(
        x = Campaña, y = Total, color = Superficie,
        group = interaction(Superficie, segmento)
      )
    ) +
      geom_line(na.rm = TRUE) +
      geom_point(na.rm = TRUE) +
      scale_y_continuous(
        labels = function(x) format(x, big.mark = ".", decimal.mark = ",",
                                    scientific = FALSE)
      ) +
      labs(
        x = "Campaña",
        y = "Superficie (unidad del archivo)",
        color = "Variable",
        subtitle = paste(
          "Cultivo:", input$cultivo,
          "| Total por campaña: suma de las ubicaciones disponibles"
        )
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$faltantes <- renderText({
    seleccion <- datos_cultivo()
    sin_campaña <- sum(is.na(seleccion$Campaña))
    sin_sembrada <- sum(is.na(seleccion$`Sup. Sembrada`))
    sin_cosechada <- sum(is.na(seleccion$`Sup. Cosechada`))

    paste(
      "Los valores faltantes de superficie se omiten al sumar; si todos los",
      "valores de una campaña faltan, la línea se interrumpe.",
      "El marcador SD se interpreta como faltante.",
      "Filas sin campaña, excluidas del gráfico:", sin_campaña,
      "| Sup. sembrada faltante:", sin_sembrada,
      "| Sup. cosechada faltante:", sin_cosechada
    )
  })
}

shinyApp(ui = ui, server = server)
