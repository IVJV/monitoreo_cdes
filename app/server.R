# Application server

function(input, output, session) {

  records <- load_app_results()

  indicators <- records$indicators
  results <- records$distribution_concentration_ingpc

  indicators <- indicators[
    order(indicators$indicator_order), ,
    drop = FALSE
  ]

  periods <- sort(unique(results$period_code))

  updateSelectInput(
    session,
    "period",
    choices = periods,
    selected = tail(periods, 1)
  )

  population_totals <- reactive({

    req(input$period)

    selected <- results[
      results$period_code == input$period &
      results$measure == "Population" &
      results$decile == 0, ,
      drop = FALSE
    ]

    data.frame(
      Indicador = indicators$indicator_label,
      Poblacion = selected$value[
        match(indicators$indicator_code,
              selected$indicator_code)
      ]
    )
  })

  output$population_table <- renderTable({
    population_totals()
  }, digits = 2, striped = TRUE)

  output$data_status <- renderText({
    paste(
      "Indicadores:", nrow(indicators),
      "| Resultados disponibles:", nrow(results)
    )
  })

}
