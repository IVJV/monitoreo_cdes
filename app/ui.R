# Application user interface

app_navigation(

  visualizers = bslib::layout_sidebar(

    sidebar = bslib::sidebar(
      title = "Filtros",

      selectInput(
        "period",
        "Período:",
        choices = character(0)
      )
    ),

    h3("Monitoreo: pobreza y condiciones laborales"),

    h4("Población total por indicador"),

    tableOutput("population_table"),

    textOutput("data_status")
  )
)
