# Application user interface

page_fluid(
  theme = bs_theme(version = 5),
  title = "Monitoreo CDES",

  h2("Monitoreo: pobreza y condiciones laborales"),

  selectInput(
    "period",
    "Periodo:",
    choices = character(0)
  ),

  h4("Poblacion total por indicador"),

  tableOutput("population_table"),

  textOutput("data_status")
)
