# Application user interface

page_fluid(
  theme = bs_theme(version = 5),
  title = "Monitoreo CDES",

  h2("Monitoreo: pobreza y condiciones laborales"),

  actionButton("check_session", "Comprobar funcionamiento"),

  textOutput("session_status")
)
