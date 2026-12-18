# Main application navigation

app_navigation <- function(visualizers) {

  bslib::page_navbar(
    title = "Monitoreo CDES",
    id = "main_navigation",
    selected = "visualizers",
    theme = app_theme(),
    fillable = FALSE,

    bslib::nav_panel(
      "Visualizadores",
      value = "visualizers",
      visualizers
    ),

    bslib::nav_panel(
      "Explorador estadístico",
      value = "explorer",
      p("Componente pendiente de implementación.")
    ),

    bslib::nav_panel(
      "Estadísticas y reportes",
      value = "reports",
      p("Componente pendiente de implementación.")
    ),

    bslib::nav_panel(
      "Documentación",
      value = "documentation",
      p("Componente pendiente de implementación.")
    )
  )
}
