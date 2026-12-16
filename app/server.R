# Application server

function(input, output, session) {

  output$session_status <- renderText({
    if (input$check_session == 0) {
      return("Aplicacion inicializada.")
    }

    paste("Prueba de reactividad:", input$check_session)
  })

}
