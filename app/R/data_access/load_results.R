# Application access to approved statistical results

load_app_results <- local({

  source("../R/data_access/connection.R", local = TRUE)
  source("../R/data_access/approved_results.R", local = TRUE)

  function() {

    user <- Sys.getenv("SHINY_PGUSER")
    password <- Sys.getenv("SHINY_PGPASSWORD")

    if (!identical(user, "monitoreo_reader") ||
        !nzchar(password)) {
      stop("Configuracion de acceso Shiny incompleta.")
    }

    withr::with_envvar(
      c(PGUSER = user, PGPASSWORD = password),
      {
        records <- read_approved_results()
        validate_approved_results(records)
        records
      }
    )
  }
})
