# ==============================================================================
# Shared RAP module loading — run from the project root
# ==============================================================================
# One dependency order for production, reporting and persistence QA.
# Loading modules does not execute the RAP or open a database connection.

source("R/validation_errors.R")
source("R/A01_ingesta_enemdu.R")
source("R/A02_identificadores_enemdu.R")
source("R/A03_tratamiento_ingpc.R")
source("R/A04_deciles_ingpc.R")
source("R/A05_diseno_muestral_enemdu.R")
source("R/A06_media_ingpc_por_decil_ajustada_por_diseno_muestral.R")
source("R/B01_validacion_exploracion_condactn.R")
source("R/B02_clasificacion_poblacion.R")
source("R/C01_recepcion_entrada.R")
source("R/C02_distribucion_poblacion_por_decil.R")
source("R/C03_concentracion_ingreso_por_decil.R")
source("R/C04_verificacion_tablas.R")
source("R/control_catalog.R")
source("R/report_context.R")
