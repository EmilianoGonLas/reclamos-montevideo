# =============================================================================
# deploy_cloud.R — Publica/actualiza esta app en Posit Connect Cloud
# (cuenta emilianogonlas).
#
# Requiere rsconnect >= 1.11 y haber registrado UNA vez las credenciales de la API
# de Connect Cloud (Settings -> API credentials en connect.posit.cloud):
#   rsconnect::connectCloudClientCredentials(clientId = , clientSecret = , accountName = "emilianogonlas")
# NO guardar el clientSecret en el repo.
#
# Ajuste que conviene revisar en el panel tras cada deploy:
#   Settings -> Runtime -> Idle timeout = 60 s (viene en 5 s y provoca 503 en las cargas).
#
# El bundle no incluye el CSV crudo ni los shapefiles de origen: la app lee los
# derivados de data/app/. Uso: Rscript scripts/deploy_cloud.R (desde la raíz del repo).
# =============================================================================
rsconnect::deployApp(
  appDir = ".", appPrimaryDoc = "app.R",
  appFiles = c(
    "app.R", "global.R",
    "R/mod_mapa.R", "R/mod_tipos.R", "R/mod_tiempos.R", "R/mod_explorador.R",
    "data/app/reclamos.parquet", "data/app/ccz.rds", "data/app/municipios.rds"
  ),
  appName = "reclamos-montevideo", appTitle = "Reclamos ciudadanos de Montevideo",
  account = "emilianogonlas-lab", server = "connect.posit.cloud",
  forceUpdate = TRUE, launch.browser = FALSE
)
