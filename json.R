# fonction permettant de créer le json du dossier

library(rsconnect)

setwd("finance/appli_finance")


rsconnect::writeManifest(
  appPrimaryDoc = "app_finance.R",
  appMode = "shiny"
)

