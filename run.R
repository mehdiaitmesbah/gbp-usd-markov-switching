# Lancer depuis la racine du dépôt avec Rscript run.R
script <- normalizePath("scripts/Projet_final.R", mustWork = TRUE)
output <- file.path(getwd(), "graphiques.pdf")
setwd("data")
library(zoo)
set.seed(42)
# Le CSV stocke ses dates au format ISO. Fournir des dates à yearquarter().
code <- parse(script, encoding = "UTF-8")
stopifnot(identical(code[[1]][[1]], as.name("setwd")))
pdf(output, width = 9, height = 6)
for (expr in as.list(code)[-1]) {
  result <- withVisible(eval(expr, envir = .GlobalEnv))
  if (identical(expr, quote(data <- read.csv("DEXUSUK-2.csv")))) {
    data$observation_date <- as.Date(data$observation_date)
  }
  if (result$visible) print(result$value)
}
invisible(dev.off())
