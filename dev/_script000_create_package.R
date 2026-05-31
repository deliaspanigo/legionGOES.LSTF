

# Carga las librerías necesarias
library(devtools)
library(usethis)

# Crea la estructura básica del paquete (reemplaza "miPaquete" con el nombre de tu paquete)
# create_package("Rscience3")

dir.create("R")


dir.create("inst")
dir.create("inst/shiny")
dir.create("inst/shiny/myApp")
dir.create("inst/rstudio")
dir.create("inst/images")
dir.create("inst/quarto")
dir.create("inst/www")
dir.create("inst/www/css")
dir.create("inst/shiny/demos")
dir.create("inst/Rscript")
dir.create("inst/test_files")

# Configura el uso de roxygen2 para documentación
usethis::use_roxygen_md()

# Configura testthat para testing
usethis::use_testthat()

# Configura el archivo README.md
usethis::use_readme_md()

# Configura la licencia (ejemplo: MIT)
usethis::use_mit_license()

# Configura la información de autor
usethis::use_package_doc()
