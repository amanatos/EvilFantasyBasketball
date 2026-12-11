# Starts the site from the top of the project, which is where Posit Connect Cloud looks for it.
# The site itself is in the app folder: edit app/app.R, not this file.
library(shiny)
shinyAppDir("app")
