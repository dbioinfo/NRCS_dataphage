library(shiny)

diag <- c(
  paste("working dir:", getwd()),
  paste("app files:", paste(list.files(recursive = TRUE), collapse = ", ")),
  paste("test.txt exists:", file.exists("data/test.txt")),
  paste("points.csv exists:", file.exists("data/points.csv"))
)

ui <- fluidPage(theme  = bs_theme(version = 5, preset = "vapor"),
		verbatimTextOutput("diag"))
server <- function(input, output, session) {
  output$diag <- renderText(paste(diag, collapse = "\n"))
}
shinyApp(ui, server)
