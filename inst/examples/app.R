# A minimal Shiny app: the fit and the bound of the plurality problem, with
# the number of sliding Frank-Wolfe steps as an input. Re-rendering replaces
# the widget, which must stop its play loop.
# Run with: shiny::runApp(system.file("examples", package = "riprvis"))

library(shiny)
library(ripr)
library(riprvis)

fam <- multinomial_family(n_trials = 20L, k = 3L)
part <- function(j) {
  v <- diag(nrow = 3L)
  v[1L, ] <- replace(numeric(3), c(1L, j), 0.5)
  simplex_region(vertices = v)
}
plurality <- null_model(fam, list(part(2L), part(3L)))
Q <- fam(c(0.45, 0.33, 0.22))

ui <- fluidPage(
  titlePanel("riprvis"),
  sliderInput("steps", "sfw steps", min = 1L, max = 6L, value = 3L, step = 1L),
  riprvisOutput("fit", height = "520px"),
  riprvisOutput("bound", height = "520px")
)

server <- function(input, output, session) {
  state <- reactive({
    ripr_init(Q, plurality, control = ripr_control(snapshot = "all")) |>
      sfw_step(times = input$steps, record_gap = TRUE)
  })
  output$fit <- renderRiprvis(vis_fit(state(), n = 41L))
  output$bound <- renderRiprvis({
    x <- likelihood(Q) / likelihood(fam(state()@mixing))
    vis_bound(bound_sup_trace(x, plurality, tol = 1e-5), n = 41L)
  })
}

shinyApp(ui, server)
