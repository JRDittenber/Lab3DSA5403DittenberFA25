library(shiny)
library(ggplot2)


########################################################

ui <- fluidPage(
  titlePanel("Beta-Binomial Conjugate Posterior"),
  sidebarLayout(
    sidebarPanel(
      numericInput("a", "Prior alpha (a):", value = 2, min = 0.1),
      numericInput("b", "Prior beta (b):", value = 2, min = 0.1),
      numericInput("n", "Number of trials (n):", value = 10, min = 1),
      numericInput("x", "Number of successes (x):", value = 4, min = 0),
      sliderInput("cred", "Credible Interval (1-α):",
                  min = 0.5, max = 0.99, value = 0.95, step = 0.01)
    ),
    mainPanel(
      plotOutput("betaPlot"),
      tableOutput("stats")

    )
  )
)

#######################################################

server <- function(input, output){
  output$betaPlot <- renderPlot({
    a <- input$a
    b <- input$b
    n <- input$n
    x <- input$x

    a_post <- a + x
    b_post <- b + n - x

    theta <- seq(0,1, length.out = 500)

    df <- data.frame(
      theta = theta,
      prior = dbeta(theta, a,b),
      post  = dbeta(theta, a_post, b_post)
    )

    ggplot(df, aes(x = theta)) +
      geom_line(aes(y = prior, color = "Prior")) +
      geom_line(aes(y= post, color = "Posterior")) +
      labs(
        x =  "ϴ",
        y = 'Density') +
      theme_minimal()
  })

  output$stats <- renderTable({
    a_post <- input$a + input$x
    b_post <- input$b + input$n - input$x
    alpha <- 1- input$cred

    data.frame(
      `Posterior Mean` = a_post / (a_post + b_post),
      `Posterior Mode` = (a_post -1) / (a_post + b_post - 2),
      `Posterior Lower` = qbeta(alpha / 2, a_post, b_post),
      `Posterior Upper` = qbeta(1 - alpha / 2, a_post, b_post)
    )


  })
}

#############################################################
shinyApp(ui = ui, server = server)





